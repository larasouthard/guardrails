#' Compare percentages across groups
#'
#' Calculates the percentage of each response within each group and compares it
#' with another group or the pooled percentage.
#'
#' @param data A data frame with one row per observation within each `by` group.
#' @param formula A two-sided formula of the form `response ~ group`. Both
#'   sides must name columns in `data`.
#' @param weights Optional unquoted column of numeric weights. If omitted, each
#'   observation receives a weight of 1.
#' @param by Unquoted column for computing separate sets of comparisons.
#'   Optional for both `compare = "pairwise"`  and `"overall"`. Must be a factor
#'   or categorical.
#' @param compare Either `"overall"` (the default) to compare each group with
#'   the pooled percentage within the same stratum, or `"pairwise"` to compare
#'   each distinct pair of groups. The pooled percentage includes the focal group.
#' @param multiple_comparisons Either `"yes"` (the default) to use Holm
#'   adjustment across all response-by-comparison tests within each `by` group,
#'   or `"no"` to use unadjusted p-values.
#'
#' @return A tibble with one row per stratum, response and comparison.
#'   `pct_group` and `pct_comparison` are on a 0–100 scale.
#'   `difference_pp` is `pct_group - pct_comparison`. The output includes the
#'   standard error in percentage points (`se_pp`), the raw `p_value`, and
#'   `p_used` for the significance decision at 0.05. `p_adjusted` contains the
#'   Holm result when enabled and `NA` otherwise. `interpret` is a
#'   reporting sentence using the selected test.
#'
#' @details Observations with missing responses, groups or strata, or with
#'   non-finite or non-positive weights, are excluded. An observed response
#'   category with no observations in a given group receives 0 percent for that
#'   group. Two-sided Wald tests use linearized standard errors for independent
#'   observations. Group-to-overall tests account for overlap between the
#'   group and pooled benchmark. Tests require at least two observations on
#'   each side (the focal group and its complement for the pooled comparison)
#'   and a positive standard error. Sampling strata, clusters and finite
#'   population corrections require a survey-design analysis.
#'
#' @examples
#' responses <- data.frame(response = c("Yes", "No", "Yes", "Yes"),
#'   group = c("A", "A", "B", "B"),
#'   wts = c(1, 2, 2, 1), cohort = "Example")
#' prop_comms(responses, response ~ group, weights = wts, compare = "overall")
#' prop_comms(responses, response ~ group, by = cohort, compare = "pairwise")
#'
#' @importFrom dplyr %>%
#' @importFrom rlang .data
#' @export
prop_comms <- function(data, formula, weights = NULL, by = NULL,
                            compare = c("overall", "pairwise"),
                            multiple_comparisons = c("yes", "no")) {
  compare <- match.arg(compare)
  multiple_comparisons <- match.arg(multiple_comparisons)

  #make sure that a formula is passed and must be only two vars
  if (!inherits(formula, "formula") || length(formula) != 3L ||
      !is.symbol(formula[[2L]]) || !is.symbol(formula[[3L]])) {
    stop("Use a formula of the form response ~ group.", call. = FALSE)
  }

  #pull the response and group columns from the formula
  response_col <- as.character(formula[[2L]])
  group_col <- as.character(formula[[3L]])

  #make sure they are actually in the dataset
  if (!all(c(response_col, group_col) %in% names(data))) {
    stop("Both formula variables must be columns in data.", call. = FALSE)
  }

  #build the data set output as
  #a tibble, where stratum is the subgroup or all obs depending on inputs
  rows <- data %>%
    tibble::as_tibble() %>%
    dplyr::ungroup()

  by_arg <- rlang::enquo(by)
  by_label <- rlang::as_label(by_arg)
  subgroup <- rlang::eval_tidy(rlang::enquo(by), data = rows) #by is user defined and this is a look up
  if (is.numeric(subgroup)) {
    stop(
      "numeric variables can be outcomes but not strata. Consider bucketing or choose another column",
      call. = FALSE
    )
  }
  rows <- rows %>%
    dplyr::transmute(data.frame(
      stratum = {
        if (is.null(.env$subgroup)) {
          rep("All observations", dplyr::n())
        } else {
          as.character(.env$subgroup)
        }
      },
      #group and response columns from formula
      group = as.character(.data[[group_col]]),
      outcome = as.character(.data[[response_col]]),
      #if the survey was weighted you can add in your weights
      weight = {
        supplied_weights <- {{ weights }}
        if (is.null(supplied_weights)) rep(1, dplyr::n()) else supplied_weights
      }
    ))
#wts has to be numeric
  if (!is.numeric(rows$weight)) {
    stop("weights must name a numeric column.", call. = FALSE)
  }
#remove nonfinite and na
  rows <- rows %>%
    dplyr::filter(!is.na(.data$stratum), !is.na(.data$group), !is.na(.data$outcome),
      is.finite(.data$weight), .data$weight > 0)

  #build counts as count of the outcome, weighted sums, and suqared sum of wts
  #grouped by overall vs pariwise, group, and outcome
  counts <- rows %>%
    dplyr::summarise(
      n_outcome = dplyr::n(),
      weight_sum = sum(.data$weight),
      sum_squared_weights = sum(.data$weight^2),
      .by = c("stratum", "group", "outcome"))

  #build estimates by using distinct stratum (overall vs pairwise) and group
  #cross join to counts from rows in case there are options that aren't selected
  #still want to have a row reflecting that

  estimates <- rows %>%
    dplyr::distinct(.data$stratum, .data$group) %>%
    dplyr::cross_join(dplyr::distinct(rows, .data$outcome)) %>%
    dplyr::left_join(counts, by = c("stratum", "group", "outcome")) %>%
    #fill na's in left join using coalese to have a 0
    dplyr::mutate(
      n_outcome = dplyr::if_else(is.na(.data$n_outcome), 0L, .data$n_outcome),
      weight_sum = dplyr::if_else(is.na(.data$weight_sum), 0, .data$weight_sum),
      sum_squared_weights = dplyr::coalesce(.data$sum_squared_weights, 0)) %>%
    dplyr::mutate(
      n_group = sum(.data$n_outcome),
      group_weight = sum(.data$weight_sum),
      squared_weights_other = sum(.data$sum_squared_weights) - .data$sum_squared_weights,
      proportion_group = .data$weight_sum / .data$group_weight,
      .by = c("stratum", "group"))

  if (compare == "overall") {
    comparisons <- estimates %>%
      dplyr::mutate(n_total = sum(.data$n_group),
                    total_weight = sum(.data$group_weight),
                    proportion_comparison = sum(.data$weight_sum) / .data$total_weight,
                    squared_weights_rest_yes = sum(.data$sum_squared_weights) - .data$sum_squared_weights,
                    squared_weights_rest_no = sum(.data$squared_weights_other) - .data$squared_weights_other,
                    .by = c("stratum", "outcome"),
                    comparison = "Overall",
                    can_test = .data$n_group >= 2 & .data$n_total - .data$n_group >= 2)

    # Subtract the pooled influence from the focal group's influence before
    # squaring, so the shared observations contribute the right covariance.
    comparisons <- comparisons %>%
      dplyr::mutate(group_yes = (1 - .data$proportion_group) / .data$group_weight,
                    group_no = .data$proportion_group / .data$group_weight,
                    pooled_yes = (1 - .data$proportion_comparison) / .data$total_weight,
                    pooled_no = .data$proportion_comparison / .data$total_weight,
                    variance =  .data$sum_squared_weights * (.data$group_yes - .data$pooled_yes)^2 +
                      .data$squared_weights_other * (.data$group_no - .data$pooled_no)^2 +
                      .data$squared_weights_rest_yes * .data$pooled_yes^2 +
                      .data$squared_weights_rest_no * .data$pooled_no^2)
} else {
    estimates <- estimates %>%
      #dense rank by group, dense rank allows for ties
      #this is going to allow us to have comparison 1 vs comparison 2 then later drop comparison 2 vs comparison 1
      #for simplicity sake
      dplyr::mutate(group_order = dplyr::dense_rank(.data$group),
                    variance_group = (.data$sum_squared_weights *
                                        (1 - .data$proportion_group)^2 +
                                        .data$squared_weights_other *
                                      .data$proportion_group^2) /.data$group_weight^2)

    references <- estimates %>%
      dplyr::transmute(stratum = .data$stratum,
                       outcome = .data$outcome,
                       comparison = .data$group,
                       comparison_order = .data$group_order,
                       proportion_comparison = .data$proportion_group,
                       n_comparison = .data$n_group,
                       variance_comparison = .data$variance_group)

    comparisons <- estimates %>%
      #put the group estimates on the same row so we can subtract their percentages and calculate the var of the difference
      dplyr::inner_join(references, by = c("stratum", "outcome"),relationship = "many-to-many") %>%
      #removal of that duplicated pariwise comparison as descriped above in estimates <- estimates...
      dplyr::filter(.data$group_order < .data$comparison_order) %>%
      dplyr::mutate(n_total = .data$n_group + .data$n_comparison, #number in group + number in comparison
        can_test = .data$n_group >= 2 & .data$n_comparison >= 2, #if the number in each group exceeds 2 then you can test it boolean
        variance = .data$variance_group + .data$variance_comparison) #add the var together
  }

  results <- comparisons %>%
    #calculate degrees of freedom
    dplyr::mutate(df = pmax(.data$n_total - 1, 1),
                  #calculate standard error
                  se_pp = dplyr::if_else(.data$can_test, 100 * sqrt(.data$variance * .data$n_total / .data$df), NA_real_)) %>%
    dplyr::transmute(stratum = .data$stratum,
                     group = .data$group,
                     comparison = .data$comparison,
                     outcome = .data$outcome,
                     pct_group = 100 * .data$proportion_group,
                     pct_comparison = 100 * .data$proportion_comparison,
                     difference_pp = .data$pct_group - .data$pct_comparison,
                     se_pp = .data$se_pp,p_value = 2 * stats::pt(-abs(.data$difference_pp / dplyr::na_if(.data$se_pp, 0)), df = .data$df))

  #adjusted p for multiple comparisons otherwise use p unadj
 output <-  results %>%
    dplyr::mutate(p_adjusted = if (.env$multiple_comparisons == "yes") {
        stats::p.adjust(.data$p_value, method = "holm")
      } else {
        NA_real_
      },
      .by = "stratum") %>%
    dplyr::mutate(p_used = if (.env$multiple_comparisons == "yes") .data$p_adjusted else .data$p_value,
                  significant = .data$p_used < 0.05,
                  comparison_label = if (.env$compare == "overall") {
                    "the pooled benchmark"
                  } else {
                    .data$comparison
                  },
                  scope = dplyr::if_else(.data$stratum == "All observations", "", paste0("Within ", .data$stratum, ", ")),
                  sentence_start = dplyr::if_else(.data$scope == "", "The", paste0(.data$scope, "the")),
                  gap_label = dplyr::if_else(abs(.data$difference_pp) < 0.05, "less than 0.1", sprintf("%.1f", abs(.data$difference_pp))),
                  direction = dplyr::if_else(.data$difference_pp > 0, "higher", "lower"),
                  gap_text = dplyr::if_else(.data$difference_pp == 0, sprintf("%s estimated percentage for \"%s\" was the same in %s and %s.",
                                                                        .data$sentence_start, .data$outcome, .data$group, .data$comparison_label),
                                            sprintf("%s estimated percentage for \"%s\" was %s percentage points %s in %s than in %s.",
                                           .data$sentence_start, .data$outcome, .data$gap_label, .data$direction, .data$group, .data$comparison_label)),
                  p_label = {
                    if (.env$multiple_comparisons == "yes") "Holm-adjusted p" else "unadjusted p"
                    },
                  p_text = dplyr::case_when(.data$p_used < 0.001 ~ " < 0.001",
                                            .data$p_used < 0.05 & round(.data$p_used, 3) == 0.05 ~ " < 0.05",
                                            .data$p_used > 0.05 & round(.data$p_used, 3) == 0.05 ~ " > 0.05",
                                            TRUE ~ sprintf(" = %.3f", .data$p_used)),
                  test_text = dplyr::case_when(is.na(.data$p_used) ~ "A significance test was unavailable.",
                                               .data$p_used < 0.05 ~ paste0("The difference was statistically significant (", .data$p_label, .data$p_text, ")."),
                                               TRUE ~ paste0("The test was inconclusive at the 0.05 level (", .data$p_label, .data$p_text, ").")),
                  interpret = paste(.data$gap_text, .data$test_text),
                  stratum = if (.env$compare == "pairwise" && is.null(.env$subgroup)) {
                    "Pairwse comparison"
                  } else {
                    .data$stratum
                  }) %>%
    dplyr::select("stratum", "group", "comparison", "outcome", "pct_group", "pct_comparison",
                  "difference_pp", "se_pp", "p_value", "p_adjusted", "p_used",
                  "significant", "interpret")

 if (!is.null(subgroup)) {
   output <- dplyr::rename(output, !!by_label := "stratum")
 }

 output
  }
