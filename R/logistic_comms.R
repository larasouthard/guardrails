#' Translate logistic regression results into plain language
#'
#' @param model A fitted binomial glm with a logit link.
#' @param predictor One or more predictor names from the model.
#' @param group The category or numeric value to describe in each comparison.
#' @param reference The category or numeric value to compare against.
#' @param measure One or more of "odds_ratio", "probability_ratio", and
#'   "percentage_points". Defaults to "odds_ratio".
#' @param event A verb phrase describing the modeled outcome, such as
#'   "pass the rubric".
#' @param at A named list of predictor values to hold fixed. Other categorical
#'   predictors default to their first fitted levels. Supply a value for any
#'   other numeric predictor.
#' @param type "categorical" (the default) or "numeric". Supply one value per
#'   comparison when mixing predictor types.
#' @returns A tibble with one row per comparison and measure, including the
#'   estimate and a sentence for reporting it.
#' @export
logistic_comms <- function(model, predictor, group, reference,
                           # Default to odds ratios and allow multiple measures.
                           measure = "odds_ratio",
                           # Require a verb phrase such as "pass the rubric".
                           event,
                           # Use the same fixed settings for every comparison.
                           at = list(),
                           # Use a vector here if the comparisons mix predictor types.
                           type = "categorical") {
  # Check that the model was fitted with glm().
  if (!inherits(model, "glm") ||
      # Check that the response follows a binomial model.
      !identical(stats::family(model)$family, "binomial") ||
      # Check that the linear predictor is on the log-odds scale.
      !identical(stats::family(model)$link, "logit")) {
    # Stop before prediction if any of those checks fails.
    stop("Supply a binomial glm fitted with a logit link.")
  }

  # Require wording for the modeled event before building the sentences.
  if (missing(event) || !is.character(event) || length(event) != 1L ||
      is.na(event) || !nzchar(trimws(event))) {
    stop('Supply event as a verb phrase, such as "pass the rubric".')
  }

  # Match all requested measures and keep their input order.
  measure <- match.arg(
    measure,
    choices = c("odds_ratio", "probability_ratio", "percentage_points"),
    several.ok = TRUE
  )

  # Extract the predictor names from the formula without the response.
  variables <- all.vars(stats::delete.response(stats::terms(model)))
  # Check that at contains one setting per named model predictor.
  if (!is.list(at) ||
      (length(at) > 0L && is.null(names(at))) ||
      !all(names(at) %in% variables) ||
      !all(lengths(at) == 1L)) {
    stop("Supply at as a named list with one value per fixed predictor.")
  }

  # A length-one input can apply to all comparisons.
  input_sizes <- lengths(list(predictor, group, reference, type))
  # Use the longest input to determine how many comparisons to run.
  n_comparisons <- max(input_sizes)
  # Reject partial recycling so that each comparison has an unambiguous pairing.
  if (!all(input_sizes %in% c(1L, n_comparisons)) || n_comparisons == 0L) {
    stop("Supply one value or one value per comparison for predictor, group, reference, and type.")
  }

  # Pair the inputs by position. Map() repeats length-one inputs as needed.
  results <- Map(
    function(predictor, group, reference, type) {
      # Let the two comparison values override at for the active predictor.
      fixed_values <- at[setdiff(names(at), predictor)]
      # Build the reporting rows for this predictor and these two values.
      logistic_comms_one(
        model, variables, predictor, group, reference,
        measure, event, fixed_values, type
      )
    },
    predictor, group, reference, type
  )
  # Stack all comparison and measure rows into one table.
  dplyr::bind_rows(results)
}

# Build the reporting rows for one predictor comparison.
logistic_comms_one <- function(model, variables, predictor, group, reference,
                               measure, event, at, type) {
  # Check that this comparison uses a supported predictor type.
  type <- match.arg(type, c("categorical", "numeric"))
  # Check that exactly one predictor was selected and appears in the model.
  if (length(predictor) != 1L || !predictor %in% variables) {
    # Ask for a predictor from the fitted model.
    stop("Choose a predictor in the fitted model.")
  }
  # Require one comparison value and one reference value.
  if (length(group) != 1L || length(reference) != 1L) {
    # Stop if either value is missing or has multiple entries.
    stop("Supply one value each for group and reference.")
  }

  # For a categorical comparison, work with the levels used in the fit.
  if (type == "categorical") {
    # Get the fitted levels for this predictor.
    fitted_levels <- model$xlevels[[predictor]]
    # Put the reference first so the direction of the comparison is consistent.
    values <- c(as.character(reference), as.character(group))
    # Check that both values were fitted and that they differ.
    if (!all(values %in% fitted_levels) || values[[1L]] == values[[2L]]) {
      # Stop before prediction if those levels cannot be compared.
      stop("Supply two different fitted levels of a categorical predictor.")
    }
    # Use the fitted level names in the comparison column.
    comparison_labels <- values
    # Use those same names in the sentence.
    sentence_labels <- values
    # Otherwise, compare two numeric values.
  } else {
    # Get the predictor values used to fit the model.
    fitted_values <- stats::model.frame(model)[[predictor]]
    # Check that the fitted predictor and comparison value are numeric.
    if (!is.numeric(fitted_values) || !is.numeric(group) ||
        # Check that the reference is numeric and both values are finite.
        !is.numeric(reference) || !all(is.finite(c(reference, group))) ||
        # Require the two numeric values to differ.
        group == reference) {
      # Stop before prediction if the numeric comparison is invalid.
      stop("Supply two different finite values of a numeric predictor.")
    }
    # Keep the numeric values in reference-to-comparison order.
    values <- c(reference, group)
    # Replace underscores with spaces for display.
    predictor_label <- gsub("_", " ", predictor, fixed = TRUE)
    # Include the predictor name and value in each comparison label.
    comparison_labels <- paste(predictor_label, "=", values)
    # Use the numeric settings to describe each case in the sentence.
    sentence_labels <- paste("a case with", comparison_labels)
  }
  # The first label describes the reference.
  reference_label <- sentence_labels[[1L]]
  # The second label describes the comparison case.
  group_label <- sentence_labels[[2L]]
  # Display the comparison case first in the table.
  comparison <- paste(comparison_labels[[2L]], "vs.", comparison_labels[[1L]])

  # Find the predictors that need the same values in both scenarios.
  other_variables <- setdiff(variables, predictor)
  # Find the other predictors with fitted categorical levels.
  profile <- lapply(model$xlevels[intersect(other_variables, names(model$xlevels))],
                    # Use the first fitted level as the default for each one.
                    function(values) values[[1L]])
  # Apply the caller's overrides and any supplied numeric settings.
  profile[names(at)] <- at
  # Find predictors that still need a value.
  missing_variables <- setdiff(other_variables, names(profile))
  # Stop if either scenario would be missing a setting.
  if (length(missing_variables) > 0L) {
    # List the settings the caller needs to supply.
    stop("Set values in at for: ", paste(missing_variables, collapse = ", "))
  }

  # Add the two values of the predictor being compared.
  profile[[predictor]] <- values
  # Make two prediction rows with the other settings held fixed.
  scenarios <- as.data.frame(profile)
  # Predict log-odds for the reference and comparison rows.
  logits <- as.numeric(stats::predict(model, newdata = scenarios, type = "link"))
  # Check that both predictions are finite.
  if (length(logits) != 2L || any(!is.finite(logits))) {
    # Stop before translating invalid predictions.
    stop("The model must return two finite predictions.")
  }

  # Build a readable list of the settings held fixed.
  context <- paste(
    # Use spaces in the displayed predictor names.
    gsub("_", " ", other_variables, fixed = TRUE),
    # Convert each fixed setting to text for the sentence.
    vapply(profile[other_variables], as.character, character(1)),
    # Write each setting as name = value.
    sep = " = ",
    # Separate settings with commas.
    collapse = ", "
  )
  # Include the fixed settings when the model has other predictors.
  suffix <- if (length(other_variables) > 0L) {
    # Append the settings and finish the sentence.
    paste0(", holding ", context, ".")
  } else {
    # Use a period when there are no other predictors.
    "."
  }

  # The predictions are ordered as reference, then comparison group.
  # Store one log-odds prediction per row.
  tibble::tibble(logit = logits) |>
    # Calculate each prediction on the scales used below.
    dplyr::mutate(
      # Convert log-odds to a predicted percentage.
      percent = 100 * stats::plogis(logit),
      # Keep log probabilities so the probability ratio can be calculated on the log scale.
      log_probability = stats::plogis(logit, log.p = TRUE)
    ) |>
    # Collapse the two prediction rows to one row of comparison statistics.
    dplyr::summarise(
      # Pull the predicted percentage for the reference.
      reference_pct = dplyr::first(percent),
      # Pull the predicted percentage for the comparison case.
      group_pct = dplyr::last(percent),
      # Exponentiate the log-odds difference to get the odds ratio.
      odds_ratio = exp(diff(logit)),
      # Exponentiate the log probability difference to get the probability ratio.
      probability_ratio = exp(diff(log_probability)),
      # Subtract reference percent from comparison percent to get percentage points.
      difference_pp = group_pct - reference_pct
    ) |>
    # Give each reporting option its own row before selecting the requested one.
    # Turn the single summary row into three reporting options.
    dplyr::reframe(
      # Store the keys accepted by the measure argument.
      measure_key = c("odds_ratio", "probability_ratio", "percentage_points"),
      # Give each measure a display label in the same order.
      what_to_report = c(
        # Label the odds-scale ratio.
        "Odds ratio",
        # Label the probability-scale ratio.
        "Ratio of predicted probabilities",
        # Label the absolute difference in predicted percentages.
        "Predicted probability difference (percentage points)"
      ),
      # Pair each reporting option with its numeric estimate.
      estimate = c(odds_ratio, probability_ratio, difference_pp),
      # Build one candidate sentence per reporting option.
      wording = c(
        # Format the odds ratio sentence.
        sprintf(
          # Use times the odds and round the ratio to two decimals.
          "The odds that %s would %s were %.2f times the odds for %s",
          # Insert the comparison case, event, odds ratio, and reference case.
          .env$group_label, .env$event, odds_ratio, .env$reference_label
        ),
        # Format the probability ratio sentence.
        sprintf(
          # Use times as likely and round the ratio to two decimals.
          "Compared with %s, %s was %.2f times as likely to %s",
          # Insert the reference case, comparison case, ratio, and event.
          .env$reference_label, .env$group_label, probability_ratio, .env$event
        ),
        # Format the percentage point sentence.
        sprintf(
          # Join the two parts of the sentence template.
          paste0(
            # Show the comparison case's predicted percentage.
            "The predicted probability that %s would %s was %.1f%% ",
            # Add the reference percentage and the signed difference.
            "versus %.1f%% for %s (%+.1f percentage points)"
          ),
          # Insert the event and comparison percentage.
          .env$group_label, .env$event, group_pct, reference_pct,
          # Complete the sentence with the reference and the percentage-point difference.
          .env$reference_label, difference_pp
        )
      )
    ) |>
    # Keep the row for the reporting scale the caller selected.
    dplyr::slice(match(.env$measure, measure_key)) |>
    # Return only the fields needed for the communications table.
    dplyr::transmute(
      # Label the type of model.
      analysis = "Logistic regression",
      # Identify the predictor when the output includes multiple comparisons.
      predictor = .env$predictor,
      # Name the two settings being compared.
      comparison = .env$comparison,
      # State which statistic to report.
      what_to_report,
      # Keep the unrounded estimate for downstream use.
      estimate,
      # Add the fixed settings and punctuation to the sentence.
      wording_for_comms = paste0(wording, .env$suffix)
    )
}
