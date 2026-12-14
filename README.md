# guardrails

`guardrails` is an R package that turns comparisons from a fitted model into sentences you can use for a report. Currently, V1 handles logistic regression only. 

Provide the function logistic_comms() with a model, the groups or values you want to compare, and the measure you want to report. It returns a table with the estimate and suggested wording for each comparison. You can view tutorials on my repo [stat comms](https://github.com/larasouthard/stat_coms).

The first version supports odds ratios, ratios of predicted probabilities, and percentage-point differences derived from logistic regression. You can compare two categories, two numeric values, or request several comparisons in one call.

## Install

```r
install.packages("remotes")
remotes::install_github("larasouthard/guardrails")
```

## Quick example

```r
library(guardrails)

model <- glm(am ~ mpg, data = mtcars, family = binomial())

logistic_comms(
  model,
  predictor = "mpg",
  group = 25,
  reference = 20,
  type = "numeric",
  measure = c("odds_ratio", "probability_ratio", "percentage_points"),
  event = "have a manual transmission"
)
```

Use `?logistic_comms` for the full argument reference.
