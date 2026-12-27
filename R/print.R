#' Print Method for Regression Conformal Objects
#'
#' @param x A `predictset_reg` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
print.predictset_reg <- function(x, ...) {
  method_names <- c(
    split = "Split Conformal",
    cv_plus = "CV+",
    jackknife_plus = "Jackknife+",
    jackknife = "Jackknife",
    cqr = "Conformalized Quantile Regression",
    mondrian = "Mondrian (Group-Conditional)",
    weighted = "Weighted Conformal"
  )
  method_label <- method_names[x$method]

  cli_h1("Conformal Prediction Intervals ({method_label})")
  bullets <- c(
    "*" = "Coverage target: {(1 - x$alpha) * 100}%",
    "*" = "Training: {.val {x$n_train}} | Calibration: {.val {x$n_cal}} | Predictions: {.val {length(x$pred)}}"
  )
  if (x$method == "cv_plus") {
    bullets <- c(bullets,
      "*" = "Median residual: {.val {round(stats::median(x$residuals), 4)}}"
    )
  } else if (x$method == "jackknife_plus") {
    bullets <- c(bullets,
      "*" = "Median LOO residual: {.val {round(stats::median(x$loo_residuals), 4)}}"
    )
  } else if (x$method == "weighted" &&
             length(unique(x$quantile_by_point)) > 1) {
    bullets <- c(bullets,
      "*" = "Conformal quantile: {.val {round(min(x$quantile_by_point), 4)}} to {.val {round(max(x$quantile_by_point), 4)}} across test points (median {.val {round(x$quantile, 4)}})"
    )
  } else if (x$method == "mondrian") {
    by_group <- mondrian_quantiles(x)
    bullets <- c(bullets, "*" = "Conformal quantile by group: {by_group}")
  } else {
    bullets <- c(bullets,
      "*" = "Conformal quantile: {.val {round(x$quantile, 4)}}"
    )
  }
  bullets <- c(bullets,
    "*" = "Median interval width: {.val {round(median(interval_width(x)), 4)}}"
  )
  if (isTRUE(x$train_approximation)) {
    bullets <- c(bullets,
      "!" = "Intervals are for the training data, which the models have seen, and carry no coverage guarantee. Supply {.arg x_new} for {method_label} intervals on new data."
    )
  }
  n_empty <- sum(x$lower > x$upper)
  if (n_empty > 0) {
    bullets <- c(bullets,
      "!" = "{n_empty} interval{?s} {?is/are} empty, with the lower bound above the upper: the quantile models are too wide there."
    )
  }
  if (any(!is.finite(x$upper - x$lower))) {
    reason <- switch(x$method,
      weighted = "the test point holds more than {x$alpha * 100}% of the total weight",
      mondrian = "too few calibration points in the group for {.code alpha = {x$alpha}}",
      "too few calibration points for {.code alpha = {x$alpha}}"
    )
    bullets <- c(bullets,
      "!" = paste0("{sum(!is.finite(x$upper - x$lower))} interval{?s} {?is/are} unbounded: ", reason, ".")
    )
  }
  cli_bullets(bullets)
  invisible(x)
}

# "high 5.09, low 0.822": the quantiles in use, not the pooled one kept for
# groups with no calibration data
mondrian_quantiles <- function(x) {
  q <- x$group_quantiles
  shown <- utils::head(q, 6)
  text <- paste(names(shown), signif(shown, 4), collapse = ", ")
  if (length(q) > 6) text <- paste0(text, ", and ", length(q) - 6, " more")
  text
}

#' Print Method for Classification Conformal Objects
#'
#' @param x A `predictset_class` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
print.predictset_class <- function(x, ...) {
  method_names <- c(
    aps = "Adaptive Prediction Sets",
    raps = "Regularized Adaptive Prediction Sets",
    lac = "Least Ambiguous Classifier",
    mondrian = "Mondrian (Group-Conditional)"
  )
  method_label <- method_names[x$method]
  by_group <- if (x$method == "mondrian") mondrian_quantiles(x)

  sizes <- vapply(x$sets, length, integer(1))

  cli_h1("Conformal Prediction Sets ({method_label})")
  cli_bullets(c(
    "*" = "Coverage target: {(1 - x$alpha) * 100}%",
    "*" = "Classes: {.val {x$classes}}",
    "*" = "Training: {.val {x$n_train}} | Calibration: {.val {x$n_cal}} | Predictions: {.val {length(x$sets)}}",
    "*" = if (!is.null(by_group)) "Conformal quantile by group: {by_group}",
    "*" = "Median set size: {.val {median(sizes)}} | Mean set size: {.val {round(mean(sizes), 2)}}"
  ))
  invisible(x)
}

#' Print Method for ACI Objects
#'
#' @param x A `predictset_aci` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
print.predictset_aci <- function(x, ...) {
  cli_h1("Adaptive Conformal Inference")
  cli_bullets(c(
    "*" = "Target coverage: {(1 - x$alpha) * 100}%",
    "*" = "Observations: {.val {x$n}}",
    "*" = "Learning rate (gamma): {.val {x$gamma}}",
    "*" = "Empirical coverage: {round(x$coverage * 100, 1)}%",
    "*" = "Alpha range: [{.val {round(min(x$alphas), 4)}}, {.val {round(max(x$alphas), 4)}}]"
  ))
  invisible(x)
}

#' Print Method for Model Specifications
#'
#' @param x A `predictset_model` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
print.predictset_model <- function(x, ...) {
  cli_h1("Conformal Prediction Model Specification")
  cli_bullets(c(
    "*" = "Type: {.val {x$type}}"
  ))
  invisible(x)
}
