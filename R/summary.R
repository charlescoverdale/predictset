#' Summary Method for Regression Conformal Objects
#'
#' @param object A `predictset_reg` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
summary.predictset_reg <- function(object, ...) {
  widths <- interval_width(object)
  method_names <- c(
    split = "Split Conformal",
    cv_plus = "CV+",
    jackknife_plus = "Jackknife+",
    jackknife = "Jackknife",
    cqr = "Conformalized Quantile Regression",
    mondrian = "Mondrian (Group-Conditional)",
    weighted = "Weighted Conformal"
  )

  cli_h1("Summary: {method_names[object$method]}")
  cli_bullets(c(
    "*" = "Coverage target: {(1 - object$alpha) * 100}%",
    "*" = "Number of predictions: {.val {length(object$pred)}}",
    "*" = "Training observations: {.val {object$n_train}}",
    "*" = "Calibration observations: {.val {object$n_cal}}"
  ))
  cli_text("")
  cli_text("Interval widths:")
  cli_bullets(c(
    " " = "Min: {.val {round(min(widths), 4)}}",
    " " = "Q1:  {.val {round(quantile(widths, 0.25), 4)}}",
    " " = "Med: {.val {round(median(widths), 4)}}",
    " " = "Q3:  {.val {round(quantile(widths, 0.75), 4)}}",
    " " = "Max: {.val {round(max(widths), 4)}}"
  ))
  cli_text("")
  cli_text("Calibration scores:")
  score_bullets <- c(
    " " = "Min: {.val {round(min(object$scores), 4)}}",
    " " = "Med: {.val {round(median(object$scores), 4)}}",
    " " = "Max: {.val {round(max(object$scores), 4)}}"
  )
  if (object$method == "mondrian") {
    by_group <- mondrian_quantiles(object)
    score_bullets <- c(score_bullets, " " = "Conformal quantile by group: {by_group}")
  } else if (!object$method %in% c("cv_plus", "jackknife_plus")) {
    score_bullets <- c(score_bullets,
      " " = "Conformal quantile: {.val {round(object$quantile, 4)}}"
    )
  }
  cli_bullets(score_bullets)
  invisible(object)
}

#' Summary Method for Classification Conformal Objects
#'
#' @param object A `predictset_class` object.
#' @param ... Additional arguments (currently unused).
#'
#' @return The input object, invisibly.
#'
#' @export
summary.predictset_class <- function(object, ...) {
  sizes <- vapply(object$sets, length, integer(1))
  method_names <- c(
    aps = "Adaptive Prediction Sets",
    raps = "Regularized Adaptive Prediction Sets",
    lac = "Least Ambiguous Classifier",
    mondrian = "Mondrian (Group-Conditional)"
  )

  cli_h1("Summary: {method_names[object$method]}")
  cli_bullets(c(
    "*" = "Coverage target: {(1 - object$alpha) * 100}%",
    "*" = "Classes: {.val {object$classes}}",
    "*" = "Number of predictions: {.val {length(object$sets)}}",
    "*" = "Training observations: {.val {object$n_train}}",
    "*" = "Calibration observations: {.val {object$n_cal}}"
  ))
  cli_text("")
  cli_text("Set sizes:")
  cli_bullets(c(
    " " = "Min: {.val {min(sizes)}}",
    " " = "Med: {.val {median(sizes)}}",
    " " = "Max: {.val {max(sizes)}}",
    " " = "Mean: {.val {round(mean(sizes), 2)}}"
  ))

  # Distribution table
  tab <- table(sizes)
  cli_text("")
  cli_text("Set size distribution:")
  for (s in names(tab)) {
    pct <- round(100 * tab[s] / length(sizes), 1)
    cli_bullets(c(" " = "Size {s}: {.val {tab[s]}} ({pct}%)"))
  }

  invisible(object)
}
