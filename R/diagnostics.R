#' Empirical Coverage Rate
#'
#' Computes the fraction of true values that fall within the prediction
#' intervals (regression) or prediction sets (classification).
#'
#' @param object A `predictset_reg` or `predictset_class` object.
#' @param y_true A numeric vector (regression) or factor/character vector
#'   (classification) of true values, with the same length as the number of
#'   predictions.
#'
#' @return A single numeric value between 0 and 1 representing the empirical
#'   coverage rate, or `NA` with a warning if any value of `y_true` is missing.
#'   Class labels must be written as in the training data. It stops when none of them
#'   is, and warns when some are not, which count as not covered.
#'
#' @examples
#' set.seed(42)
#' n <- 500
#' x <- matrix(rnorm(n * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(n)
#' x_new <- matrix(rnorm(100 * 3), ncol = 3)
#' y_new <- x_new[, 1] * 2 + rnorm(100)
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' coverage(result, y_new)
#'
#' @family diagnostics
#' @export
coverage <- function(object, y_true) {
  UseMethod("coverage")
}

#' @rdname coverage
#' @export
coverage.predictset_reg <- function(object, y_true) {
  if (length(y_true) != length(object$pred)) {
    cli_abort("{.arg y_true} must have the same length as the number of predictions ({length(object$pred)}).")
  }
  check_numeric_truth(y_true)
  warn_missing_truth(y_true)
  mean(in_bounds(y_true, object$pred, object$lower, object$upper))
}

#' @rdname coverage
#' @export
coverage.predictset_class <- function(object, y_true) {
  y_true <- as.character(y_true)
  if (length(y_true) != length(object$sets)) {
    cli_abort("{.arg y_true} must have the same length as the number of predictions ({length(object$sets)}).")
  }
  check_label_truth(y_true, object$classes)
  warn_missing_truth(y_true)
  mean(label_covered(y_true, object$sets))
}

# Is each value in its interval? The bounds are a prediction plus or minus an earlier
# error, so a value that sits exactly on a bound can come out 1e-16 beyond it. That
# happens when few outcomes are possible, as with prices or counts.
in_bounds <- function(y_true, pred, lower, upper) {
  margin <- 1e-12 * pmax(abs(y_true), abs(pred))
  y_true >= lower - margin & y_true <= upper + margin
}

# Labels written another way than the model's classes, such as 1 for "yes", are in
# no set, which would read as a coverage of 0.
check_label_truth <- function(y_true, classes) {
  y_true <- as.character(y_true)
  known <- y_true[!is.na(y_true)] %in% classes
  unknown <- unique(y_true[!is.na(y_true)][!known])
  if (length(unknown) == 0) {
    return(invisible(NULL))
  }
  if (!any(known)) {
    cli_abort(c(
      "None of the labels in {.arg y_true} is a class of the model.",
      "x" = "Labels: {.val {unknown}}. Classes: {.val {classes}}."
    ))
  }
  cli_warn(c(
    "{sum(!known)} value{?s} of {.arg y_true} {?is/are} not a class of the model, and count{?s/} as not covered.",
    "x" = "Not a class: {.val {unknown}}. Classes: {.val {classes}}."
  ))
}

# Text is compared with numbers as text, which gives a wrong answer in silence.
check_numeric_truth <- function(y_true) {
  if (!is.numeric(y_true)) {
    cli_abort("{.arg y_true} must be numeric for prediction intervals, not {.cls {class(y_true)[1]}}.")
  }
  invisible(NULL)
}

# Is each label in its set? Unknown for a missing label, which is not a miss.
label_covered <- function(y_true, sets) {
  y_true <- as.character(y_true)
  covered <- vapply(seq_along(y_true), function(i) {
    y_true[i] %in% sets[[i]]
  }, logical(1))
  covered[is.na(y_true)] <- NA
  covered
}

warn_missing_truth <- function(y_true) {
  n_missing <- sum(is.na(y_true))
  if (n_missing > 0) {
    cli_warn(c(
      "{.arg y_true} has {n_missing} missing value{?s}, so coverage is unknown and {.code NA} is returned.",
      "i" = "Predict for the rows with known outcomes only to get their coverage."
    ))
  }
  invisible(NULL)
}

#' Prediction Interval Widths
#'
#' Returns the width of each prediction interval.
#'
#' @param object A `predictset_reg` object.
#'
#' @return A numeric vector of interval widths. An empty interval, with its lower
#'   bound above its upper one, has width 0. [conformal_cqr()] can return them.
#'
#' @examples
#' set.seed(42)
#' x <- matrix(rnorm(200 * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(200)
#' x_new <- matrix(rnorm(50 * 3), ncol = 3)
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' widths <- interval_width(result)
#' summary(widths)
#'
#' @family diagnostics
#' @export
interval_width <- function(object) {
  if (!inherits(object, "predictset_reg")) {
    cli_abort("{.fn interval_width} requires a {.cls predictset_reg} object.")
  }
  pmax(object$upper - object$lower, 0)
}

#' Prediction Set Sizes
#'
#' Returns the number of classes in each prediction set.
#'
#' @param object A `predictset_class` object.
#'
#' @return An integer vector of set sizes.
#'
#' @examples
#' set.seed(42)
#' n <- 300
#' x <- matrix(rnorm(n * 4), ncol = 4)
#' y <- factor(ifelse(x[,1] > 0, "A", "B"))
#' x_new <- matrix(rnorm(50 * 4), ncol = 4)
#'
#' clf <- make_model(
#'   train_fun = function(x, y) glm(y ~ ., data = data.frame(y = y, x),
#'                                   family = "binomial"),
#'   predict_fun = function(object, x_new) {
#'     df <- as.data.frame(x_new)
#'     names(df) <- paste0("X", seq_len(ncol(x_new)))
#'     p <- predict(object, newdata = df, type = "response")
#'     cbind(A = 1 - p, B = p)
#'   },
#'   type = "classification"
#' )
#'
#' result <- conformal_lac(x, y, model = clf, x_new = x_new)
#' sizes <- set_size(result)
#' table(sizes)
#'
#' @family diagnostics
#' @export
set_size <- function(object) {
  if (!inherits(object, "predictset_class")) {
    cli_abort("{.fn set_size} requires a {.cls predictset_class} object.")
  }
  vapply(object$sets, length, integer(1))
}

#' Empirical Coverage by Group
#'
#' Computes empirical coverage within each group, useful for diagnosing
#' conditional coverage violations.
#'
#' @param object A `predictset_reg` or `predictset_class` object.
#' @param y_true True values (numeric for regression, factor/character for
#'   classification).
#' @param groups A factor or character vector of group labels with the same
#'   length as the number of predictions.
#'
#' @return A data frame with columns `group`, `coverage`, `n`, and `target`.
#'   Rows with a missing group are left out, with a warning. Coverage is `NA`
#'   for a group with missing values in `y_true`.
#'
#' @examples
#' set.seed(42)
#' n <- 500
#' x <- matrix(rnorm(n * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(n)
#' x_new <- matrix(rnorm(200 * 3), ncol = 3)
#' y_new <- x_new[, 1] * 2 + rnorm(200)
#' groups <- factor(ifelse(x_new[, 1] > 0, "high", "low"))
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' coverage_by_group(result, y_new, groups)
#'
#' @family diagnostics
#' @export
coverage_by_group <- function(object, y_true, groups) {
  groups <- as.factor(groups)

  if (inherits(object, "predictset_reg")) {
    n_pred <- length(object$pred)
  } else if (inherits(object, "predictset_class")) {
    n_pred <- length(object$sets)
  } else {
    cli_abort("{.fn coverage_by_group} requires a {.cls predictset_reg} or {.cls predictset_class} object.")
  }

  if (length(y_true) != n_pred) {
    cli_abort("{.arg y_true} must have the same length as the number of predictions ({n_pred}).")
  }
  if (length(groups) != n_pred) {
    cli_abort("{.arg groups} must have the same length as the number of predictions ({n_pred}).")
  }
  if (inherits(object, "predictset_reg")) {
    check_numeric_truth(y_true)
    covered <- in_bounds(y_true, object$pred, object$lower, object$upper)
  } else {
    check_label_truth(y_true, object$classes)
    covered <- label_covered(y_true, object$sets)
  }

  warn_missing_truth(y_true)
  n_dropped <- sum(is.na(groups))
  if (n_dropped > 0) {
    cli_warn("Left out {n_dropped} row{?s} with no group.")
  }

  target <- 1 - object$alpha
  result <- data.frame(
    group = character(),
    coverage = numeric(),
    n = integer(),
    target = numeric(),
    stringsAsFactors = FALSE
  )

  for (g in levels(groups)) {
    idx <- which(groups == g)
    if (length(idx) == 0) next

    result <- rbind(result, data.frame(
      group = g,
      coverage = mean(covered[idx]),
      n = length(idx),
      target = target,
      stringsAsFactors = FALSE
    ))
  }

  result
}

#' Empirical Coverage by Prediction Bin
#'
#' Bins predictions into quantile-based groups and computes coverage within
#' each bin. Useful for detecting systematic under- or over-coverage as a
#' function of predicted value.
#'
#' @param object A `predictset_reg` object.
#' @param y_true A numeric vector of true response values.
#' @param bins Number of bins. Default `10`.
#'
#' @return A data frame with columns `bin`, `coverage`, `n`, and `mean_width`.
#'   Coverage is `NA` for a bin with missing values in `y_true`.
#'
#' @examples
#' set.seed(42)
#' n <- 500
#' x <- matrix(rnorm(n * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(n)
#' x_new <- matrix(rnorm(200 * 3), ncol = 3)
#' y_new <- x_new[, 1] * 2 + rnorm(200)
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' coverage_by_bin(result, y_new, bins = 5)
#'
#' @family diagnostics
#' @export
coverage_by_bin <- function(object, y_true, bins = 10) {
  if (!inherits(object, "predictset_reg")) {
    cli_abort("{.fn coverage_by_bin} requires a {.cls predictset_reg} object.")
  }
  if (length(y_true) != length(object$pred)) {
    cli_abort("{.arg y_true} must have the same length as the number of predictions ({length(object$pred)}).")
  }
  check_numeric_truth(y_true)
  bins <- validate_whole(bins, "bins", 1, Inf)

  warn_missing_truth(y_true)
  n <- length(object$pred)
  bins <- min(bins, n)

  # Quantile-based bins. Tied predictions (trees with few splits, binary
  # predictors) produce duplicate break points, which cut() rejects, so
  # collapse them and report however many distinct bins the data supports.
  breaks <- unique(stats::quantile(
    object$pred,
    probs = seq(0, 1, length.out = bins + 1),
    names = FALSE
  ))
  if (length(breaks) < 2) {
    cli_abort(c(
      "Cannot bin predictions: all {n} predicted value{?s} are identical.",
      "i" = "{.fn coverage_by_bin} needs variation in {.code object$pred}."
    ))
  }
  if (length(breaks) < bins + 1) {
    cli_warn("Tied predictions collapsed {bins} requested bin{?s} into {length(breaks) - 1}.")
  }
  breaks[1] <- breaks[1] - 1
  breaks[length(breaks)] <- breaks[length(breaks)] + 1
  bin_ids <- as.integer(cut(object$pred, breaks = breaks, include.lowest = TRUE))

  widths <- interval_width(object)
  covered <- in_bounds(y_true, object$pred, object$lower, object$upper)

  result <- data.frame(
    bin = integer(),
    coverage = numeric(),
    n = integer(),
    mean_width = numeric(),
    stringsAsFactors = FALSE
  )

  for (b in sort(unique(bin_ids))) {
    idx <- which(bin_ids == b)
    result <- rbind(result, data.frame(
      bin = b,
      coverage = mean(covered[idx]),
      n = length(idx),
      mean_width = mean(widths[idx]),
      stringsAsFactors = FALSE
    ))
  }

  result
}
