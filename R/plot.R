#' Plot Method for Regression Conformal Objects
#'
#' Creates a base R plot showing prediction intervals. Points are ordered
#' by predicted value, with intervals shown as vertical segments.
#'
#' @param x A `predictset_reg` object.
#' @param max_points Maximum number of points to display. Default `200`.
#'   If there are more predictions, that many are shown, evenly spaced by
#'   predicted value.
#' @param ... Additional arguments passed to [plot()], such as `main`, `xlab` or
#'   `ylim`.
#'
#' @return The input object, invisibly.
#'
#' @examples
#' set.seed(42)
#' x <- matrix(rnorm(200 * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(200)
#' x_new <- matrix(rnorm(50 * 3), ncol = 3)
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' plot(result)
#'
#' @export
plot.predictset_reg <- function(x, max_points = 200, ...) {
  ord <- order(x$pred)[shown_points(length(x$pred), max_points)]
  pred <- x$pred[ord]
  lower <- x$lower[ord]
  upper <- x$upper[ord]

  # Unbounded intervals are a legitimate result at small n or small alpha.
  # Draw them to the edge of the finite range rather than failing on ylim.
  finite_vals <- c(lower[is.finite(lower)], upper[is.finite(upper)], pred)
  if (length(finite_vals) == 0) {
    cli_abort("All prediction intervals are unbounded; there is nothing to plot.")
  }
  ylim <- range(finite_vals)
  if (any(!is.finite(c(lower, upper)))) {
    cli_inform("{sum(!is.finite(lower) | !is.finite(upper))} interval{?s} {?is/are} unbounded and {?is/are} clipped to the plot range.")
    pad <- diff(ylim) * 0.05
    ylim <- ylim + c(-pad, pad)
    lower[!is.finite(lower)] <- ylim[1]
    upper[!is.finite(upper)] <- ylim[2]
  }

  method_names <- c(
    split = "Split Conformal",
    cv_plus = "CV+",
    jackknife_plus = "Jackknife+",
    jackknife = "Jackknife",
    cqr = "CQR",
    mondrian = "Mondrian",
    weighted = "Weighted Conformal"
  )

  settings <- utils::modifyList(list(
    ylim = ylim,
    xlab = "Observation (ordered by prediction)",
    ylab = "Predicted value",
    main = paste0(method_names[x$method],
                  " (", (1 - x$alpha) * 100, "% intervals)"),
    pch = 16, cex = 0.5
  ), list(...))
  do.call(graphics::plot, c(list(seq_along(pred), pred), settings))
  drawn <- lower <= upper  # an empty interval has nothing to draw
  segments(seq_along(pred)[drawn], lower[drawn], seq_along(pred)[drawn], upper[drawn],
           col = grDevices::adjustcolor("steelblue", alpha.f = 0.4))
  do.call(graphics::points, c(list(seq_along(pred), pred),
                              settings[intersect(names(settings), c("pch", "cex", "col", "bg"))]))

  invisible(x)
}

# Which of n points to draw: all of them, or max_points spread evenly. A random
# choice would move the user's random numbers.
shown_points <- function(n, max_points) {
  max_points <- validate_whole(max_points, "max_points", 2, Inf)
  if (n <= max_points) seq_len(n) else unique(round(seq(1, n, length.out = max_points)))
}

#' Plot Method for Classification Conformal Objects
#'
#' Creates a barplot showing the distribution of prediction set sizes.
#'
#' @param x A `predictset_class` object.
#' @param ... Additional arguments passed to [barplot()], such as `main` or
#'   `xlab`.
#'
#' @return The input object, invisibly.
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
#' plot(result)
#'
#' @export
plot.predictset_class <- function(x, ...) {
  sizes <- vapply(x$sets, length, integer(1))
  # Empty sets (allow_empty = TRUE) get a bar of their own
  tab <- table(factor(sizes, levels = min(1L, sizes):length(x$classes)))

  method_names <- c(
    aps = "APS",
    raps = "RAPS",
    lac = "LAC",
    mondrian = "Mondrian"
  )

  settings <- utils::modifyList(list(
    xlab = "Prediction set size",
    ylab = "Count",
    main = paste0(method_names[x$method],
                  " (", (1 - x$alpha) * 100, "% sets)"),
    col = "steelblue"
  ), list(...))
  do.call(graphics::barplot, c(list(tab), settings))

  invisible(x)
}

#' Plot Method for ACI Objects
#'
#' Creates a two-panel base R plot. The top panel shows prediction intervals
#' over time; the bottom panel shows the adaptive alpha trace. Steps whose
#' interval is the whole line or empty have nothing to draw, and are counted in
#' a message. The two panels fill the page, so the chart cannot share one with
#' others through `par(mfrow = )`.
#'
#' @param x A `predictset_aci` object.
#' @param max_points Maximum number of points to display, evenly spaced. Default
#'   `500`.
#' @param ... Additional arguments for the top panel, passed to [plot()], such as
#'   `main` or `ylim`.
#'
#' @return The input object, invisibly.
#'
#' @examples
#' set.seed(42)
#' n <- 100
#' y_true <- cumsum(rnorm(n, sd = 0.1)) + rnorm(n)
#' y_pred <- c(0, y_true[-n])
#'
#' \donttest{
#' result <- conformal_aci(y_pred, y_true, alpha = 0.10, gamma = 0.01)
#' plot(result)
#' }
#'
#' @export
plot.predictset_aci <- function(x, max_points = 500, ...) {
  idx <- shown_points(x$n, max_points)

  old_par <- graphics::par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))
  on.exit(graphics::par(old_par))

  # Top panel: intervals
  finite_lower <- x$lower[idx]
  finite_upper <- x$upper[idx]
  finite_lower[!is.finite(finite_lower)] <- NA
  finite_upper[!is.finite(finite_upper)] <- NA

  # Every interval is the whole line until there are enough past residuals
  bounds <- c(finite_lower, finite_upper)
  none_finite <- all(is.na(bounds))
  if (none_finite) {
    cli_inform("No interval has finite bounds yet, so the top panel is empty.")
    bounds <- c(0, 1)
  } else {
    whole <- sum(x$lower == -Inf & x$upper == Inf)
    empty <- sum(x$lower == Inf & x$upper == -Inf)
    undrawn <- c(
      if (whole > 0) paste(whole, "where the interval is the whole line"),
      if (empty > 0) paste(empty, "where it is empty")
    )
    if (length(undrawn) > 0) cli_inform("Steps not drawn: {undrawn}.")
  }

  settings <- utils::modifyList(list(
    ylim = range(bounds, na.rm = TRUE),
    yaxt = if (none_finite) "n" else "s",
    xlab = "Time", ylab = "Value",
    main = paste0("ACI (", (1 - x$alpha) * 100, "% intervals)")
  ), list(...))
  do.call(graphics::plot, c(list(idx, rep(NA_real_, length(idx))), settings))
  segments(idx, finite_lower, idx, finite_upper,
           col = grDevices::adjustcolor("steelblue", alpha.f = 0.3))

  # Bottom panel: alpha trace
  plot(idx, x$alphas[idx], type = "l", col = "darkred",
       xlab = "Time", ylab = expression(alpha[t]),
       main = "Adaptive alpha")
  graphics::abline(h = x$alpha, lty = 2, col = "grey50")

  invisible(x)
}
