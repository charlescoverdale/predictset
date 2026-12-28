#' Jackknife+ Conformal Prediction Intervals
#'
#' Constructs prediction intervals using the Jackknife+ method of
#' Barber et al. (2021), which uses leave-one-out models and has a
#' finite-sample coverage guarantee.
#'
#' The Jackknife+ method fits n leave-one-out models and uses each model's
#' prediction at the test point, shifted by the corresponding LOO residual,
#' to construct the interval. This is distinct from basic jackknife, which
#' centres a single full-model prediction and adds a quantile of the LOO
#' residuals.
#'
#' @details
#' The Jackknife+ theoretical coverage guarantee is \eqn{1 - 2\alpha}, not
#' \eqn{1 - \alpha} (Barber et al. 2021, Theorem 1). This is weaker than
#' split conformal's \eqn{1 - \alpha} guarantee. In practice, Jackknife+
#' coverage is typically much closer to \eqn{1 - \alpha}. The guarantee needs a
#' model whose fit does not depend on the order of the rows.
#'
#' The interval bounds are the \eqn{\lfloor \alpha (n+1) \rfloor}-th and
#' \eqn{\lceil (1-\alpha)(n+1) \rceil}-th smallest values. When an index falls
#' outside \eqn{1, \ldots, n} the corresponding bound is infinite, which
#' happens for \eqn{n < 1/\alpha - 1} (fewer than 9 observations at
#' \code{alpha = 0.10}).
#'
#' @param x A numeric matrix or data frame of predictor variables.
#' @param y A numeric vector of response values.
#' @param model A fitted model object (e.g., from [lm()]), a [make_model()]
#'   specification, or a formula (which will fit a linear model).
#' @param x_new A numeric matrix or data frame of new predictor variables.
#'   Columns are matched to `x` by name when both have column names, and by
#'   position otherwise.
#'   If `NULL`, intervals are computed for the training data. These carry no
#'   guarantee, because nearly all the leave-one-out models have seen each row.
#' @param alpha Miscoverage level. Default `0.10` gives 90 percent prediction
#'   intervals.
#' @param plus Logical. If `TRUE` (default), uses the Jackknife+ method.
#'   If `FALSE`, uses the basic jackknife, which has no coverage guarantee
#'   (Barber et al. 2021, Theorem 2).
#' @param verbose Logical. If `TRUE`, shows a progress bar during LOO fitting.
#'   Default `FALSE`.
#' @param seed Optional random seed for reproducible data splitting.
#'
#' @return A `predictset_reg` object. See [conformal_split()] for details.
#'   The `method` component is `"jackknife_plus"` or `"jackknife"`.
#'   Additional components include `loo_models` (list of n leave-one-out
#'   fitted models) and `loo_residuals` (numeric vector of LOO absolute
#'   residuals).
#'
#' @references
#' Barber, R.F., Candes, E.J., Ramdas, A. and Tibshirani, R.J. (2021).
#' Predictive inference with the jackknife+.
#' *Annals of Statistics*, 49(1), 486-507.
#' \doi{10.1214/20-AOS1965}
#'
#' @examples
#' set.seed(42)
#' n <- 50
#' x <- matrix(rnorm(n * 2), ncol = 2)
#' y <- x[, 1] + rnorm(n)
#' x_new <- matrix(rnorm(10 * 2), ncol = 2)
#'
#' \donttest{
#' result <- conformal_jackknife(x, y, model = y ~ ., x_new = x_new)
#' print(result)
#' }
#'
#' @family regression methods
#' @export
conformal_jackknife <- function(x, y, model, x_new = NULL, alpha = 0.10,
                                 plus = TRUE, verbose = FALSE, seed = NULL) {
  columns <- x_columns(x)
  x <- validate_x(x, "x")
  y <- validate_y_reg(y)
  alpha <- validate_alpha(alpha)
  plus <- validate_flag(plus, "plus")
  verbose <- validate_flag(verbose, "verbose")
  n <- nrow(x)

  if (n != length(y)) {
    cli_abort("{.arg x} and {.arg y} must have the same number of observations.")
  }

  mod <- resolve_model(model, type = "regression")
  local_seed(seed)

  if (n > 500) {
    cli_inform("Fitting {n} leave-one-out models...")
  }

  # Leave-one-out: fit n models, compute LOO predictions at training points
  loo_models <- vector("list", n)
  loo_preds <- numeric(n)

  if (verbose) {
    cli_progress_bar("Fitting LOO models", total = n)
  }
  for (i in seq_len(n)) {
    train_idx <- setdiff(seq_len(n), i)
    loo_models[[i]] <- mod$train_fun(x[train_idx, , drop = FALSE], y[train_idx])
    loo_preds[i] <- predict_reg(mod, loo_models[[i]], x[i, , drop = FALSE],
                                "the held-out data")
    if (verbose) cli_progress_update()
  }
  if (verbose) cli_progress_done()

  loo_residuals <- abs(y - loo_preds)

  # Fit full model on all data for point prediction
  fitted_all <- mod$train_fun(x, y)

  # Determine test points
  if (!is.null(x_new)) {
    x_new <- validate_x_new(columns, x_new)
    x_test <- x_new
  } else {
    x_test <- x
  }

  # Full-model point predictions
  yhat_all <- predict_reg(mod, fitted_all, x_test)
  n_test <- nrow(x_test)

  if (plus) {
    # Jackknife+ (Barber et al. 2021):
    # For each test point j, compute yhat_{-i}(x_test_j) from each LOO model,
    # then lower = quantile of {yhat_{-i} - R_i}, upper = quantile of {yhat_{-i} + R_i}
    intervals <- jackknife_plus_intervals(x_test, mod, loo_models,
                                          loo_residuals, alpha, n)
    lower <- intervals$lower
    upper <- intervals$upper
    method <- "jackknife_plus"
  } else {
    # Basic jackknife: centre on full-model prediction +/- quantile of LOO residuals
    q <- conformal_quantile(loo_residuals, alpha)
    lower <- yhat_all - q
    upper <- yhat_all + q
    method <- "jackknife"
  }

  structure(list(
    pred = yhat_all,
    lower = lower,
    upper = upper,
    alpha = alpha,
    method = method,
    scores = loo_residuals,
    quantile = if (!plus) q else NA_real_,
    n_cal = n,
    n_train = n,
    fitted_model = fitted_all,
    model = mod,
    loo_models = loo_models,
    loo_residuals = loo_residuals,
    train_approximation = is.null(x_new),
    columns = columns
  ), class = "predictset_reg")
}


#' Compute Jackknife+ intervals for a set of test points
#'
#' Each leave-one-out model is asked for its predictions at every test point in
#' a single call, giving `n` calls to `predict_fun` rather than `n * n_test`.
#'
#' @param x_test Matrix of test points.
#' @param mod Model specification with predict_fun.
#' @param loo_models List of n leave-one-out fitted models.
#' @param loo_residuals Numeric vector of LOO absolute residuals.
#' @param alpha Miscoverage level.
#' @param n Number of training observations.
#'
#' @return List with `lower` and `upper` numeric vectors.
#'
#' @noRd
jackknife_plus_intervals <- function(x_test, mod, loo_models, loo_residuals,
                                     alpha, n) {
  n_test <- nrow(x_test)

  # loo_pred_matrix[j, i] = yhat_{-i}(x_test_j)
  loo_pred_matrix <- matrix(NA_real_, nrow = n_test, ncol = n)
  for (i in seq_len(n)) {
    loo_pred_matrix[, i] <- predict_reg(mod, loo_models[[i]], x_test)
  }

  # floor(alpha (n + 1)) and ceiling((1 - alpha)(n + 1)) add up to n + 1
  k_hi <- conformal_rank(n, alpha)
  k_lo <- n + 1 - k_hi

  lower <- numeric(n_test)
  upper <- numeric(n_test)
  for (j in seq_len(n_test)) {
    lower[j] <- order_stat(sort(loo_pred_matrix[j, ] - loo_residuals),
                           k_lo, "lower")
    upper[j] <- order_stat(sort(loo_pred_matrix[j, ] + loo_residuals),
                           k_hi, "upper")
  }

  list(lower = lower, upper = upper)
}
