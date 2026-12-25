#' Split Conformal Prediction Intervals
#'
#' Constructs prediction intervals using split conformal inference. The data
#' is split into training and calibration sets; nonconformity scores are
#' computed on the calibration set and used to form intervals on new data.
#'
#' @param x A numeric matrix or data frame of predictor variables.
#' @param y A numeric vector of response values.
#' @param model A fitted model object (e.g., from [lm()]), a [make_model()]
#'   specification, or a formula (which will fit a linear model). The response
#'   must not be transformed: see Details.
#' @param x_new A numeric matrix or data frame of new predictor variables for
#'   which to compute prediction intervals. Columns are matched to `x` by name
#'   when both have column names, and by position otherwise.
#' @param alpha Miscoverage level. Default `0.10` gives 90 percent prediction
#'   intervals.
#' @param cal_fraction Fraction of data used for calibration. Default `0.5`.
#' @param score_type Type of nonconformity score. `"absolute"` (default) uses
#'   absolute residuals and produces constant-width intervals. `"normalized"`
#'   divides residuals by a local scale estimate from `scale_model`, producing
#'   locally-adaptive interval widths.
#' @param scale_model A [make_model()] specification for predicting absolute
#'   residuals (used only when `score_type = "normalized"`). Must return
#'   positive predictions. If `NULL` and `score_type = "normalized"`, a
#'   default model is fitted using [lm()] on absolute residuals. Predictions
#'   below a tenth of the average scale predicted for the training data are
#'   raised to that value, with a warning if any are zero or negative.
#' @param seed Optional random seed for reproducible data splitting. Set for
#'   the duration of the call only; the global random stream is restored on
#'   exit.
#'
#' @details
#' A fitted model is refitted on the training split and predicted on the scale
#' of the response, so a Poisson [glm()] gives predicted means, not logs.
#'
#' A formula or fitted model with a transformed response, such as
#' `log(y) ~ x`, is an error, because the intervals are for `y` as supplied.
#' For intervals on the log scale, pass `log(y)` as `y`. For intervals on the
#' original scale, use [make_model()]:
#'
#' \preformatted{
#' make_model(
#'   train_fun = function(x, y) lm(log(y) ~ ., data = data.frame(y = y, x)),
#'   predict_fun = function(object, x_new) {
#'     exp(predict(object, newdata = as.data.frame(x_new)))
#'   },
#'   type = "regression"
#' )
#' }
#'
#' With `score_type = "normalized"` and the default scale model, a straight
#' line through the absolute residuals can fall to zero or below when the noise
#' grows faster than linearly. The floor described under `scale_model` keeps
#' the intervals from becoming very wide there. It uses the training data only,
#' so the coverage guarantee holds, but a scale model that is always positive
#' gives narrower intervals.
#'
#' @return A `predictset_reg` object (a list) with components:
#' \describe{
#'   \item{pred}{Numeric vector of point predictions for `x_new`.}
#'   \item{lower}{Numeric vector of lower bounds.}
#'   \item{upper}{Numeric vector of upper bounds.}
#'   \item{alpha}{The miscoverage level used.}
#'   \item{method}{Character string `"split"`.}
#'   \item{scores}{Numeric vector of calibration nonconformity scores.}
#'   \item{quantile}{The conformal quantile used to form intervals.}
#'   \item{n_cal}{Number of calibration observations.}
#'   \item{n_train}{Number of training observations.}
#'   \item{fitted_model}{The fitted model object.}
#'   \item{model}{The `predictset_model` specification.}
#'   \item{columns}{The training column names, and whether they were supplied.}
#'   \item{scale_floor}{The smallest scale used (normalised scores only).}
#' }
#'
#' @references
#' Lei, J., G'Sell, M., Rinaldo, A., Tibshirani, R.J. and Wasserman, L. (2018).
#' Distribution-free predictive inference for regression.
#' *Journal of the American Statistical Association*, 113(523), 1094-1111.
#' \doi{10.1080/01621459.2017.1307116}
#'
#' @examples
#' set.seed(42)
#' n <- 200
#' x <- matrix(rnorm(n * 3), ncol = 3)
#' y <- x[, 1] * 2 + rnorm(n)
#' x_new <- matrix(rnorm(50 * 3), ncol = 3)
#'
#' result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
#' print(result)
#'
#' @family regression methods
#' @export
conformal_split <- function(x, y, model, x_new, alpha = 0.10,
                             cal_fraction = 0.5,
                             score_type = c("absolute", "normalized"),
                             scale_model = NULL, seed = NULL) {
  columns <- x_columns(x)
  x <- validate_x(x, "x")
  y <- validate_y_reg(y)
  x_new <- validate_x_new(columns, x_new)
  alpha <- validate_alpha(alpha)
  score_type <- match.arg(score_type)

  if (nrow(x) != length(y)) {
    cli_abort("{.arg x} and {.arg y} must have the same number of observations.")
  }

  mod <- resolve_model(model, type = "regression")
  local_seed(seed)

  # Split data
  split <- split_data(nrow(x), cal_fraction)
  x_train <- x[split$train, , drop = FALSE]
  y_train <- y[split$train]
  x_cal <- x[split$cal, , drop = FALSE]
  y_cal <- y[split$cal]

  # Train
  fitted <- mod$train_fun(x_train, y_train)

  # Calibration predictions
  yhat_cal <- predict_reg(mod, fitted, x_cal, "calibration data")

  if (score_type == "normalized") {
    # Fit scale model on training residuals
    yhat_train <- predict_reg(mod, fitted, x_train, "training data")
    abs_resid_train <- abs(y_train - yhat_train)

    if (is.null(scale_model)) {
      scale_mod <- formula_model(y ~ ., type = "regression")
    } else {
      scale_mod <- resolve_model(scale_model, type = "regression")
    }

    fitted_scale <- scale_mod$train_fun(x_train, abs_resid_train)
    # The floor comes from the training data alone, so the scale stays a fixed
    # function of x at calibration and the coverage guarantee is unaffected.
    scale_floor <- scale_floor_from(
      predict_reg(scale_mod, fitted_scale, x_train, "training data")
    )
    sigma_cal <- predict_scale(scale_mod, fitted_scale, x_cal, scale_floor,
                               "calibration data")
    scores <- abs(y_cal - yhat_cal) / sigma_cal
    q <- conformal_quantile(scores, alpha)

    # Predictions on new data
    yhat_new <- predict_reg(mod, fitted, x_new)
    sigma_new <- predict_scale(scale_mod, fitted_scale, x_new, scale_floor)

    structure(list(
      pred = yhat_new,
      lower = yhat_new - q * sigma_new,
      upper = yhat_new + q * sigma_new,
      alpha = alpha,
      method = "split",
      score_type = "normalized",
      scores = scores,
      quantile = q,
      n_cal = length(split$cal),
      n_train = length(split$train),
      fitted_model = fitted,
      fitted_scale = fitted_scale,
      model = mod,
      scale_model = scale_mod,
      scale_floor = scale_floor,
      columns = columns
    ), class = "predictset_reg")
  } else {
    scores <- regression_scores(y_cal, yhat_cal)
    q <- conformal_quantile(scores, alpha)

    # Predictions on new data
    yhat_new <- predict_reg(mod, fitted, x_new)

    structure(list(
      pred = yhat_new,
      lower = yhat_new - q,
      upper = yhat_new + q,
      alpha = alpha,
      method = "split",
      score_type = "absolute",
      scores = scores,
      quantile = q,
      n_cal = length(split$cal),
      n_train = length(split$train),
      fitted_model = fitted,
      model = mod,
      columns = columns
    ), class = "predictset_reg")
  }
}

# Dividing by a scale close to zero gives an enormous score, which then sets the
# width of every interval, so estimates are kept above a share of the average.
scale_floor_from <- function(sigma_train) {
  floor <- SCALE_FLOOR * mean(pmax(sigma_train, 0))
  if (floor > 0) floor else MIN_SCALE
}

predict_scale <- function(scale_model, fitted_scale, x, floor, data = "x_new") {
  sigma <- predict_reg(scale_model, fitted_scale, x, data)
  low <- sum(sigma <= 0)
  if (low > 0) {
    cli_warn(c(
      "The scale model made zero or negative predictions for {low} of {nrow(x)} row{?s} of {data}.",
      "i" = "Those estimates are raised to {.val {signif(floor, 3)}}. The intervals keep their coverage but may be wider than they need to be."
    ))
  }
  pmax(sigma, floor)
}
