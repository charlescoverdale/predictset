#' Regularized Adaptive Prediction Sets
#'
#' Constructs prediction sets using the Regularized Adaptive Prediction Sets
#' (RAPS) method of Angelopoulos et al. (2021). Extends APS with a
#' regularization penalty that encourages smaller prediction sets.
#'
#' @param x A numeric matrix or data frame of predictor variables.
#' @param y A factor (or character/integer vector coerced to factor) of class
#'   labels.
#' @param model A [make_model()] specification with `type = "classification"`,
#'   or a fitted model object that produces class probabilities.
#' @param x_new A numeric matrix or data frame of new predictor variables.
#'   Columns are matched to `x` by name when both have column names, and by
#'   position otherwise.
#' @param alpha Miscoverage level. Default `0.10` gives 90 percent prediction sets.
#' @param cal_fraction Fraction of data used for calibration. Default `0.5`.
#' @param seed Optional random seed. Set for the duration of the call only;
#'   the global random stream is restored on exit.
#' @param k_reg Regularization parameter controlling the number of classes
#'   exempt from the penalty. Default `1` (only the top class is unpenalized).
#' @param lambda Regularization strength, zero or more. Default `0.01`. Larger
#'   values penalize large sets more, which usually makes sets smaller but less
#'   adaptive to hard cases. Coverage holds for any value.
#' @param randomize Logical. If `TRUE` (the default), uses the randomized
#'   score and set construction. If `FALSE`, uses the deterministic
#'   simplification, which is markedly conservative. See [conformal_aps()].
#' @param allow_empty Logical. If `FALSE` (the default), an empty prediction
#'   set is replaced by the single most probable class.
#'
#' @return A `predictset_class` object. See [conformal_lac()] for
#'   details. The `method` component is `"raps"`.
#'
#' @references
#' Angelopoulos, A.N., Bates, S., Malik, J. and Jordan, M.I. (2021).
#' Uncertainty sets for image classifiers using conformal prediction.
#' *International Conference on Learning Representations*.
#' \doi{10.48550/arXiv.2009.14193}
#'
#' @examples
#' set.seed(42)
#' n <- 300
#' x <- matrix(rnorm(n * 4), ncol = 4)
#' y <- factor(sample(c("A", "B", "C"), n, replace = TRUE))
#' x_new <- matrix(rnorm(50 * 4), ncol = 4)
#'
#' clf <- make_model(
#'   train_fun = function(x, y) glm(y ~ ., data = data.frame(y = y, x),
#'                                   family = "binomial"),
#'   predict_fun = function(object, x_new) {
#'     df <- as.data.frame(x_new)
#'     names(df) <- paste0("X", seq_len(ncol(x_new)))
#'     p <- predict(object, newdata = df, type = "response")
#'     cbind(A = p / 2, B = p / 2, C = 1 - p)
#'   },
#'   type = "classification"
#' )
#'
#' \donttest{
#' result <- conformal_raps(x, y, model = clf, x_new = x_new,
#'                           k_reg = 1, lambda = 0.01)
#' print(result)
#' }
#'
#' @family classification methods
#' @export
conformal_raps <- function(x, y, model, x_new, alpha = 0.10,
                            cal_fraction = 0.5, k_reg = 1, lambda = 0.01,
                            randomize = TRUE, allow_empty = FALSE,
                            seed = NULL) {
  columns <- x_columns(x)
  x <- validate_x(x, "x")
  y <- validate_y_class(y)
  x_new <- validate_x_new(columns, x_new)
  alpha <- validate_alpha(alpha)
  k_reg <- validate_whole(k_reg, "k_reg", 0, Inf)
  randomize <- validate_flag(randomize, "randomize")
  allow_empty <- validate_flag(allow_empty, "allow_empty")
  if (!is.numeric(lambda) || length(lambda) != 1 || is.na(lambda) || lambda < 0) {
    cli_abort("{.arg lambda} must be a single number, zero or more.")
  }

  if (nrow(x) != length(y)) {
    cli_abort("{.arg x} and {.arg y} must have the same number of observations.")
  }

  mod <- resolve_model(model, type = "classification")

  local_seed(seed)

  split <- split_data(nrow(x), cal_fraction)
  x_train <- x[split$train, , drop = FALSE]
  y_train <- y[split$train]
  x_cal <- x[split$cal, , drop = FALSE]
  y_cal <- y[split$cal]

  fitted <- mod$train_fun(x_train, y_train)

  probs_cal <- label_probs(mod$predict_fun(fitted, x_cal), levels(y), nrow(x_cal))
  validate_probs(probs_cal, levels(y), "calibration probability matrix")

  scores <- raps_scores(probs_cal, y_cal, k_reg = k_reg, lambda = lambda,
                         randomize = randomize)
  q <- conformal_quantile(scores, alpha)

  probs_new <- label_probs(mod$predict_fun(fitted, x_new), levels(y), nrow(x_new))
  validate_probs(probs_new, levels(y), "probability matrix for x_new")

  result <- build_raps_sets(probs_new, q, k_reg = k_reg, lambda = lambda,
                            randomize = randomize, allow_empty = allow_empty)
  warn_saturated(result$sets, levels(y), "RAPS", randomize)

  structure(list(
    sets = result$sets,
    probs = result$probs,
    alpha = alpha,
    method = "raps",
    scores = scores,
    quantile = q,
    classes = levels(y),
    n_cal = length(split$cal),
    n_train = length(split$train),
    fitted_model = fitted,
    model = mod,
    k_reg = k_reg,
    lambda = lambda,
    randomize = randomize,
    allow_empty = allow_empty,
    columns = columns
  ), class = "predictset_class")
}
