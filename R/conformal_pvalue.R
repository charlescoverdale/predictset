#' Conformal P-Values
#'
#' Computes conformal p-values for new observations given calibration
#' nonconformity scores. The p-value indicates how conforming a new
#' observation is relative to the calibration set.
#'
#' @param scores A numeric vector of calibration nonconformity scores.
#' @param new_scores A numeric vector of nonconformity scores for new
#'   observations. A missing score has a missing p-value.
#'
#' @return A numeric vector of p-values, one per element of `new_scores`.
#'   Each p-value is in (0, 1].
#'
#' @examples
#' # Calibration scores from a conformal split
#' set.seed(42)
#' cal_scores <- abs(rnorm(100))
#' new_scores <- abs(rnorm(5))
#'
#' pvals <- conformal_pvalue(cal_scores, new_scores)
#' print(pvals)
#'
#' @references
#' Vovk, V., Gammerman, A. and Shafer, G. (2005).
#' *Algorithmic Learning in a Random World*. Springer.
#'
#' @family diagnostics
#' @export
conformal_pvalue <- function(scores, new_scores) {
  if (!is.numeric(scores) || length(scores) == 0) {
    cli_abort("{.arg scores} must be a non-empty numeric vector.")
  }
  if (!is.numeric(new_scores) || length(new_scores) == 0) {
    cli_abort("{.arg new_scores} must be a non-empty numeric vector.")
  }
  if (anyNA(scores)) {
    cli_abort("{.arg scores} must not contain missing values.")
  }

  n <- length(scores)
  vapply(new_scores, function(s) {
    (1 + sum(scores >= s)) / (n + 1)
  }, numeric(1))
}


#' Adaptive Conformal Inference
#'
#' Implements basic Adaptive Conformal Inference (ACI) for sequential
#' prediction. The miscoverage level alpha is adjusted online based on
#' whether previous predictions covered the true values, maintaining
#' long-run coverage even under distribution shift.
#'
#' @details
#' Each interval uses the residuals of every earlier step. Until there are
#' enough of them the interval is the whole line, for the first 9 steps at
#' `alpha = 0.10`. Those steps count as covered in `coverage`.
#'
#' ACI provides asymptotic coverage guarantees under distribution drift, not
#' the finite-sample guarantees of split conformal prediction. The long-run
#' average coverage converges to \eqn{1 - \alpha} as the sequence length
#' grows (Gibbs and Candes, 2021).
#'
#' The miscoverage level is updated online as
#' \eqn{\alpha_{t+1} = \alpha_t + \gamma(\alpha - \mathrm{err}_t)}, where
#' \eqn{\mathrm{err}_t} indicates that \eqn{Y_t} fell outside the interval.
#' A miss lowers \eqn{\alpha_t} and so widens the next interval.
#'
#' \eqn{\alpha_t} is not clipped. When \eqn{\alpha_t \le 0} the interval is
#' the whole real line, and when \eqn{\alpha_t \ge 1} it is empty (returned
#' as `lower = Inf`, `upper = -Inf`). The coverage guarantee depends on this:
#' because the update telescopes, for any sequence of length \eqn{T} the
#' miscoverage rate is within \eqn{(\max(\alpha, 1 - \alpha) + \gamma) /
#' (\gamma T)} of \eqn{\alpha} (Gibbs and Candes, 2021). Clipping
#' \eqn{\alpha_t} to a fixed range discards misses and breaks this bound. At the
#' default \eqn{\gamma} of 0.005 the bound says nothing useful for sequences
#' shorter than about 200 steps.
#'
#' Results are sensitive to \eqn{\gamma}: too small and the method cannot track
#' a shift, too large and \eqn{\alpha_t} becomes volatile. Gibbs and Candes
#' (2024) remove this tuning problem by aggregating over a set of learning
#' rates; that extension is not implemented here.
#'
#' @param y_pred A numeric vector of point predictions (sequential).
#' @param y_true A numeric vector of true values (sequential). Missing values
#'   are an error, because each step depends on whether the last was covered.
#' @param alpha Target miscoverage level. Default `0.10`.
#' @param gamma Learning rate for alpha adjustment. Default `0.005`. Larger
#'   values adapt faster but are less stable.
#'
#' @return A list with components:
#' \describe{
#'   \item{lower}{Numeric vector of lower bounds (`-Inf` for the whole line,
#'     `Inf` for an empty interval).}
#'   \item{upper}{Numeric vector of upper bounds (`Inf` for the whole line,
#'     `-Inf` for an empty interval).}
#'   \item{covered}{Logical vector indicating whether each interval covered
#'     the true value.}
#'   \item{alphas}{Numeric vector of the adapted alpha values at each step.
#'     These can leave \eqn{[0, 1]}.}
#'   \item{coverage}{Overall empirical coverage.}
#' }
#'
#' @references
#' Gibbs, I. and Candes, E. (2021).
#' Adaptive conformal inference under distribution shift.
#' *Advances in Neural Information Processing Systems*, 34.
#' \doi{10.48550/arXiv.2106.00170}
#'
#' Gibbs, I. and Candes, E.J. (2024).
#' Conformal inference for online prediction with arbitrary distribution
#' shifts. *Journal of Machine Learning Research*, 25(162), 1-36.
#' <https://www.jmlr.org/papers/v25/22-1218.html>
#'
#' @examples
#' set.seed(42)
#' n <- 200
#' y_true <- cumsum(rnorm(n, sd = 0.1)) + rnorm(n)
#' y_pred <- c(0, y_true[-n])  # naive lag-1 prediction
#'
#' result <- conformal_aci(y_pred, y_true, alpha = 0.10, gamma = 0.01)
#' print(result$coverage)
#'
#' @family regression methods
#' @export
conformal_aci <- function(y_pred, y_true, alpha = 0.10, gamma = 0.005) {
  if (!is.numeric(y_pred) || !is.numeric(y_true)) {
    cli_abort("{.arg y_pred} and {.arg y_true} must be numeric vectors.")
  }
  n <- length(y_pred)
  if (n != length(y_true)) {
    cli_abort("{.arg y_pred} and {.arg y_true} must have the same length.")
  }
  if (n < 2) {
    cli_abort("At least 2 observations are required for ACI.")
  }

  if (anyNA(y_true) || anyNA(y_pred)) {
    steps <- which(is.na(y_true) | is.na(y_pred))
    cli_abort(c(
      "{.arg y_pred} and {.arg y_true} must not contain NA values.",
      "x" = "Missing at: {.val {steps}}.",
      "i" = "Each step needs to know whether the one before was covered. Leave out the steps with no outcome."
    ))
  }

  alpha <- validate_alpha(alpha)
  if (!is.numeric(gamma) || length(gamma) != 1 || is.na(gamma) || gamma <= 0) {
    cli_abort("{.arg gamma} must be a single positive number.")
  }

  lower <- numeric(n)
  upper <- numeric(n)
  covered <- logical(n)
  alphas <- numeric(n)
  residuals <- numeric(n)

  alpha_t <- alpha

  for (t in seq_len(n)) {
    alphas[t] <- alpha_t

    if (t == 1L) {
      # No calibration data yet; use Inf interval
      lower[t] <- -Inf
      upper[t] <- Inf
    } else {
      q <- conformal_quantile(residuals[seq_len(t - 1L)], alpha_t)
      lower[t] <- y_pred[t] - q
      upper[t] <- y_pred[t] + q
    }

    # Check coverage
    covered[t] <- in_bounds(y_true[t], y_pred[t], lower[t], upper[t])
    residuals[t] <- abs(y_true[t] - y_pred[t])

    # Gibbs and Candes (2021), Eq. 2: alpha_{t+1} = alpha_t + gamma(alpha - err_t).
    # A miss (err_t = 1) lowers alpha_t, which raises the quantile and widens the
    # next interval; coverage raises alpha_t and tightens it. Reversing these
    # operands turns the negative feedback into positive feedback and alpha_t
    # runs away. alpha_t is deliberately not clipped: the coverage bound comes
    # from this recursion telescoping, and conformal_quantile() maps
    # alpha_t <= 0 to Inf (whole line) and alpha_t >= 1 to -Inf (empty set).
    err_t <- if (covered[t]) 0 else 1
    alpha_t <- alpha_t + gamma * (alpha - err_t)
  }

  result <- list(
    lower = lower,
    upper = upper,
    covered = covered,
    alphas = alphas,
    coverage = mean(covered),
    alpha = alpha,
    gamma = gamma,
    n = n
  )
  class(result) <- "predictset_aci"
  result
}
