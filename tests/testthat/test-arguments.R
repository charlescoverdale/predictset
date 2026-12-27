reg <- function() {
  set.seed(1)
  x <- matrix(rnorm(200), ncol = 2)
  list(x = x, y = x[, 1] + rnorm(100), z = matrix(rnorm(20), ncol = 2))
}

test_that("true values given as text are an error, not a wrong answer", {
  d <- reg()
  fit <- conformal_split(d$x, d$y, y ~ ., d$z, seed = 1)
  truth <- as.character(d$z[, 1])
  expect_error(coverage(fit, truth), "must be numeric")
  expect_error(coverage(fit, factor(truth)), "must be numeric")
  expect_error(coverage_by_group(fit, truth, rep(1:2, 5)), "must be numeric")
  expect_error(coverage_by_bin(fit, truth), "must be numeric")
})

test_that("a model that returns a vector for one row works", {
  set.seed(1)
  x <- matrix(rnorm(400), ncol = 2)
  y <- factor(cut(x[, 1], c(-Inf, -0.5, 0.5, Inf), labels = c("lo", "mid", "hi")))
  drops <- make_model(function(x, y) NULL, function(o, z) {
    p <- cbind(lo = plogis(-z[, 1]), mid = 0.2, hi = plogis(z[, 1]))
    p <- p / rowSums(p)
    if (nrow(p) == 1) p[1, ] else p  # as nnet::multinom() does
  }, "classification")
  z <- matrix(rnorm(10), ncol = 2)
  all_rows <- conformal_lac(x, y, drops, z, seed = 1)
  expect_equal(predict(all_rows, z[2, , drop = FALSE])$sets, all_rows$sets[2])
  expect_equal(conformal_lac(x, y, drops, z[2, , drop = FALSE], seed = 1)$sets, all_rows$sets[2])
})

test_that("predict() on unequal weights says when weights_new is missing", {
  d <- reg()
  one <- conformal_weighted(d$x, d$y, y ~ ., d$z[1, , drop = FALSE],
                            weights = exp(d$x[, 1]), weights_new = 1, seed = 1)
  expect_warning(predict(one, d$z), "weights_new")
  equal <- conformal_weighted(d$x, d$y, y ~ ., d$z, seed = 1)
  expect_no_warning(predict(equal, d$z))
})

test_that("an empty CQR interval has width zero and is reported", {
  wide <- function(side) make_model(
    function(x, y) NULL, function(o, z) side * 5 * abs(z[, 1]), "regression")
  d <- reg()
  fit <- conformal_cqr(d$x, d$y, wide(-1), wide(1), d$z, alpha = 0.4, seed = 1)
  empty <- fit$lower > fit$upper
  expect_true(any(empty) && !all(empty))
  expect_equal(interval_width(fit)[empty], rep(0, sum(empty)))
  shown <- paste(cli::cli_fmt(print(fit)), collapse = " ")
  expect_match(shown, paste0(sum(empty), "\\s+intervals?\\s+(is|are)\\s+empty"))
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(fit))
})

test_that("jackknife intervals for the training data are flagged", {
  d <- reg()
  own <- conformal_jackknife(d$x[1:30, ], d$y[1:30], y ~ .)
  expect_true(own$train_approximation)
  expect_match(paste(cli::cli_fmt(print(own)), collapse = " "), "no\\s+coverage\\s+guarantee")
  new <- conformal_jackknife(d$x[1:30, ], d$y[1:30], y ~ ., d$z)
  expect_false(new$train_approximation)
})

test_that("arguments that would be ignored or misread are errors", {
  d <- reg()
  fit <- conformal_split(d$x, d$y, y ~ ., d$z, seed = 1)
  expect_error(predict(fit, d$z, groups_new = 1:10), "groups_new")
  expect_error(predict(fit, d$z, 5), "unnamed")
  expect_error(conformal_cv(d$x, d$y, y ~ ., d$z, n_folds = 2.5), "whole number")
  expect_error(conformal_cv(d$x, d$y, y ~ ., d$z, n_folds = 101), "from 2 to 100")
  expect_error(conformal_jackknife(d$x, d$y, y ~ ., d$z, plus = NA), "TRUE")
  expect_error(coverage_by_bin(fit, d$z[, 1], bins = c(2, 3)), "whole number")
  expect_error(conformal_pvalue(c(1, NA, 3), 2), "missing")
  expect_equal(conformal_pvalue(1:3, c(2, NA)), c(3 / 4, NA))
  probs <- make_model(function(x, y) NULL,
                      function(o, z) cbind(a = rep(0.5, nrow(z)), b = 0.5), "classification")
  yc <- rep(c("a", "b"), 50)
  expect_error(conformal_raps(d$x, yc, probs, d$z, k_reg = c(1, 2)), "whole number")
  expect_error(conformal_raps(d$x, yc, probs, d$z, k_reg = -3), "at least 0")
  expect_error(conformal_aps(d$x, yc, probs, d$z, randomize = NA), "TRUE")
})

test_that("charts take titles, labels and ranges, and leave random numbers alone", {
  d <- reg()
  x <- d$x[rep(1:100, 4), ]
  fit <- conformal_split(d$x, d$y, y ~ ., x, seed = 1)
  probs <- make_model(function(x, y) NULL,
                      function(o, z) cbind(a = plogis(z[, 1]), b = plogis(-z[, 1])), "classification")
  sets <- conformal_lac(d$x, ifelse(d$y > 0, "a", "b"), probs, d$z, seed = 1)
  series <- conformal_aci(rep(0, 600), d$y[rep(1:100, 6)], gamma = 0.3)
  pdf(NULL)
  on.exit(dev.off())
  set.seed(9)
  before <- .Random.seed
  expect_no_error(plot(fit, main = "a", xlab = "b", ylab = "c", ylim = c(-9, 9), pch = 2, col = "red"))
  expect_no_error(plot(sets, main = "a", xlab = "b", ylab = "c", col = "grey"))
  expect_message(plot(series, main = "a", ylim = c(-9, 9)), "not drawn: [0-9]+\\s+where")
  expect_identical(.Random.seed, before)
  expect_error(plot(fit, max_points = 0), "whole number")
})
