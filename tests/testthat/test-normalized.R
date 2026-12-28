test_that("normalized conformal produces variable-width intervals", {
  set.seed(42)
  n <- 500
  x <- matrix(rnorm(n * 3), ncol = 3)
  # Heteroscedastic noise: variance depends on x[,1]
  y <- x[, 1] * 2 + rnorm(n, sd = abs(x[, 1]) + 0.1)
  x_new <- matrix(rnorm(100 * 3), ncol = 3)

  result <- conformal_split(x, y, model = test_reg_model, x_new = x_new,
                             score_type = "normalized", seed = 42)

  expect_s3_class(result, "predictset_reg")
  widths <- result$upper - result$lower
  # Normalized intervals should have varying widths
  expect_gt(sd(widths), 0)
  # Should have score_type field

  expect_equal(result$score_type, "normalized")
})

test_that("normalized conformal predict works on new data", {
  set.seed(42)
  n <- 200
  x <- matrix(rnorm(n * 3), ncol = 3)
  y <- x[, 1] * 2 + rnorm(n, sd = abs(x[, 1]) + 0.1)
  x_new <- matrix(rnorm(50 * 3), ncol = 3)

  result <- conformal_split(x, y, model = test_reg_model, x_new = x_new,
                             score_type = "normalized", seed = 42)

  x_new2 <- matrix(rnorm(10 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_equal(nrow(preds), 10)
  widths <- preds$upper - preds$lower
  expect_gt(sd(widths), 0)
  expect_true(all(preds$lower <= preds$upper))
})

test_that("absolute conformal produces constant-width intervals", {
  data <- make_regression_data(200, 3)
  x_new <- matrix(rnorm(50 * 3), ncol = 3)

  result <- conformal_split(data$x, data$y, model = test_reg_model,
                             x_new = x_new, score_type = "absolute", seed = 42)

  widths <- result$upper - result$lower
  expect_equal(length(unique(round(widths, 10))), 1)
})

test_that("a scale model that reaches zero warns and does not blow up", {
  gen <- function(n) {
    x <- cbind(a = rnorm(n))
    list(x = x, y = x[, 1] + rnorm(n) * exp(x[, 1]))
  }
  set.seed(1)
  warned <- 0
  out <- replicate(150, {
    d <- gen(400)
    new <- gen(200)
    r <- withCallingHandlers(
      conformal_split(d$x, d$y, y ~ ., new$x, score_type = "normalized"),
      warning = function(w) {
        warned <<- warned + 1
        invokeRestart("muffleWarning")
      }
    )
    c(coverage(r, new$y), median(interval_width(r)))
  })
  expect_gt(warned, 150)
  # Exact expected coverage is 181/201 = 0.9005; the median width was 296,406
  expect_equal(mean(out[1, ]), 181 / 201, tolerance = 0.01)
  expect_lt(median(out[2, ]), 12)
})

test_that("the scale floor comes from the training data and has its units", {
  set.seed(4)
  x <- cbind(a = rnorm(300))
  y <- x[, 1] + rnorm(300) * exp(x[, 1])
  fit <- function(y) {
    suppressWarnings(conformal_split(x, y, y ~ ., x, score_type = "normalized",
                                     seed = 1))
  }
  r <- fit(y)
  line <- fitted(r$fitted_scale)
  expect_equal(r$scale_floor, mean(pmax(line, 0)) / 10)
  expect_equal(suppressWarnings(predict(r, x))$lower, r$lower)
  # Changing the units of y changes the widths by the same factor
  expect_equal(interval_width(fit(y * 1e-6)), interval_width(r) * 1e-6)
})
