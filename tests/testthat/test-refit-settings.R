# A refit must be the model that was supplied, whatever has happened since to
# the variables in its call.

linear <- function() {
  set.seed(1)
  d <- data.frame(a = rnorm(200), b = rnorm(200))
  d$y <- 2 * d$a + d$b^2 + rnorm(200)
  d
}
new_rows <- cbind(a = c(-1, 0, 1), b = c(0, 1, 2))

test_that("ranger models fitted in a loop keep their own settings", {
  skip_if_not_installed("ranger")
  d <- linear()
  fits <- list()
  for (size in c(1, 60)) {
    fits <- c(fits, list(ranger::ranger(y ~ a + b, data = d, min.node.size = size,
                                        num.trees = 30, seed = 1)))
  }
  sizes <- vapply(fits, function(m) {
    expect_no_warning(r <- conformal_split(as.matrix(d[1:2]), d$y, m, new_rows, seed = 1))
    r$fitted_model$min.node.size
  }, numeric(1))
  expect_equal(sizes, c(1, 60))
})

test_that("a glm keeps the family it was fitted with", {
  d <- linear()
  d$n <- rpois(200, exp(d$a / 2))
  fam <- poisson()
  m <- glm(n ~ a, family = fam, data = d)
  fam <- gaussian()
  r <- conformal_split(as.matrix(d[1:2]), d$n, m, new_rows, seed = 1)
  expect_equal(r$fitted_model$family$family, "poisson")
})

test_that("a setting that is not kept on the object is a warning", {
  d <- linear()
  k <- 0.3
  m <- loess(y ~ a, data = d, span = k)
  k <- 0.9
  expect_warning(
    try(conformal_split(as.matrix(d[1:2]), d$y, m, cbind(a = 0, b = 0), seed = 1), silent = TRUE),
    "span = k"
  )
  # A value in the call, or a package's function, cannot change
  expect_no_warning(conformal_split(as.matrix(d[1:2]), d$y, lm(y ~ a, data = d), new_rows))
  expect_no_warning(conformal_split(as.matrix(d[1:2]), d$y,
                                    glm(y ~ a, family = gaussian, data = d), new_rows))
})

test_that("a refit finds variables where the model was fitted", {
  fit_inside <- function(d) {
    keep <- 0.8
    loess(y ~ a, data = d, span = keep, surface = "direct")
  }
  d <- linear()
  # loess() looks its data up in base R's namespace, `span` in the formula's
  r <- suppressWarnings(conformal_split(as.matrix(d[1:2]), d$y, fit_inside(d), new_rows, seed = 1))
  expect_equal(r$fitted_model$pars$span, 0.8)
})

test_that("printing a refitted model does not print its data", {
  d <- linear()
  r <- conformal_split(as.matrix(d[1:2]), d$y, lm(y ~ a, data = d), new_rows)
  expect_lt(sum(nchar(capture.output(print(r$fitted_model)))), 400)
})

test_that("ranger models are refitted however they were called", {
  skip_if_not_installed("ranger")
  d <- named_data(100)
  df <- data.frame(y = d$y, d$x)
  go <- function(fit) conformal_split(d$x, d$y, fit, d$x[1:3, ], seed = 1)
  named <- go(ranger::ranger(formula = y ~ ., data = df, seed = 1, num.trees = 20,
                             num.threads = 1))
  unnamed <- go(ranger::ranger(y ~ ., df, seed = 1, num.trees = 20,
                               num.threads = 1))
  expect_equal(unnamed$pred, named$pred)
  expect_equal(unnamed$fitted_model$num.trees, 20)
})

test_that("a subset that goes with the rows of the original data is refused", {
  d <- linear()
  x <- as.matrix(d[1:2])
  go <- function(m) suppressWarnings(conformal_split(x, d$y, m, new_rows, seed = 1))
  keep <- d$b > 0
  expect_error(go(lm(y ~ a, d, subset = 1:20)), "rows of the original data")
  expect_error(go(lm(y ~ a, d, subset = -3)), "rows of the original data")
  expect_error(go(lm(y ~ a, d, subset = keep)), "rows of the original data")
  # The name of a column is in these, but not the column of the new data
  expect_error(go(lm(y ~ a, d, subset = d$b > 0)), "rows of the original data")
  expect_error(go(lm(y ~ a, d, subset = which(d$b > 0))), "rows of the original data")
  expect_error(go(lm(y ~ a, d, subset = which(with(d, b > 0)))), "rows of the original data")
  expect_error(go(lm(y ~ a, d, subset = d$b > 0 & a > 0)), "rows of the original data")
  # Also when the number of rows happens to be that of the training split
  half <- d[1:100, ]
  expect_error(go(lm(y ~ a, half, subset = half$b > 0)), "rows of the original data")
})

test_that("a subset that is a rule on columns is applied to the training split", {
  d <- linear()
  x <- as.matrix(d[1:2])
  expect_no_warning(
    r <- conformal_split(x, d$y, lm(y ~ a, d, subset = b > 0), new_rows, seed = 1)
  )
  expect_lt(nobs(r$fitted_model), r$n_train)
  limit <- 0
  b <- d$b # A vector outside the data with the name of a column
  for (m in list(lm(y ~ a, d, subset = which(b > 0)), lm(y ~ a, d, subset = b > limit),
                 lm(y ~ a, d, subset = b > 0 & !is.na(y)),
                 lm(y ~ a, d, subset = as.integer(cut(b, c(-Inf, 0, Inf))) == 2))) {
    s <- suppressWarnings(conformal_split(x, d$y, m, new_rows, seed = 1))
    expect_equal(coef(s$fitted_model), coef(r$fitted_model))
  }
})

test_that("weights that go with the rows of the original data are refused", {
  d <- linear()
  d$w <- seq(0.1, 5, length.out = 200)
  x <- as.matrix(d[c("a", "b", "w")])
  new <- cbind(new_rows, w = 1)
  half <- d[1:100, ]
  w <- half$w
  go <- function(m) conformal_split(x, d$y, m, new, seed = 1)
  expect_error(go(lm(y ~ a, half, weights = half$w)), "weights = half\\$w.*rows of the original data")
  expect_error(go(lm(y ~ a, half, offset = half$w)), "offset = half\\$w.*rows of the original data")
  # `w` is a column here, whatever else has that name, and lines up with the split
  r <- go(lm(y ~ a, half, weights = w))
  rows <- match(r$fitted_model$model$y, d$y)
  expect_equal(unname(r$fitted_model$weights), d$w[rows])
})

test_that("ranger's case weights are held to the same rule", {
  skip_if_not_installed("ranger")
  d <- linear()
  m <- ranger::ranger(y ~ a + b, d[1:100, ], case.weights = rep(c(1, 9), 50),
                      num.trees = 10, seed = 1)
  expect_error(conformal_split(as.matrix(d[1:2]), d$y, m, new_rows, seed = 1),
               "rows of the original data")
})
