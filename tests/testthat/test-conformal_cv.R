test_that("conformal_cv returns correct structure", {
  data <- make_regression_data(100, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  result <- conformal_cv(data$x, data$y, model = test_reg_model,
                          x_new = x_new, n_folds = 5, seed = 42)

  expect_s3_class(result, "predictset_reg")
  expect_equal(result$method, "cv_plus")
  expect_length(result$pred, 20)
  expect_true(all(result$lower <= result$upper))
})

test_that("conformal_cv needs x_new", {
  data <- make_regression_data(100, 3)
  expect_error(conformal_cv(data$x, data$y, model = test_reg_model), "x_new")
  expect_error(conformal_cv(data$x, data$y, model = test_reg_model, x_new = NULL), "x_new")
})

test_that("conformal_cv achieves approximate coverage", {
  data <- make_regression_data(500, 3)
  n_test <- 200
  x_new <- matrix(rnorm(n_test * 3), ncol = 3)
  y_new <- x_new[, 1] * 2 + x_new[, 2] + rnorm(n_test, sd = 0.5)

  result <- conformal_cv(data$x, data$y, model = test_reg_model,
                          x_new = x_new, n_folds = 5, alpha = 0.10, seed = 42)

  cov <- coverage(result, y_new)
  expect_gt(cov, 0.75)
})

test_that("conformal_cv validates n_folds", {
  data <- make_regression_data(100, 3)
  expect_error(conformal_cv(data$x, data$y, test_reg_model, data$x, n_folds = 1), "n_folds")
  expect_error(conformal_cv(data$x, data$y, test_reg_model, data$x, n_folds = 101), "n_folds")
})

test_that("the CV+ help page gives the bound of Theorem 4", {
  rd <- help_db("predictset")
  skip_if_not("conformal_cv.Rd" %in% names(rd))
  txt <- gsub("\\s+", " ", paste(capture.output(tools::Rd2txt(
    rd[["conformal_cv.Rd"]], options = list(underline_titles = FALSE)
  )), collapse = " "))
  # Barber et al. (2021), Theorem 4
  bound <- function(n, K, alpha) {
    1 - 2 * alpha - min(2 * (1 - 1 / K) / (n / K + 1), (1 - K / n) / (K + 1))
  }
  expect_match(txt, "Theorem 4")
  expect_match(txt, sprintf("%.3f for 100", bound(100, 10, 0.1)))
  expect_match(txt, sprintf("%.3f for 500", bound(500, 10, 0.1)))
})
