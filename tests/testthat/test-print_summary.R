test_that("print.predictset_reg works", {
  data <- make_regression_data(100, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  result <- conformal_split(data$x, data$y, model = test_reg_model,
                             x_new = x_new, seed = 42)

  expect_no_error(capture.output(print(result), type = "message"))
  expect_invisible(print(result))
})

test_that("print.predictset_class works", {
  data <- make_classification_data(200, 4, n_classes = 2)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)

  result <- conformal_lac(data$x, data$y, test_class_model_binary,
                           x_new = x_new, seed = 42)

  expect_no_error(capture.output(print(result), type = "message"))
  expect_invisible(print(result))
})

test_that("summary.predictset_reg works", {
  data <- make_regression_data(100, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  result <- conformal_split(data$x, data$y, model = test_reg_model,
                             x_new = x_new, seed = 42)

  expect_no_error(capture.output(summary(result), type = "message"))
  expect_invisible(summary(result))
})

test_that("summary.predictset_class works", {
  data <- make_classification_data(200, 4, n_classes = 2)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)

  result <- conformal_lac(data$x, data$y, test_class_model_binary,
                           x_new = x_new, seed = 42)

  expect_no_error(capture.output(summary(result), type = "message"))
  expect_invisible(summary(result))
})

test_that("print() gives the reason an interval is unbounded", {
  d <- named_data(400)
  heavy <- conformal_weighted(d$x, d$y, y ~ ., d$x[1:2, ], exp(d$x[, 1]),
                              c(1, 5000), seed = 1)
  shown <- function(r) gsub("\\s+", " ", paste(cli::cli_fmt(print(r)), collapse = " "))
  expect_match(shown(heavy), "of the total weight")
  few <- conformal_split(d$x[1:12, ], d$y[1:12], y ~ a, d$x[1:2, ], seed = 1)
  expect_match(shown(few), "too few calibration points")
})
