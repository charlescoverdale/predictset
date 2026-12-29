test_that("predict.predictset_reg works", {
  data <- make_regression_data(200, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  result <- conformal_split(data$x, data$y, model = test_reg_model,
                             x_new = x_new, seed = 42)

  x_new2 <- matrix(rnorm(10 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 10)
  expect_named(preds, c("pred", "lower", "upper"))
  expect_true(all(preds$lower <= preds$upper))
})

test_that("predict.predictset_reg works for CQR", {
  data <- make_regression_data(200, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  model_lo <- make_model(
    train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
    predict_fun = function(obj, x_new) {
      predict(obj, newdata = as.data.frame(x_new)) - 1.5
    },
    type = "regression"
  )
  model_hi <- make_model(
    train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
    predict_fun = function(obj, x_new) {
      predict(obj, newdata = as.data.frame(x_new)) + 1.5
    },
    type = "regression"
  )

  result <- conformal_cqr(data$x, data$y, model_lo, model_hi,
                            x_new = x_new, seed = 42)

  x_new2 <- matrix(rnorm(5 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_equal(nrow(preds), 5)
  expect_true(all(preds$lower <= preds$upper))
})

test_that("predict.predictset_class works", {
  data <- make_classification_data(200, 4, n_classes = 2)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)

  result <- conformal_lac(data$x, data$y,
                           model = test_class_model_binary,
                           x_new = x_new, seed = 42)

  x_new2 <- matrix(rnorm(10 * 4), ncol = 4)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "predictset_class")
  expect_length(preds$sets, 10)
})

test_that("predict.predictset_reg works for Mondrian with group quantiles", {
  set.seed(42)
  n <- 600
  x <- matrix(rnorm(n * 3), ncol = 3)
  groups <- factor(ifelse(x[, 1] > 0, "high", "low"))
  y <- x[, 1] * 2 + ifelse(groups == "high", 3, 0.3) * rnorm(n)
  x_new <- matrix(rnorm(50 * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian(x, y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  # Predict on new data with groups
  x_new2 <- matrix(rnorm(20 * 3), ncol = 3)
  groups_new2 <- factor(ifelse(x_new2[, 1] > 0, "high", "low"))
  preds <- predict(result, newdata = x_new2, groups_new = groups_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 20)
  expect_true(all(preds$lower <= preds$upper))

  # Intervals should differ by group (high-noise group gets wider intervals)
  high_idx <- which(groups_new2 == "high")
  low_idx <- which(groups_new2 == "low")
  if (length(high_idx) > 0 && length(low_idx) > 0) {
    high_widths <- mean(preds$upper[high_idx] - preds$lower[high_idx])
    low_widths <- mean(preds$upper[low_idx] - preds$lower[low_idx])
    expect_gt(high_widths, low_widths)
  }
})

test_that("predict.predictset_reg Mondrian errors without groups_new", {
  data <- make_regression_data(200, 3)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(20 * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian(data$x, data$y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  x_new2 <- matrix(rnorm(5 * 3), ncol = 3)
  expect_error(predict(result, newdata = x_new2), "groups_new")
})

test_that("predict.predictset_class works for Mondrian with group quantiles", {
  data <- make_classification_data(400, 4, n_classes = 2)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(50 * 4), ncol = 4)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian_class(data$x, data$y,
                                      model = test_class_model_binary,
                                      x_new = x_new, groups = groups,
                                      groups_new = groups_new, seed = 42)

  # Predict on new data with groups
  x_new2 <- matrix(rnorm(20 * 4), ncol = 4)
  groups_new2 <- factor(ifelse(x_new2[, 1] > 0, "high", "low"))
  preds <- predict(result, newdata = x_new2, groups_new = groups_new2)

  expect_s3_class(preds, "predictset_class")
  expect_length(preds$sets, 20)
  sizes <- vapply(preds$sets, length, integer(1))
  expect_true(all(sizes >= 1))
})

test_that("predict.predictset_class Mondrian errors without groups_new", {
  data <- make_classification_data(300, 4, n_classes = 2)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(30 * 4), ncol = 4)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian_class(data$x, data$y,
                                      model = test_class_model_binary,
                                      x_new = x_new, groups = groups,
                                      groups_new = groups_new, seed = 42)

  x_new2 <- matrix(rnorm(5 * 4), ncol = 4)
  expect_error(predict(result, newdata = x_new2), "groups_new")
})

test_that("predict.predictset_reg works for weighted conformal", {
  data <- make_regression_data(400, 3)
  x_new <- matrix(rnorm(30 * 3), ncol = 3)
  weights <- rep(1, nrow(data$x))

  result <- conformal_weighted(data$x, data$y, model = test_reg_model,
                                x_new = x_new, weights = weights, seed = 42)

  x_new2 <- matrix(rnorm(10 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 10)
  expect_true(all(preds$lower <= preds$upper))
})

test_that("predict.predictset_reg works for Jackknife+", {
  data <- make_regression_data(50, 3)
  x_new <- matrix(rnorm(10 * 3), ncol = 3)

  result <- conformal_jackknife(data$x, data$y, model = test_reg_model,
                                 x_new = x_new, seed = 42)

  x_new2 <- matrix(rnorm(5 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 5)
  expect_true(all(preds$lower <= preds$upper))
})

test_that("predict.predictset_reg works for CV+", {
  data <- make_regression_data(100, 3)
  x_new <- matrix(rnorm(10 * 3), ncol = 3)

  result <- conformal_cv(data$x, data$y, model = test_reg_model,
                          x_new = x_new, n_folds = 5, seed = 42)

  x_new2 <- matrix(rnorm(5 * 3), ncol = 3)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 5)
  expect_true(all(preds$lower <= preds$upper))
})

test_that("predict works with data.frame inputs", {
  data <- make_regression_data(200, 3)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)
  colnames(x_new) <- paste0("X", 1:3)

  result <- conformal_split(data$x, data$y, model = test_reg_model,
                             x_new = x_new, seed = 42)

  x_new2 <- as.data.frame(matrix(rnorm(5 * 3), ncol = 3))
  names(x_new2) <- paste0("X", 1:3)
  preds <- predict(result, newdata = x_new2)

  expect_s3_class(preds, "data.frame")
  expect_equal(nrow(preds), 5)
})

test_that("predict() can be called on its own output", {
  d <- class_data(400)
  new <- class_data(300, seed = 2)
  fits <- list(
    lac = conformal_lac(d$x, d$y, softmax_model, new$x, seed = 1),
    aps = conformal_aps(d$x, d$y, softmax_model, new$x, seed = 1,
                        alpha = 0.3, randomize = FALSE),
    raps = conformal_raps(d$x, d$y, softmax_model, new$x, k_reg = 2,
                          lambda = 0.2, seed = 1, alpha = 0.3,
                          randomize = FALSE, allow_empty = TRUE),
    mondrian = conformal_mondrian_class(d$x, d$y, softmax_model, new$x,
                                        groups = d$g, groups_new = new$g,
                                        seed = 1)
  )
  for (fit in fits) {
    expect_gt(length(unique(set_size(fit))), 1)
    again <- function(object, rows) {
      if (fit$method == "mondrian") {
        predict(object, new$x[rows, ], groups_new = new$g[rows])
      } else {
        predict(object, new$x[rows, ])
      }
    }
    expect_no_warning({
      first <- again(fit, 1:300)
      second <- again(first, 1:300)
      third <- again(second, 1:7)
    })
    expect_equal(first$sets, fit$sets)
    expect_equal(second$sets, fit$sets)
    expect_equal(third$sets, fit$sets[1:7])
    expect_equal(setdiff(names(fit), names(third)), character(0))
  }
  expect_equal(as.character(third$groups_new), new$g[1:7])
})

test_that("predicting twice keeps the randomised RAPS coverage", {
  d <- class_data(600)
  new <- class_data(2000, seed = 2)
  r <- conformal_raps(d$x, d$y, softmax_model, new$x, seed = 1)
  set.seed(3)
  twice <- predict(predict(r, new$x), new$x)
  # The second call used to cover 0.57
  expect_gt(coverage(twice, new$y), 0.87)
})

test_that("predict() keeps its column names for one-column matrix predictions", {
  d <- named_data(60)
  m <- make_model(
    function(x, y) qr.solve(x, y),
    function(o, x) matrix(x %*% o, ncol = 1, dimnames = list(NULL, "s0")),
    "regression"
  )
  for (f in list(conformal_split, conformal_jackknife, conformal_cv)) {
    r <- f(d$x, d$y, m, d$x[1:3, ])
    p <- predict(r, d$x[1:3, ])
    expect_named(p, c("pred", "lower", "upper"))
    expect_null(dim(r$pred))
  }
})

test_that("predict() on APS and RAPS takes a seed", {
  d <- class_data(400)
  new <- class_data(300, seed = 2)
  for (method in list(conformal_aps, conformal_raps)) {
    fit <- method(d$x, d$y, softmax_model, new$x, seed = 1)
    one <- predict(fit, new$x, seed = 5)
    set.seed(9)
    before <- .Random.seed
    expect_identical(predict(fit, new$x, seed = 5)$sets, one$sets)
    expect_identical(.Random.seed, before)
    expect_false(identical(predict(fit, new$x)$sets, predict(fit, new$x)$sets))
  }
  lac <- conformal_lac(d$x, d$y, softmax_model, new$x, seed = 1)
  expect_error(predict(lac, new$x, seed = 5), "does not use")
})
