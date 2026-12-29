test_that("validate_x rejects NA matrix", {
  x <- matrix(c(1, NA, 3, 4), ncol = 2)
  expect_error(
    predictset:::validate_x(x),
    "must not contain NA"
  )
})

test_that("validate_x rejects NaN matrix", {
  x <- matrix(c(1, NaN, 3, 4), ncol = 2)
  expect_error(
    predictset:::validate_x(x),
    "must not contain"
  )
})

test_that("validate_x rejects Inf matrix", {
  x <- matrix(c(1, Inf, 3, 4), ncol = 2)
  expect_error(
    predictset:::validate_x(x),
    "must not contain NaN or Inf"
  )
})

test_that("validate_y_reg rejects NA", {
  expect_error(
    predictset:::validate_y_reg(c(1, NA, 3)),
    "must not contain NA"
  )
})

test_that("validate_y_reg rejects NaN", {
  expect_error(
    predictset:::validate_y_reg(c(1, NaN, 3)),
    "must not contain"
  )
})

test_that("validate_y_reg rejects Inf", {
  expect_error(
    predictset:::validate_y_reg(c(1, Inf, 3)),
    "must not contain NaN or Inf"
  )
})

test_that("validate_y_class rejects NA factor", {
  expect_error(
    predictset:::validate_y_class(factor(c("A", NA, "B"))),
    "must not contain NA"
  )
})

test_that("validate_y_reg warns on constant y", {
  expect_warning(
    predictset:::validate_y_reg(rep(5, 10)),
    "only one unique value"
  )
})

test_that("constant y produces valid output structure", {
  x <- matrix(rnorm(60), ncol = 3)
  y <- rep(5, 20)
  x_new <- matrix(rnorm(15), ncol = 3)

  expect_warning(
    result <- conformal_split(x, y, model = test_reg_model,
                               x_new = x_new, seed = 42),
    "only one unique value"
  )
  expect_s3_class(result, "predictset_reg")
  expect_length(result$pred, 5)
})

test_that("validate_x_new catches column mismatch", {
  x <- matrix(rnorm(30), ncol = 3)
  x_new <- matrix(rnorm(10), ncol = 2)

  expect_error(
    predictset:::validate_x_new(predictset:::x_columns(x), x_new),
    "must have 3 column"
  )
})

test_that("validate_probs catches missing levels", {
  probs <- matrix(c(0.5, 0.5, 0.3, 0.7), ncol = 2)
  colnames(probs) <- c("A", "B")
  y <- factor(c("A", "C"), levels = c("A", "B", "C"))

  expect_error(
    predictset:::validate_probs(probs, levels(y)),
    "missing columns"
  )
})

test_that("validate_probs catches single column", {
  probs <- matrix(c(0.5, 0.3), ncol = 1)
  colnames(probs) <- "A"
  y <- factor("A")

  expect_error(
    predictset:::validate_probs(probs, levels(y)),
    "at least 2 columns"
  )
})

test_that("lac_scores errors on unseen class labels", {
  probs <- matrix(c(0.5, 0.5, 0.5, 0.5), ncol = 2)
  colnames(probs) <- c("A", "B")
  y <- factor(c("A", "C"), levels = c("A", "B", "C"))

  expect_error(
    predictset:::lac_scores(probs, y),
    "not found in probability matrix"
  )
})

test_that("aps_scores handles unseen class by assigning worst score", {
  probs <- matrix(c(0.7, 0.3, 0.4, 0.6), ncol = 2, byrow = TRUE)
  colnames(probs) <- c("A", "B")
  # "C" is not in the probability matrix
  y <- factor(c("A", "C"), levels = c("A", "B", "C"))

  scores <- predictset:::aps_scores(probs, y)
  expect_equal(scores[2], 1.0)
})

test_that("raps_scores handles unseen class by assigning worst score", {
  probs <- matrix(c(0.7, 0.3, 0.4, 0.6), ncol = 2, byrow = TRUE)
  colnames(probs) <- c("A", "B")
  y <- factor(c("A", "C"), levels = c("A", "B", "C"))

  scores <- predictset:::raps_scores(probs, y, k_reg = 1, lambda = 0.1)
  expect_gt(scores[2], 1.0)
})

test_that("column dimension check works end-to-end", {
  data <- make_regression_data(100, 3)
  x_new <- matrix(rnorm(20), ncol = 2)

  expect_error(
    conformal_split(data$x, data$y, model = test_reg_model,
                     x_new = x_new, seed = 42),
    "must have 3 column"
  )
})

test_that("negative scale model triggers warning", {
  x <- matrix(rnorm(200 * 3), ncol = 3)
  y <- x[, 1] * 2 + rnorm(200)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)

  neg_scale <- make_model(
    train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
    predict_fun = function(object, x_new) {
      rep(-1, nrow(x_new))
    },
    type = "regression"
  )

  expect_warning(
    conformal_split(x, y, model = test_reg_model, x_new = x_new,
                     score_type = "normalized", scale_model = neg_scale,
                     seed = 42),
    "negative prediction"
  )
})

test_that("x_new is matched to x by name when both have names", {
  d <- named_data(400)
  new <- named_data(500, seed = 2)
  swapped <- new$x[, c("c", "b", "a")]
  r <- conformal_split(d$x, d$y, matrix_model, new$x, seed = 1)
  s <- conformal_split(d$x, d$y, matrix_model, swapped, seed = 1)
  expect_equal(s$pred, r$pred)
  expect_equal(predict(r, swapped)$lower, r$lower)

  small <- 1:40
  for (f in list(conformal_cv, conformal_jackknife, conformal_weighted)) {
    set.seed(5)
    a <- f(d$x[small, ], d$y[small], matrix_model, new$x[1:5, ], seed = 1)
    b <- f(d$x[small, ], d$y[small], matrix_model, swapped[1:5, ], seed = 1)
    expect_equal(a$upper, b$upper)
    expect_equal(predict(a, swapped[1:5, ])$upper, a$upper)
  }
  cd <- class_data(200)
  expect_equal(
    conformal_lac(cd$x, cd$y, softmax_model, cd$x[1:20, 2:1], seed = 1)$sets,
    conformal_lac(cd$x, cd$y, softmax_model, cd$x[1:20, ], seed = 1)$sets
  )

  extra <- cbind(new$x, d = 1)
  renamed <- new$x
  colnames(renamed)[3] <- "z"
  expect_error(conformal_split(d$x, d$y, matrix_model, extra), "Not in .*\"d\"")
  expect_error(conformal_split(d$x, d$y, matrix_model, renamed), "Missing: \"c\"")
  expect_error(predict(r, new$x[, 1:2]), "Missing: \"c\"")
  expect_error(predict(r, unname(new$x[, 1:2])), "must have 3 columns")
})

test_that("columns are used by position when either side has no names", {
  d <- named_data(200)
  x_new <- named_data(5, seed = 2)$x
  r <- conformal_split(d$x, d$y, y ~ ., x_new, seed = 1)
  expect_equal(conformal_split(d$x, d$y, y ~ ., unname(x_new), seed = 1)$pred, r$pred)
  expect_equal(conformal_split(unname(d$x), d$y, y ~ ., x_new, seed = 1)$pred, r$pred)
  expect_equal(predict(r, unname(x_new))$pred, r$pred)
})

test_that("an unused factor level is not a class", {
  d <- iris[iris$Species != "setosa", ]
  x <- as.matrix(d[, 1:2])
  dropped <- droplevels(d$Species)
  fit <- glm(Species ~ ., data = d[, c(1, 2, 5)], family = binomial)
  for (m in list(y ~ ., fit)) {
    r <- conformal_lac(x, d$Species, m, x[1:20, ], seed = 1)
    expect_equal(r$sets, conformal_lac(x, dropped, m, x[1:20, ], seed = 1)$sets)
    expect_equal(r$classes, c("versicolor", "virginica"))
  }
})

test_that("missing model predictions are an error", {
  set.seed(3)
  x <- data.frame(a = rnorm(100))
  y <- x$a + rnorm(100)
  fit <- loess(y ~ a, data.frame(y = y, x))
  expect_error(conformal_split(x, y, fit, data.frame(a = 0), seed = 1),
               "no prediction for 2 of 50")
  gap <- make_model(function(x, y) lm(y ~ a, data.frame(y = y, x)),
                    function(o, x) ifelse(x[, 1] > 5, NA, x[, 1]), "regression")
  r <- conformal_split(x, y, gap, data.frame(a = 0), seed = 1)
  expect_error(predict(r, data.frame(a = c(0, 9))), "no prediction for 1 of 2")
  scalar <- make_model(function(x, y) mean(y), function(o, x) o, "regression")
  expect_error(conformal_split(x, y, scalar, x), "1 prediction for 50 rows")
})

test_that("missing and negative settings are refused clearly", {
  d <- named_data(50)
  cd <- class_data(50)
  expect_error(conformal_split(d$x, d$y, y ~ ., d$x, alpha = NA_real_), "between 0 and 1")
  expect_error(conformal_split(d$x, d$y, y ~ ., d$x, cal_fraction = NA_real_), "between 0 and 1")
  expect_error(conformal_aci(d$y, d$y, gamma = NA_real_), "positive number")
  expect_error(conformal_raps(cd$x, cd$y, softmax_model, cd$x, lambda = -1), "zero or more")
})

test_that("new data with no rows say so", {
  d <- data.frame(a = rnorm(50), b = rnorm(50))
  expect_error(conformal_split(d, d$a, y ~ ., d[0, ]), "at least one row")
  expect_error(conformal_split(as.matrix(d), d$a, y ~ ., as.matrix(d)[0, ]),
               "at least one row")
})
