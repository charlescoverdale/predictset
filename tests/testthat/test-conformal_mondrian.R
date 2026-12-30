test_that("conformal_mondrian returns correct structure", {
  data <- make_regression_data(400, 3)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(50 * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian(data$x, data$y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  expect_s3_class(result, "predictset_reg")
  expect_equal(result$method, "mondrian")
  expect_length(result$pred, 50)
  expect_true(all(result$lower <= result$upper))
  expect_true(all(c("high", "low") %in% names(result$group_quantiles)))
})

test_that("conformal_mondrian per-group quantiles differ", {
  set.seed(42)
  n <- 600
  x <- matrix(rnorm(n * 3), ncol = 3)
  groups <- factor(ifelse(x[, 1] > 0, "high", "low"))
  # High group has much more noise
  y <- x[, 1] * 2 + ifelse(groups == "high", 3, 0.3) * rnorm(n)
  x_new <- matrix(rnorm(100 * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian(x, y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  # High-noise group should have larger quantile
  expect_gt(result$group_quantiles["high"], result$group_quantiles["low"])
})

test_that("conformal_mondrian falls back for unseen group", {
  data <- make_regression_data(200, 3)
  groups <- factor(rep("A", nrow(data$x)))
  x_new <- matrix(rnorm(10 * 3), ncol = 3)
  groups_new <- factor(rep("C", 10))

  suppressWarnings(
    result <- conformal_mondrian(data$x, data$y, model = test_reg_model,
                                  x_new = x_new, groups = groups,
                                  groups_new = groups_new, seed = 42)
  )
  expect_s3_class(result, "predictset_reg")
})

test_that("conformal_mondrian gives an unbounded interval for a group too small to calibrate", {
  set.seed(42)
  n <- 50
  x <- matrix(rnorm(n * 3), ncol = 3)
  y <- rnorm(n)
  # Group "A" has far fewer than the ceiling(1/alpha) - 1 = 9 calibration
  # points needed for a finite quantile at alpha = 0.10.
  groups <- factor(c("A", rep("B", n - 1)))
  x_new <- matrix(rnorm(5 * 3), ncol = 3)
  groups_new <- factor(rep("A", 5))

  expect_warning(
    result <- conformal_mondrian(x, y, model = test_reg_model,
                                  x_new = x_new, groups = groups,
                                  groups_new = groups_new, seed = 42),
    "fewer than the 9 needed"
  )
  expect_s3_class(result, "predictset_reg")
  # Borrowing the pooled quantile here would void the group-conditional
  # guarantee for group A, so the interval must be unbounded instead.
  expect_true(is.infinite(result$group_quantiles[["A"]]))
  expect_true(all(is.infinite(result$upper)))
  expect_true(is.finite(result$group_quantiles[["B"]]))
})

test_that("conformal_mondrian_class returns correct structure", {
  data <- make_classification_data(400, 4, n_classes = 2)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(50 * 4), ncol = 4)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian_class(data$x, data$y,
                                      model = test_class_model_binary,
                                      x_new = x_new, groups = groups,
                                      groups_new = groups_new, seed = 42)

  expect_s3_class(result, "predictset_class")
  expect_equal(result$method, "mondrian")
  expect_length(result$sets, 50)
  sizes <- vapply(result$sets, length, integer(1))
  expect_true(all(sizes >= 1))
})

test_that("conformal_mondrian_class has per-group quantiles", {
  data <- make_classification_data(300, 4, n_classes = 2)
  groups <- factor(ifelse(data$x[, 1] > 0, "high", "low"))
  x_new <- matrix(rnorm(30 * 4), ncol = 4)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))

  result <- conformal_mondrian_class(data$x, data$y,
                                      model = test_class_model_binary,
                                      x_new = x_new, groups = groups,
                                      groups_new = groups_new, seed = 42)

  expect_true(all(c("high", "low") %in% names(result$group_quantiles)))
})

test_that("conformal_mondrian validates groups length", {
  data <- make_regression_data(100, 3)
  groups <- factor(rep("A", 50))  # wrong length
  x_new <- matrix(rnorm(10 * 3), ncol = 3)
  groups_new <- factor(rep("A", 10))

  expect_error(
    conformal_mondrian(data$x, data$y, model = test_reg_model,
                        x_new = x_new, groups = groups,
                        groups_new = groups_new),
    "groups"
  )
})

test_that("conformal_mondrian validates groups_new length", {
  data <- make_regression_data(100, 3)
  groups <- factor(rep("A", 100))
  x_new <- matrix(rnorm(10 * 3), ncol = 3)
  groups_new <- factor(rep("A", 5))  # wrong length

  expect_error(
    conformal_mondrian(data$x, data$y, model = test_reg_model,
                        x_new = x_new, groups = groups,
                        groups_new = groups_new),
    "groups_new"
  )
})

test_that("conformal_mondrian works with 3+ groups", {
  set.seed(42)
  n <- 600
  x <- matrix(rnorm(n * 3), ncol = 3)
  groups <- factor(ifelse(x[, 1] > 0.5, "high",
                   ifelse(x[, 1] < -0.5, "low", "mid")))
  y <- x[, 1] * 2 + ifelse(groups == "high", 3, ifelse(groups == "mid", 1, 0.3)) * rnorm(n)
  x_new <- matrix(rnorm(90 * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0.5, "high",
                       ifelse(x_new[, 1] < -0.5, "low", "mid")))

  result <- conformal_mondrian(x, y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  expect_s3_class(result, "predictset_reg")
  expect_true(all(c("high", "low", "mid") %in% names(result$group_quantiles)))
  expect_length(result$pred, 90)
})

test_that("conformal_mondrian handles imbalanced groups", {
  set.seed(42)
  n <- 400
  x <- matrix(rnorm(n * 3), ncol = 3)
  # 90/10 split
  groups <- factor(c(rep("majority", 360), rep("minority", 40)))
  y <- x[, 1] * 2 + rnorm(n)
  x_new <- matrix(rnorm(20 * 3), ncol = 3)
  groups_new <- factor(c(rep("majority", 10), rep("minority", 10)))

  result <- conformal_mondrian(x, y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, seed = 42)

  expect_s3_class(result, "predictset_reg")
  expect_true(all(result$lower <= result$upper))
})

test_that("conformal_mondrian achieves group-specific coverage", {
  set.seed(42)
  n <- 800
  x <- matrix(rnorm(n * 3), ncol = 3)
  groups <- factor(ifelse(x[, 1] > 0, "high", "low"))
  # Different noise levels per group
  y <- x[, 1] * 2 + ifelse(groups == "high", 3, 0.5) * rnorm(n)

  n_test <- 400
  x_new <- matrix(rnorm(n_test * 3), ncol = 3)
  groups_new <- factor(ifelse(x_new[, 1] > 0, "high", "low"))
  y_new <- x_new[, 1] * 2 + ifelse(groups_new == "high", 3, 0.5) * rnorm(n_test)

  result <- conformal_mondrian(x, y, model = test_reg_model,
                                x_new = x_new, groups = groups,
                                groups_new = groups_new, alpha = 0.10,
                                seed = 42)

  # Check coverage per group
  for (g in c("high", "low")) {
    idx <- which(groups_new == g)
    covered <- y_new[idx] >= result$lower[idx] & y_new[idx] <= result$upper[idx]
    group_cov <- mean(covered)
    expect_gt(group_cov, 0.75,
              label = paste("Group", g, "coverage"))
  }
})

test_that("rows with no group get a warning", {
  d <- class_data(400)
  g <- ifelse(1:400 <= 100, NA, as.character(d$g))
  expect_warning(
    r <- conformal_mondrian(d$x, d$x[, 1], y ~ ., d$x[1:5, ], groups = g,
                            groups_new = d$g[1:5], seed = 1),
    "missing for 100 of 400 rows"
  )
  expect_true(all(is.finite(r$group_quantiles)))
  expect_warning(
    conformal_mondrian_class(d$x, d$y, softmax_model, d$x[1:5, ], groups = g,
                             groups_new = d$g[1:5], seed = 1),
    "missing for 100 of 400 rows"
  )
})

test_that("a group never seen gets no finite interval, like one with too few cases", {
  set.seed(1)
  x <- matrix(rnorm(400), ncol = 2)
  groups <- rep(c("a", "b"), 100)
  x_new <- matrix(rnorm(6), ncol = 2)
  expect_warning(
    r <- conformal_mondrian(x, x[, 1] + rnorm(200), test_reg_model, x_new, groups, c("a", "b", "c"), seed = 1),
    "not seen during calibration"
  )
  expect_equal(is.finite(r$upper), c(TRUE, TRUE, FALSE))
  expect_equal(is.finite(r$lower), c(TRUE, TRUE, FALSE))
  data <- make_classification_data(200, 2, n_classes = 2)
  expect_warning(
    s <- conformal_mondrian_class(data$x, data$y, test_class_model_binary, x_new, groups, c("a", "b", "c"), seed = 1),
    "not seen during calibration"
  )
  expect_length(s$sets[[3]], 2)
})
