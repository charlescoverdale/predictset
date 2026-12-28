test_that("conformal_lac returns correct structure", {
  data <- make_classification_data(200, 4, n_classes = 2)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)

  result <- conformal_lac(data$x, data$y,
                           model = test_class_model_binary,
                           x_new = x_new, seed = 42)

  expect_s3_class(result, "predictset_class")
  expect_equal(result$method, "lac")
  expect_length(result$sets, 30)
})

test_that("conformal_lac achieves approximate coverage", {
  data <- make_classification_data(500, 4, n_classes = 2)
  n_test <- 200
  test_data <- make_classification_data(n_test, 4, n_classes = 2, seed = 999)

  result <- conformal_lac(data$x, data$y,
                           model = test_class_model_binary,
                           x_new = test_data$x, alpha = 0.10, seed = 42)

  cov <- coverage(result, test_data$y)
  expect_gt(cov, 0.75)
})

test_that("conformal_lac validates inputs", {
  data <- make_classification_data(200, 4, n_classes = 2)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)

  expect_error(conformal_lac("bad", data$y, test_class_model_binary, x_new))
  expect_error(conformal_lac(data$x, data$y, test_class_model_binary, x_new,
                              alpha = 0))
})

test_that("classes exactly on the threshold are in the set", {
  set.seed(1)
  cov <- replicate(60, {
    cal <- two_value_data(400)
    new <- two_value_data(400)
    ones <- rep("g", 400)
    lac <- conformal_lac(cal$x, cal$y, two_value_model, new$x)
    mon <- conformal_mondrian_class(cal$x, cal$y, two_value_model, new$x,
                                    groups = ones, groups_new = ones)
    # The definition: class k is in the set when its score 1 - p_k is <= q
    p <- cbind(A = two_value_prob(new$x), B = 1 - two_value_prob(new$x))
    by_hand <- lapply(1:400, function(i) names(which(1 - p[i, ] <= lac$quantile)))
    stopifnot(identical(lapply(lac$sets, sort), by_hand))
    again <- predict(mon, new$x, groups_new = ones)
    c(coverage(lac, new$y), coverage(mon, new$y), coverage(again, new$y))
  })
  # The faulty sets covered 0.80
  expect_true(all(rowMeans(cov) >= 0.90))
})

test_that("smooth models give the sets the old rule gave", {
  d <- class_data(400)
  new <- class_data(200, seed = 2)
  r <- conformal_lac(d$x, d$y, softmax_model, new$x, seed = 1,
                     allow_empty = TRUE)
  p <- softmax_model$predict_fun(NULL, new$x)
  expect_equal(r$sets, lapply(1:200, function(i) {
    colnames(p)[p[i, ] >= 1 - r$quantile]
  }))
})
