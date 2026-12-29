test_that("conformal_aps returns correct structure", {
  data <- make_classification_data(300, 4, n_classes = 3)
  x_new <- matrix(rnorm(50 * 4), ncol = 4)
  clf <- make_multiclass_model()

  result <- conformal_aps(data$x, data$y, model = clf,
                           x_new = x_new, seed = 42)

  expect_s3_class(result, "predictset_class")
  expect_equal(result$method, "aps")
  expect_length(result$sets, 50)
  expect_equal(result$classes, c("A", "B", "C"))
})

test_that("conformal_aps sets are non-empty", {
  data <- make_classification_data(200, 4, n_classes = 3)
  x_new <- matrix(rnorm(30 * 4), ncol = 4)
  clf <- make_multiclass_model()

  result <- conformal_aps(data$x, data$y, model = clf,
                           x_new = x_new, seed = 42)

  sizes <- vapply(result$sets, length, integer(1))
  expect_true(all(sizes >= 1))
})

test_that("conformal_aps achieves approximate coverage", {
  data <- make_classification_data(800, 4, n_classes = 3)
  n_test <- 300
  test_data <- make_classification_data(n_test, 4, n_classes = 3, seed = 999)
  clf <- make_multiclass_model()

  result <- conformal_aps(data$x, data$y, model = clf,
                           x_new = test_data$x, alpha = 0.10, seed = 42)

  cov <- coverage(result, test_data$y)
  expect_gt(cov, 0.75)
})

# A model that returns the probabilities it is given
given_probs <- function(classes) {
  make_model(function(x, y) NULL, function(object, x_new) {
    colnames(x_new) <- classes
    x_new
  }, "classification")
}

test_that("without random numbers, a class ranked last scores 1 in every row", {
  # Labels that have nothing to do with the probabilities: the true class is ranked
  # last more than 10% of the time, so on paper every set holds every class
  set.seed(3)
  for (digits in c(16, 3)) {
    for (k in c(3, 5, 10)) {
      p <- matrix(rexp(1500 * k), ncol = k)
      p <- round(p / rowSums(p), digits)
      y <- factor(sample(LETTERS[1:k], 1500, replace = TRUE))
      alpha <- 0.5 / k
      expect_warning(
        r <- conformal_aps(p[1:1000, ], y[1:1000], given_probs(LETTERS[1:k]),
                           p[1001:1500, ], alpha = alpha, randomize = FALSE, seed = 1),
        "full label set"
      )
      expect_equal(r$quantile, 1)
      expect_true(all(set_size(r) == k))
      expect_warning(
        r <- conformal_raps(p[1:1000, ], y[1:1000], given_probs(LETTERS[1:k]),
                            p[1001:1500, ], alpha = alpha, lambda = 0.05,
                            randomize = FALSE, seed = 1),
        "full label set"
      )
      expect_equal(r$quantile, 1 + 0.05 * (k - 1))
    }
  }
})

test_that("sets do not depend on the order in which probabilities are added", {
  # 0.1 + 0.2 + 0.3 is not 0.3 + 0.2 + 0.1 in floating point, and 0.6 is neither
  p <- matrix(c(0.6, 0.1, 0.3, 0, 0.3, 0.3, 0.2, 0.2), nrow = 2, byrow = TRUE,
              dimnames = list(NULL, letters[1:4]))
  s <- predictset:::build_aps_sets(p, 0.3 + 0.3, randomize = FALSE)$sets
  expect_equal(s, list("a", c("a", "b")))
  p <- p[, 4:1]
  s <- predictset:::build_aps_sets(p, 0.6, randomize = FALSE)$sets
  expect_equal(s, list("a", c("b", "a")))
})
