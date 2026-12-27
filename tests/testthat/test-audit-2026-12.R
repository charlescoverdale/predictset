# Each test pins a fault found in the December 2026 audit.

# Probabilities that take two values, as a small tree or a vote share gives.
two_value_prob <- function(x) ifelse(x[, 1] == 1, 0.3, 0.9)
two_value_model <- make_model(
  function(x, y) NULL,
  function(o, x) cbind(A = two_value_prob(x), B = 1 - two_value_prob(x)),
  "classification"
)
two_value_data <- function(n) {
  x <- cbind(g = sample(1:2, n, TRUE))
  list(x = x, y = ifelse(runif(n) < two_value_prob(x), "A", "B"))
}

named_data <- function(n, seed = 1) {
  set.seed(seed)
  x <- matrix(rnorm(3 * n), ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  list(x = x, y = 3 * x[, 1] - x[, 2] + rnorm(n))
}

# Uses columns by position, as glmnet and xgboost do.
matrix_model <- make_model(
  function(x, y) qr.solve(cbind(1, x), y),
  function(o, x) as.numeric(cbind(1, x) %*% o),
  "regression"
)

class_data <- function(n, seed = 1) {
  set.seed(seed)
  x <- matrix(rnorm(2 * n), ncol = 2, dimnames = list(NULL, c("a", "b")))
  p <- exp(cbind(x, 0))
  p <- p / rowSums(p)
  y <- factor(apply(p, 1, function(q) sample(c("u", "v", "w"), 1, prob = q)))
  list(x = x, y = y, g = ifelse(x[, 2] > 0, "hi", "lo"))
}
softmax_model <- make_model(
  function(x, y) NULL,
  function(o, x) {
    p <- exp(cbind(u = x[, 1], v = x[, 2], w = 0))
    p / rowSums(p)
  },
  "classification"
)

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

test_that("models with a link function are predicted on the response scale", {
  set.seed(1)
  x <- cbind(a = runif(400, 0, 3))
  mu <- exp(1 + 0.8 * x[, 1])
  counts <- rpois(400, mu)
  x_new <- cbind(a = c(0.3, 1.25, 2.25))
  fit <- glm(y ~ a, data = data.frame(y = counts, x), family = poisson)
  r <- conformal_split(x, counts, fit, x_new, seed = 1)
  b <- coef(r$fitted_model)
  expect_equal(r$pred, as.numeric(exp(b[1] + b[2] * x_new[, 1])))
  expect_equal(predict(r, x_new)$pred, r$pred)

  waits <- rgamma(400, shape = 5, rate = 5 / mu)
  fit <- glm(y ~ a, data = data.frame(y = waits, x), family = Gamma("inverse"))
  r <- conformal_split(x, waits, fit, x_new, seed = 1)
  b <- coef(r$fitted_model)
  expect_equal(r$pred, as.numeric(1 / (b[1] + b[2] * x_new[, 1])))

  # An identity link is unchanged
  fit <- glm(y ~ a, data = data.frame(y = waits, x))
  expect_equal(conformal_split(x, waits, fit, x_new, seed = 1)$pred,
               conformal_split(x, waits, y ~ a, x_new, seed = 1)$pred)
})

test_that("gam and glm.nb are predicted on the response scale", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("MASS")
  set.seed(1)
  d <- data.frame(a = runif(400, 0, 3))
  d$y <- rnbinom(400, mu = exp(1 + 0.8 * d$a), size = 10)
  x_new <- cbind(a = c(0.3, 1.25, 2.25))
  # Parsed from text because neither package is a declared dependency
  fits <- c("mgcv::gam(y ~ s(a), data = d, family = poisson)",
            "MASS::glm.nb(y ~ a, data = d)")
  for (code in fits) {
    r <- conformal_split(d["a"], d$y, eval(str2lang(code)), x_new, seed = 1)
    expect_equal(r$pred, exp(1 + 0.8 * x_new[, 1]), tolerance = 0.15)
  }
})

test_that("a transformed response is an error, with a route that works", {
  set.seed(2)
  x <- cbind(a = runif(300, 0, 3))
  y <- exp(1 + 0.8 * x[, 1] + rnorm(300, sd = 0.2))
  x_new <- cbind(a = c(0.25, 1.25, 2.25))
  d <- data.frame(y = y, x)
  expect_error(conformal_split(x, y, log(y) ~ a, x_new), "transformed")
  expect_error(conformal_split(x, y, lm(log(y) ~ a, data = d), x_new), "make_model")
  expect_error(conformal_cv(x, y, I(y / 2) ~ a, x_new), "transformed")

  # Naming the response another way is not a transformation
  plain <- conformal_split(x, y, y ~ a, x_new, seed = 1)
  for (f in list(d$y ~ a, d[["y"]] ~ a, (y) ~ a, ~ a)) {
    expect_equal(conformal_split(x, y, f, x_new, seed = 1)$pred, plain$pred)
  }

  # The route in the help page: exp() of a line fitted to log(y)
  log_model <- make_model(
    function(x, y) lm(log(y) ~ ., data = data.frame(y = y, x)),
    function(o, x_new) exp(predict(o, newdata = as.data.frame(x_new))),
    "regression"
  )
  r <- conformal_split(x, y, log_model, x_new, seed = 1)
  expect_equal(r$pred, exp(1 + 0.8 * x_new[, 1]), tolerance = 0.1)
})

test_that("classification still accepts a response written as a call", {
  d <- class_data(200)
  y <- factor(ifelse(d$y == "u", "u", "other"))
  fit <- glm(factor(y) ~ a, data = data.frame(y = y, d$x), family = binomial)
  r <- conformal_lac(d$x, y, fit, d$x[1:20, ], seed = 1)
  s <- conformal_lac(d$x, y, y ~ a, d$x[1:20, ], seed = 1)
  expect_equal(r$sets, s$sets)
})

test_that("predict() can be called on its own output", {
  d <- class_data(400)
  new <- class_data(300, seed = 2)
  fits <- list(
    lac = conformal_lac(d$x, d$y, softmax_model, new$x, seed = 1),
    aps = conformal_aps(d$x, d$y, softmax_model, new$x, seed = 1,
                        randomize = FALSE),
    raps = conformal_raps(d$x, d$y, softmax_model, new$x, k_reg = 2,
                          lambda = 0.2, seed = 1, randomize = FALSE,
                          allow_empty = TRUE),
    mondrian = conformal_mondrian_class(d$x, d$y, softmax_model, new$x,
                                        groups = d$g, groups_new = new$g,
                                        seed = 1)
  )
  for (fit in fits) {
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

test_that("column names that are not plain R names work", {
  set.seed(1)
  d <- data.frame(region = factor(rep(c("North East", "South"), 100)),
                  size = rnorm(200))
  y <- d$size + (d$region == "South") + rnorm(200)
  x <- model.matrix(~ . - 1, data = d)
  plain <- x
  colnames(plain) <- c("p1", "p2", "p3")
  # Column p1 + p2 is the intercept, so lm() drops one of them and says so
  bent <- suppressWarnings(conformal_split(x, y, y ~ ., x[1:5, ], seed = 1))
  ref <- suppressWarnings(conformal_split(plain, y, y ~ ., plain[1:5, ], seed = 1))
  expect_equal(bent$pred, ref$pred)
  expect_equal(suppressWarnings(predict(bent, x[1:5, ]))$pred, ref$pred)

  one <- conformal_split(x, y, y ~ `regionNorth East`, x[1:5, ], seed = 1)
  expect_equal(names(coef(one$fitted_model))[2], "`regionNorth East`")

  m <- make_model(function(x, y) qr.solve(x, y),
                  function(o, x) as.numeric(x %*% o), "regression")
  norm <- function(x) {
    suppressWarnings(conformal_split(x, y, m, x[1:5, ], seed = 1,
                                     score_type = "normalized"))$upper
  }
  expect_equal(norm(x), norm(plain))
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

test_that("coverage() is NA, not a miss, where labels are missing", {
  d <- class_data(300)
  new <- class_data(400, seed = 2)
  r <- conformal_lac(d$x, d$y, softmax_model, new$x, seed = 1)
  y <- new$y
  y[1:200] <- NA
  expect_warning(cov <- coverage(r, y), "200 missing")
  expect_true(is.na(cov))

  g <- rep(c("one", "two"), each = 200)
  expect_warning(by <- coverage_by_group(r, y, g), "200 missing")
  known <- mapply(`%in%`, as.character(new$y[201:400]), r$sets[201:400])
  expect_equal(by$coverage, c(NA, mean(known)))

  s <- conformal_split(d$x, d$x[, 1], y ~ ., new$x, seed = 1)
  expect_warning(cov <- coverage(s, c(NA, new$x[-1, 1])), "1 missing")
  expect_true(is.na(cov))
})

test_that("coverage_by_group() says when it leaves rows out", {
  d <- class_data(300)
  r <- conformal_lac(d$x, d$y, softmax_model, d$x, seed = 1)
  expect_warning(by <- coverage_by_group(r, d$y, ifelse(1:300 <= 100, NA, "g")),
                 "100 rows with no group")
  expect_equal(by$n, 200)
})

test_that("plot() draws a bar for empty sets", {
  sets <- structure(
    list(sets = c(rep(list(character(0)), 7), rep(list("A"), 3)),
         classes = c("A", "B"), method = "lac", alpha = 0.1),
    class = "predictset_class"
  )
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  drawn <- NULL
  testthat::local_mocked_bindings(
    barplot = function(height, ...) drawn <<- height, .package = "graphics"
  )
  plot(sets)
  expect_equal(as.vector(drawn), c(7, 3, 0))
  expect_equal(names(drawn), c("0", "1", "2"))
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

test_that("a predictor can be called y", {
  set.seed(1)
  x <- cbind(x = runif(200), y = runif(200))
  z <- x[, 1] + 2 * x[, 2] + rnorm(200, sd = 0.1)
  other <- x
  colnames(other) <- c("u", "v")
  ref <- conformal_split(other, z, z ~ u + v, other[1:5, ], seed = 1)
  for (f in list(z ~ x + y, y ~ ., lm(z ~ x + y, data.frame(z = z, x)))) {
    r <- conformal_split(x, z, f, x[1:5, ], seed = 1)
    expect_equal(r$pred, ref$pred)
    expect_equal(r$quantile, ref$quantile)
  }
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

# Rank ceiling((n + 1)(1 - alpha)) for alpha = a / 1000, in whole numbers only
exact_rank <- function(n, a) ((n + 1L) * (1000L - a) + 999L) %/% 1000L

test_that("the quantile rank is exact for every n from 1 to 200", {
  for (a in c(1L, 10L, 25L, 50L, 70L, 100L, 180L, 200L, 250L, 290L, 300L, 333L,
              410L, 500L, 700L, 900L, 990L)) {
    n <- 1:200
    k <- exact_rank(n, a)
    want <- ifelse(k > n, Inf, k)
    got <- vapply(n, function(m) conformal_quantile(seq_len(m), a / 1000), 0)
    expect_equal(got, want, info = paste("alpha", a / 1000))
    # Equal weights of any size are split conformal: never one rank lower
    for (w in c(1 / 3, 0.1, 0.7, 1e-6, 12345.6)) {
      got <- vapply(n, function(m) {
        weighted_conformal_quantile(seq_len(m), rep(w, m), a / 1000, w)
      }, 0)
      expect_equal(got, want, info = paste("alpha", a / 1000, "weight", w))
    }
    # The smallest n with a finite quantile
    expect_equal(min_cal_size(a / 1000), 1000 %/% a - (1000 %% a == 0),
                 info = paste("alpha", a / 1000))
  }
  # 150 * 0.82 is 123, not the 124 that floating point used to give
  expect_equal(conformal_quantile(1:149, 0.18), 123)
})

test_that("jackknife+ bounds use the exact ranks", {
  # alpha (n + 1) = 0.29 * 100 = 29 exactly, but 28.999... in floating point
  mod <- make_model(function(x, y) 0, function(o, x) numeric(nrow(x)), "regression")
  out <- jackknife_plus_intervals(matrix(0, 1, 1), mod, as.list(1:99), 1:99, 0.29, 99)
  expect_equal(out$upper, 71)
  expect_equal(out$lower, -71)
  out <- cv_plus_intervals(matrix(0, 1, 1), mod, as.list(1:3), rep(1:3, 33), 1:99, 0.29, 99)
  expect_equal(unlist(out), c(lower = -71, upper = 71))
  out <- cv_plus_intervals_train(numeric(99), rep(1:3, 33), 1:99, 0.29, 99)
  expect_equal(c(out$lower[1], out$upper[1]), c(-71, 71))
})

test_that("conformal_weighted() with equal weights is split conformal", {
  set.seed(4)
  x <- cbind(a = rnorm(18))
  y <- x[, 1] + rnorm(18)
  s <- conformal_split(x, y, y ~ a, x, seed = 1)
  w <- conformal_weighted(x, y, y ~ a, x, weights = rep(1 / 3, 18),
                          weights_new = rep(1 / 3, 18), seed = 1)
  expect_equal(w$quantile, s$quantile)
})

test_that("without weights_new the mean calibration weight is used", {
  d <- named_data(100)
  w <- exp(2 * d$x[, 1])
  for (seed in 1:20) {
    r <- suppressWarnings(conformal_weighted(d$x, d$y, y ~ ., d$x[1:2, ],
                                             weights = w, seed = seed))
    ord <- order(r$scores)
    share <- cumsum(r$cal_weights[ord]) /
      (sum(r$cal_weights) + mean(r$cal_weights))
    want <- if (any(share >= 0.9)) sort(r$scores)[which(share >= 0.9)[1]] else Inf
    expect_equal(r$quantile, want)
  }
})

test_that("a single test point can have weight zero", {
  d <- named_data(400)
  w <- exp(d$x[, 1])
  x_new <- d$x[1:2, ]
  both <- conformal_weighted(d$x, d$y, y ~ ., x_new, w, c(0, 1), seed = 1)
  one <- conformal_weighted(d$x, d$y, y ~ ., x_new[1, , drop = FALSE], w, 0, seed = 1)
  expect_equal(one$quantile, both$quantile_by_point[1])
  expect_equal(predict(one, x_new[1, , drop = FALSE], weights_new = 0)$upper, one$upper)
  expect_error(conformal_weighted(d$x, d$y, y ~ ., x_new, w * 0, c(0, 1)), "all zero")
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

test_that("conformal_aci() names the missing steps", {
  expect_error(conformal_aci(c(1, 2, 3), c(1, NA, 3)), "Missing at: 2")
  expect_error(conformal_aci(c(1, 2, NA), c(1, 2, 3)), "Missing at: 3")
})

test_that("plot() works on an ACI series with no finite interval yet", {
  set.seed(1)
  a <- conformal_aci(rnorm(8), rnorm(8))
  expect_false(any(is.finite(a$lower)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_message(plot(a), "finite bounds")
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

test_that("missing and negative settings are refused clearly", {
  d <- named_data(50)
  cd <- class_data(50)
  expect_error(conformal_split(d$x, d$y, y ~ ., d$x, alpha = NA_real_), "between 0 and 1")
  expect_error(conformal_split(d$x, d$y, y ~ ., d$x, cal_fraction = NA_real_), "between 0 and 1")
  expect_error(conformal_aci(d$y, d$y, gamma = NA_real_), "positive number")
  expect_error(conformal_raps(cd$x, cd$y, softmax_model, cd$x, lambda = -1), "zero or more")
})
