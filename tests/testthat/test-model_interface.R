test_that("make_model creates predictset_model object", {
  mod <- make_model(
    train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
    predict_fun = function(object, x_new) predict(object, newdata = as.data.frame(x_new)),
    type = "regression"
  )
  expect_s3_class(mod, "predictset_model")
  expect_equal(mod$type, "regression")
  expect_true(is.function(mod$train_fun))
  expect_true(is.function(mod$predict_fun))
})

test_that("make_model validates inputs", {
  expect_error(make_model("not_fun", identity, "regression"))
  expect_error(make_model(identity, "not_fun", "regression"))
  expect_error(make_model(identity, identity, "invalid"))
})

test_that("resolve_model handles formula", {
  mod <- resolve_model(y ~ ., type = "regression")
  expect_s3_class(mod, "predictset_model")
  expect_equal(mod$type, "regression")
})

test_that("resolve_model handles fitted lm", {
  data <- make_regression_data(50, 3)
  fit <- lm(y ~ ., data = data.frame(y = data$y, data$x))
  mod <- resolve_model(fit, type = "regression")
  expect_s3_class(mod, "predictset_model")
})

test_that("resolve_model passes through predictset_model", {
  mod <- test_reg_model
  result <- resolve_model(mod)
  expect_identical(result, mod)
})

test_that("print.predictset_model works", {
  mod <- test_reg_model
  expect_no_error(capture.output(print(mod), type = "message"))
  expect_invisible(print(mod))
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

test_that("a model of an unknown class is predicted on the scale of the response", {
  # Like glmmPQL, gbm and earth: predict() returns logs unless asked for the response
  registerS3method("predict", "logs_by_default", function(object, newdata, type = c("link", "response"), ...) {
    type <- match.arg(type)
    stats::predict(object$glm, newdata, type = type)
  }, envir = asNamespace("stats"))
  registerS3method("predict", "response_by_default", function(object, newdata, type = c("response", "link"), ...) {
    stats::predict(object$glm, newdata, type = match.arg(type))
  }, envir = asNamespace("stats"))
  set.seed(1)
  d <- data.frame(a = rnorm(200))
  d$y <- rpois(200, exp(3 + 0.4 * d$a))
  fit <- stats::glm(y ~ a, "poisson", d)
  wanted <- unname(stats::fitted(fit))
  for (class in c("logs_by_default", "response_by_default")) {
    expect_equal(predict_response(structure(list(glm = fit), class = class), d["a"]), wanted)
  }
})
