# Every method against a second version written here from its paper, using none
# of the package's own helpers.

half_split <- function(n, seed) {
  set.seed(seed)
  i <- sample.int(n)
  list(train = i[seq_len(n - floor(n / 2))], cal = i[-seq_len(n - floor(n / 2))])
}

# Smallest score with at least 1 - alpha of the mass at or below it, when the
# scores share the mass equally with one more point at infinity
q_by_mass <- function(s, alpha, w = rep(1, length(s)), w_new = 1) {
  o <- order(s)
  mass <- cumsum(c(w[o], w_new)) / (sum(w) + w_new)
  c(s[o], Inf)[which(mass >= 1 - alpha - 1e-12)[1]]
}

ols <- function(x, y) {
  b <- qr.coef(qr(cbind(1, x)), y)
  function(z) drop(cbind(1, z) %*% b)
}

noisy_data <- function(n, seed) {
  set.seed(seed)
  x <- matrix(rnorm(n * 3), ncol = 3)
  list(x = x, y = 2 * x[, 1] + (0.5 + abs(x[, 2])) * rnorm(n),
       g = ifelse(x[, 3] > 0.3, "north", "south"))
}

test_that("CQR bounds match Romano et al. (2019)", {
  lower <- make_model(function(x, y) lm(y ~ ., data.frame(y = y, x)),
                      function(o, z) predict(o, as.data.frame(z)) - 1 - abs(z[, 1]), "regression")
  upper <- make_model(function(x, y) lm(y ~ ., data.frame(y = y, x)),
                      function(o, z) predict(o, as.data.frame(z)) + 1, "regression")
  for (n in c(30, 61, 200)) for (alpha in c(0.05, 0.1, 0.25)) {
    d <- noisy_data(n, n)
    z <- noisy_data(15, 99)$x
    fit <- conformal_cqr(d$x, d$y, lower, upper, z, alpha = alpha, seed = 4)
    s <- half_split(n, 4)
    f <- ols(d$x[s$train, ], d$y[s$train])
    lo <- function(v) f(v) - 1 - abs(v[, 1])
    hi <- function(v) f(v) + 1
    xc <- d$x[s$cal, , drop = FALSE]
    q <- q_by_mass(pmax(lo(xc) - d$y[s$cal], d$y[s$cal] - hi(xc)), alpha)
    expect_equal(fit$quantile, q)
    expect_equal(fit$lower, lo(z) - q, ignore_attr = TRUE)
    expect_equal(fit$upper, hi(z) + q, ignore_attr = TRUE)
  }
})

test_that("normalised split bounds match Lei et al. (2018)", {
  d <- noisy_data(200, 7)
  z <- noisy_data(15, 98)$x
  scale <- make_model(function(x, y) mean(y),
                      function(o, z) o * (1 + abs(z[, 2])), "regression")
  fit <- conformal_split(d$x, d$y, y ~ ., z, alpha = 0.1, score_type = "normalized",
                         scale_model = scale, seed = 4)
  s <- half_split(200, 4)
  f <- ols(d$x[s$train, ], d$y[s$train])
  m <- mean(abs(d$y[s$train] - f(d$x[s$train, ])))
  sigma <- function(v) m * (1 + abs(v[, 2]))
  q <- q_by_mass(abs(d$y[s$cal] - f(d$x[s$cal, ])) / sigma(d$x[s$cal, ]), 0.1)
  expect_equal(fit$quantile, q)
  expect_equal(fit$upper - fit$lower, 2 * q * sigma(z), ignore_attr = TRUE)
})

test_that("CV+ and Jackknife+ bounds match Barber et al. (2021)", {
  d <- noisy_data(60, 21)
  z <- noisy_data(25, 22)
  # Each training point gives two numbers for a new case: the prediction of the
  # model that did not see the point, less and plus the point's own error. The
  # bounds are order statistics of the two lists.
  by_hand <- function(fold, alpha) {
    n <- length(d$y)
    low <- high <- matrix(NA_real_, nrow(z$x), n)
    for (i in seq_len(n)) {
      out <- fold == fold[i]
      model <- ols(d$x[!out, ], d$y[!out])
      error <- abs(d$y[i] - model(d$x[i, , drop = FALSE]))
      low[, i] <- model(z$x) - error
      high[, i] <- model(z$x) + error
    }
    list(lower = apply(low, 1, function(v) sort(v)[floor(alpha * (n + 1))]),
         upper = apply(high, 1, function(v) sort(v)[ceiling((1 - alpha) * (n + 1))]))
  }
  cv <- conformal_cv(d$x, d$y, y ~ ., z$x, alpha = 0.15, n_folds = 6, seed = 5)
  expect_equal(as.vector(table(cv$fold_ids)), rep(10, 6))
  expect_equal(cv[c("lower", "upper")], by_hand(cv$fold_ids, 0.15), ignore_attr = TRUE)
  jack <- conformal_jackknife(d$x, d$y, y ~ ., z$x, alpha = 0.15)
  expect_equal(jack[c("lower", "upper")], by_hand(1:60, 0.15), ignore_attr = TRUE)
})

test_that("Mondrian quantiles are split conformal within each group", {
  d <- noisy_data(300, 8)
  z <- noisy_data(20, 97)
  fit <- conformal_mondrian(d$x, d$y, y ~ ., z$x, d$g, z$g, alpha = 0.1, seed = 4)
  s <- half_split(300, 4)
  f <- ols(d$x[s$train, ], d$y[s$train])
  score <- abs(d$y[s$cal] - f(d$x[s$cal, ]))
  g <- d$g[s$cal]
  q <- c(north = q_by_mass(score[g == "north"], 0.1),
         south = q_by_mass(score[g == "south"], 0.1))
  expect_equal(fit$group_quantiles, q)
  expect_equal(fit$upper, f(z$x) + unname(q[z$g]), ignore_attr = TRUE)
  shown <- paste(cli::cli_fmt(print(fit)), collapse = "\n")
  expect_match(shown, paste("north", signif(q[["north"]], 4)), fixed = TRUE)
  expect_match(shown, paste("south", signif(q[["south"]], 4)), fixed = TRUE)
})

test_that("Mondrian sets are LAC sets within each group", {
  set.seed(5)
  x <- matrix(rnorm(800), ncol = 2)
  p <- plogis(1.5 * x[, 1])
  y <- factor(ifelse(runif(400) < p, "yes", "no"))
  g <- ifelse(x[, 2] > 0, "a", "b")
  model <- make_model(function(x, y) NULL, function(o, z) {
    p <- plogis(1.5 * z[, 1])
    cbind(no = 1 - p, yes = p)
  }, "classification")
  z <- matrix(rnorm(60), ncol = 2)
  gz <- ifelse(z[, 2] > 0, "a", "b")
  fit <- conformal_mondrian_class(x, y, model, z, g, gz, alpha = 0.2, seed = 4,
                                  allow_empty = TRUE)
  s <- half_split(400, 4)
  score <- 1 - ifelse(y == "yes", p, 1 - p)[s$cal]
  for (k in c("a", "b")) {
    q <- q_by_mass(score[g[s$cal] == k], 0.2)
    expect_equal(fit$group_quantiles[[k]], q)
    pz <- plogis(1.5 * z[gz == k, 1])
    expected <- lapply(pz, function(v) c("no", "yes")[c(v, 1 - v) <= q])
    expect_equal(lapply(fit$sets[gz == k], as.character), expected)
  }
})

test_that("weighted quantiles match Tibshirani et al. (2019), Corollary 1", {
  for (alpha in c(0.05, 0.1, 0.3)) {
    d <- noisy_data(120, 9)
    z <- noisy_data(25, 96)$x
    w <- exp(d$x[, 1])
    wz <- exp(z[, 1])
    fit <- conformal_weighted(d$x, d$y, y ~ ., z, weights = w, weights_new = wz,
                              alpha = alpha, seed = 4)
    s <- half_split(120, 4)
    f <- ols(d$x[s$train, ], d$y[s$train])
    score <- abs(d$y[s$cal] - f(d$x[s$cal, ]))
    q <- vapply(wz, function(v) q_by_mass(score, alpha, w[s$cal], v), numeric(1))
    expect_equal(fit$quantile_by_point, q)
    expect_equal(fit$upper, f(z) + q, ignore_attr = TRUE)
  }
})

test_that("APS scores and sets match Romano, Sesia and Candes (2020)", {
  set.seed(16)
  raw <- matrix(rexp(300 * 4), ncol = 4)
  probs <- raw / rowSums(raw)
  colnames(probs) <- letters[1:4]
  y <- factor(sample(letters[1:4], 300, replace = TRUE))
  model <- make_model(function(x, y) NULL, function(o, z) z, "classification")
  fit <- conformal_aps(probs[1:200, ], y[1:200], model, probs[201:300, ],
                       alpha = 0.2, allow_empty = TRUE, seed = 7)
  # Probability of every more likely class, plus a random share of the class's own
  score <- function(p, k, u) sum(p[p > p[k]]) + (1 - u) * p[[k]]
  s <- half_split(200, 7)
  u <- runif(200)  # the next random numbers: 100 to calibrate, 100 for new cases
  by_hand <- vapply(1:100, function(j) {
    score(probs[s$cal[j], ], as.character(y[s$cal[j]]), u[j])
  }, numeric(1))
  expect_equal(fit$scores, by_hand)
  q <- q_by_mass(by_hand, 0.2)
  expect_equal(fit$quantile, q)
  for (i in 1:100) {
    p <- probs[200 + i, ]
    inside <- names(p)[vapply(names(p), function(k) score(p, k, u[100 + i]), numeric(1)) <= q]
    expect_setequal(fit$sets[[i]], inside)
  }
})

test_that("RAPS scores and sets match Angelopoulos et al. (2021)", {
  set.seed(6)
  raw <- matrix(rexp(300 * 5), ncol = 5)
  probs <- raw / rowSums(raw)
  colnames(probs) <- letters[1:5]
  y <- factor(sample(letters[1:5], 300, replace = TRUE))
  model <- make_model(function(x, y) NULL, function(o, z) z, "classification")
  fit <- conformal_raps(probs[1:200, ], y[1:200], model, probs[201:300, ],
                        alpha = 0.2, k_reg = 2, lambda = 0.1, randomize = FALSE,
                        allow_empty = TRUE, seed = 4)
  # Probability of every class at least as likely, plus lambda for each place
  # below k_reg
  score <- function(p, k) sum(p[p >= p[k]]) + 0.1 * max(0, sum(p >= p[k]) - 2)
  s <- half_split(200, 4)
  by_hand <- vapply(s$cal, function(i) score(probs[i, ], as.character(y[i])), numeric(1))
  expect_equal(fit$scores, by_hand)
  q <- q_by_mass(by_hand, 0.2)
  expect_equal(fit$quantile, q)
  for (i in 1:100) {
    p <- probs[200 + i, ]
    inside <- names(p)[vapply(names(p), function(k) score(p, k), numeric(1)) <= q]
    expect_setequal(fit$sets[[i]], inside)
  }
})

test_that("coverage diagnostics count what they say", {
  fit <- structure(list(pred = 1:6, lower = (1:6) - 1, upper = (1:6) + 1, alpha = 0.1,
                        method = "split"), class = "predictset_reg")
  y <- c(1, 4, 3, 5, 9, 7)  # in, out, in, in on the edge, out, in on the edge
  expect_equal(coverage(fit, y), 4 / 6)
  by_group <- coverage_by_group(fit, y, c("a", "a", "a", "b", "b", "b"))
  expect_equal(by_group$coverage, c(2 / 3, 2 / 3))
  expect_equal(by_group$n, c(3, 3))
  by_bin <- coverage_by_bin(fit, y, bins = 3)
  expect_equal(by_bin$coverage, c(0.5, 1, 0.5))
  expect_equal(by_bin$mean_width, c(2, 2, 2))
})

test_that("conformal_compare() reports each method's own coverage and width", {
  d <- noisy_data(150, 10)
  z <- noisy_data(80, 95)
  both <- conformal_compare(d$x, d$y, y ~ ., z$x, z$y, methods = c("split", "cv"), seed = 3)
  split <- conformal_split(d$x, d$y, y ~ ., z$x, seed = 3)
  cv <- conformal_cv(d$x, d$y, y ~ ., z$x, seed = 3)
  inside <- function(f) mean(z$y >= f$lower & z$y <= f$upper)
  expect_equal(both$coverage, c(inside(split), inside(cv)))
  expect_equal(both$mean_width, c(mean(split$upper - split$lower), mean(cv$upper - cv$lower)))
})
