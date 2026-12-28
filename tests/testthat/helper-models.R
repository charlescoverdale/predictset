# Shared test fixtures

make_regression_data <- function(n = 500, p = 5, seed = 123) {
  set.seed(seed)
  x <- matrix(rnorm(n * p), ncol = p)
  colnames(x) <- paste0("X", seq_len(p))
  y <- x[, 1] * 2 + x[, 2] + rnorm(n, sd = 0.5)
  list(x = x, y = y)
}

make_classification_data <- function(n = 500, p = 5, n_classes = 3, seed = 123) {
  set.seed(seed)
  x <- matrix(rnorm(n * p), ncol = p)
  colnames(x) <- paste0("X", seq_len(p))
  probs <- exp(x[, seq_len(min(p, n_classes))])
  probs <- probs / rowSums(probs)
  classes <- LETTERS[seq_len(n_classes)]
  y <- factor(
    apply(probs, 1, function(p) sample(classes, 1, prob = p)),
    levels = classes
  )
  list(x = x, y = y)
}

test_reg_model <- make_model(
  train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
  predict_fun = function(object, x_new) {
    as.numeric(predict(object, newdata = as.data.frame(x_new)))
  },
  type = "regression"
)

test_class_model_binary <- make_model(
  train_fun = function(x, y) {
    glm(y ~ ., data = data.frame(y = y, x), family = "binomial")
  },
  predict_fun = function(object, x_new) {
    p <- predict(object, newdata = as.data.frame(x_new), type = "response")
    cbind(A = 1 - p, B = p)
  },
  type = "classification"
)

make_multiclass_model <- function() {
  make_model(
    train_fun = function(x, y) {
      # Simple multinomial via separate binomials (for testing only)
      classes <- levels(y)
      models <- list()
      for (cls in classes) {
        y_bin <- as.integer(y == cls)
        models[[cls]] <- glm(y_bin ~ ., data = data.frame(y_bin = y_bin, x),
                             family = "binomial")
      }
      list(models = models, classes = classes)
    },
    predict_fun = function(object, x_new) {
      df <- as.data.frame(x_new)
      probs <- sapply(object$models, function(mod) {
        predict(mod, newdata = df, type = "response")
      })
      # Normalize rows to sum to 1
      probs <- probs / rowSums(probs)
      colnames(probs) <- object$classes
      probs
    },
    type = "classification"
  )
}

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
