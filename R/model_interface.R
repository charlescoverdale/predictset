#' Create a Model Specification for Conformal Prediction
#'
#' Defines how to train a model and generate predictions, allowing any model
#' to be used with conformal prediction methods.
#'
#' @param train_fun A function with signature `function(x, y)` that takes a
#'   numeric matrix `x` and response `y` (numeric for regression, factor for
#'   classification) and returns a fitted model object.
#' @param predict_fun A function with signature `function(object, x_new)` that
#'   takes a fitted model object and a numeric matrix `x_new` and returns
#'   predictions. For regression, must return a numeric vector. For
#'   classification, must return a probability matrix with columns named by
#'   class labels.
#' @param type Character string, either `"regression"` or `"classification"`.
#'
#' @return A `predictset_model` object (a list with components `train_fun`,
#'   `predict_fun`, and `type`).
#'
#' @examples
#' reg_model <- make_model(
#'   train_fun = function(x, y) lm(y ~ ., data = data.frame(y = y, x)),
#'   predict_fun = function(object, x_new) {
#'     predict(object, newdata = as.data.frame(x_new))
#'   },
#'   type = "regression"
#' )
#'
#' @export
make_model <- function(train_fun, predict_fun,
                       type = c("regression", "classification")) {
  type <- match.arg(type)

  if (!is.function(train_fun)) {
    cli_abort("{.arg train_fun} must be a function.")
  }
  if (!is.function(predict_fun)) {
    cli_abort("{.arg predict_fun} must be a function.")
  }

  structure(
    list(
      train_fun = train_fun,
      predict_fun = predict_fun,
      type = type
    ),
    class = "predictset_model"
  )
}

# The response is supplied separately from x, so it needs a name of its own in
# the modelling data: `y`, or `y.1` and so on when x has a column called `y`.
response_name <- function(x) {
  make.unique(c(colnames(x), "y"))[ncol(x) + 1L]
}

# Build the modelling data frame handed to base R model functions. Column names
# are kept as they are, because prediction gets them unchanged too.
model_frame <- function(x, y) {
  out <- data.frame(y, as.data.frame(x), check.names = FALSE)
  names(out)[1] <- response_name(x)
  out
}

# Rewrite a user formula so the response is the one in model_frame(x, y),
# preserving the right-hand side. `resp ~ a + log(b)` becomes `y ~ a + log(b)`.
normalise_formula <- function(f, x) {
  rhs <- f[[length(f)]]
  stats::as.formula(call("~", as.name(response_name(x)), rhs),
                    env = environment(f))
}

# The response is taken from the y argument, so a transformation written on the
# left-hand side would be dropped. Extracting a column, d$y, is not one.
# Classification is exempt: y already holds the classes, however they were made.
check_response <- function(f, type) {
  if (length(f) < 3L || type == "classification") {
    return(invisible(NULL))
  }
  lhs <- f[[2]]
  while (is.call(lhs) && as.character(lhs[[1]])[1] %in% c("(", "I")) {
    lhs <- lhs[[2]]
  }
  if (is.call(lhs) && !as.character(lhs[[1]])[1] %in% c("$", "[[", "[", "@")) {
    cli_abort(c(
      "The model's response is transformed: {.code {deparse1(f[[2]])}}.",
      "x" = "Intervals are built for {.arg y} as supplied, so the transformation would be ignored.",
      "i" = "For intervals on the transformed scale, transform {.arg y} first and use a plain response in the formula.",
      "i" = "For intervals on the original scale, use {.fn make_model}: transform in {.arg train_fun} and back-transform in {.arg predict_fun}."
    ))
  }
  invisible(NULL)
}

# Check that every variable the formula needs is available in x.
check_formula_vars <- function(f, x, what = "formula") {
  vars <- all.vars(f[[length(f)]])
  repeated <- unique(colnames(x)[duplicated(colnames(x))])
  if (length(repeated) > 0 && any(c(".", repeated) %in% vars)) {
    cli_abort("{.arg x} has more than one column called {.val {repeated}}, so the {what} cannot tell them apart.")
  }
  vars <- setdiff(vars, ".")
  missing <- setdiff(vars, colnames(x))
  if (length(missing) > 0) {
    cli_abort(c(
      "The {what} refers to variable{?s} not present in {.arg x}: {.val {missing}}.",
      "i" = "Available column{?s}: {.val {colnames(x)}}."
    ))
  }
  invisible(NULL)
}

# Probability matrix from a binomial glm, with class-label column names and the
# usual convention that the second factor level is the modelled ("success")
# class. The levels are recorded on the fitted object at training time rather
# than recovered from it, so the columns are always labelled correctly.
glm_binomial_probs <- function(object, x_new) {
  classes <- attr(object, "predictset_classes")
  p <- stats::predict(object, newdata = as.data.frame(x_new), type = "response")
  probs <- cbind(1 - as.numeric(p), as.numeric(p))
  colnames(probs) <- classes
  probs
}

# predict() for these classes returns the link scale unless asked for the
# response. "glm" covers gam, bam, glm.nb and glmrob as well.
LINK_SCALE_CLASSES <- c("glm", "merMod", "glmmTMB", "speedglm", "glmnet",
                        "cv.glmnet")

# Any other class is asked: if the first choice for `type` in its predict() method is
# "link", that is what it returns by default. This covers glmmPQL, gbm and earth.
predicts_link <- function(object) {
  if (inherits(object, LINK_SCALE_CLASSES)) return(TRUE)
  for (cl in class(object)) {
    method <- utils::getS3method("predict", cl, optional = TRUE)
    if (is.null(method)) next
    choices <- tryCatch(eval(formals(method)$type, environment(method)), error = function(e) NULL)
    return(is.character(choices) && length(choices) > 0L && choices[[1L]] == "link")
  }
  FALSE
}

predict_response <- function(object, x_new) {
  newdata <- as.data.frame(x_new)
  as.numeric(if (predicts_link(object)) {
    stats::predict(object, newdata = newdata, type = "response")
  } else {
    stats::predict(object, newdata = newdata)
  })
}

tag_classes <- function(fit, y) {
  attr(fit, "predictset_classes") <- levels(y)
  fit
}

formula_model <- function(f, type, classes = NULL) {
  check_response(f, type)

  if (type == "classification") {
    make_model(
      train_fun = function(x, y) {
        check_formula_vars(f, x)
        if (nlevels(y) != 2) {
          cli_abort(c(
            "A formula can only be used for two-class classification, but {.arg y} has {nlevels(y)} levels.",
            "i" = "Supply a multiclass model with {.fn make_model}."
          ))
        }
        tag_classes(stats::glm(normalise_formula(f, x), data = model_frame(x, y),
                               family = "binomial"), y)
      },
      predict_fun = function(object, x_new) {
        glm_binomial_probs(object, x_new)
      },
      type = "classification"
    )
  } else {
    make_model(
      train_fun = function(x, y) {
        check_formula_vars(f, x)
        stats::lm(normalise_formula(f, x), data = model_frame(x, y))
      },
      predict_fun = predict_response,
      type = "regression"
    )
  }
}

# Settings that model objects keep under the same name as the argument that set
# them. A refit uses the kept value, whatever has happened to the variable the
# value came from.
KEPT_SETTINGS <- c("num.trees", "mtry", "min.node.size", "max.depth",
                   "splitrule", "replace", "tau", "control", "family", "ntree",
                   "decay")

# Arguments that do not define the model, that the refit supplies itself, or
# that stop it when they are not columns of the data, being the wrong length.
NOT_SETTINGS <- c("formula", "model", "fixed", "data", "seed", "num.threads",
                  "verbose", "trace", "importance", "na.action",
                  "write.forest", "weights", "case.weights", "offset")

# The refit evaluates the model's call again, when a variable in it may have
# changed since the model was fitted: fits made in a loop would all be refitted
# with the last value. Put the values kept on the object into the call, and say
# which variables have to be read again.
pin_settings <- function(cl, model, env) {
  args <- setdiff(names(cl), c("", NOT_SETTINGS))
  variable <- vapply(args, function(a) {
    used <- all.vars(cl[[a]])
    # `subset = age > 30`: a name that is no variable is a column of the data
    if (a == "subset") used <- used[vapply(used, exists, NA, envir = env)]
    any(vapply(used, can_change, logical(1), env = env))
  }, logical(1))
  unknown <- character()
  for (a in args[variable]) {
    kept <- if (!isS4(model)) {
      if (a %in% KEPT_SETTINGS) model[[a]] else model[["control"]][[a]]
    }
    if (is.null(kept)) {
      unknown <- c(unknown, paste0(a, " = ", deparse1(cl[[a]])))
    } else {
      cl[[a]] <- kept
    }
  }
  if (length(unknown) > 0) {
    cli_warn(c(
      "The refit reads {.code {unknown}} from the model's call again.",
      "i" = "If that variable has changed since the model was fitted, the refit is a different model. Write the value in the call, or use {.fn make_model}."
    ))
  }
  cl
}

# Not a function or a constant that a package supplies, such as `binomial`
can_change <- function(name, env) {
  if (name %in% c("T", "F", "pi", "letters", "LETTERS")) {
    return(FALSE)
  }
  value <- get0(name, envir = env)
  !(is.function(value) &&
      (is.primitive(value) || isNamespace(environment(value))))
}

# `subset = educ > 12` and `weights = w` can be worked out for other rows when `educ`
# and `w` are columns of the data. `subset = 1:20`, `d$educ > 12` or a vector made
# beforehand goes with the rows that the model was first fitted to, and would be paired
# with unrelated ones in a training split. The two are told apart by trying them on no
# rows and on one row: what comes from the columns is no longer than that.
check_row_arguments <- function(cl, f, x, y) {
  frame <- model_frame(x, y)
  for (a in intersect(names(cl), c("subset", "weights", "case.weights", "offset"))) {
    for (rows in 0:1) {
      value <- try(suppressWarnings(
        eval(cl[[a]], frame[seq_len(rows), , drop = FALSE], refit_env(f))
      ), silent = TRUE)
      # nlme's weights are objects that describe a variance, not one number a row
      if (is.atomic(value) && !is.object(value) && length(value) > rows) {
        cli_abort(c(
          "The model was fitted with {.code {a} = {deparse1(cl[[a]])}}, which goes with the rows of the original data.",
          "i" = "The model is refitted on other rows.",
          "i" = if (a == "subset") {
            "Write a rule on columns of {.arg x}, such as {.code age > 40} and not {.code d$age > 40}. Or leave {.arg subset} out, and give only the rows you want in {.arg x} and {.arg y}."
          } else {
            "Make it a column of {.arg x} and give the name of the column, such as {.code w} and not {.code d$w}. Or wrap the model with {.fn make_model}."
          }
        ))
      }
    }
  }
  invisible(NULL)
}

# Evaluate the pinned call on new data. The data go in by name, so that printing
# the refitted model does not print every row.
refit_call <- function(cl, f, x, y) {
  env <- new.env(parent = refit_env(f))
  env$training_data <- model_frame(x, y)
  cl[[formula_argument(cl)]] <- normalise_formula(f, x)
  cl$data <- quote(training_data)
  eval(cl, envir = env)
}

# Refit a user-supplied fitted model on new training data, preserving the
# original formula and every argument of the original call. Anything the
# refit cannot reproduce would silently change the model, so it errors instead.
refit_model <- function(model, type) {
  if (inherits(model, "ranger")) {
    return(refit_ranger(model, type))
  }

  # VGAM's response-scale method is S4, out of reach of stats::predict()
  if (inherits(model, "vlm")) {
    cli_abort(c(
      "Cannot get response-scale predictions from a fitted {.cls {class(model)[1]}} object.",
      "i" = "Wrap the model with {.fn make_model}, using {.code VGAM::predict(object, newdata, type = \"response\")} in {.arg predict_fun}."
    ))
  }

  f <- stats::formula(model)
  check_response(f, type)
  is_classification <- type == "classification"

  if (is_classification &&
      !(inherits(model, "glm") && identical(model$family$family, "binomial"))) {
    cli_abort(c(
      "Cannot derive class probabilities from a fitted {.cls {class(model)[1]}} object.",
      "i" = "Classification needs a model that returns a probability matrix.
             Use a binomial {.fn glm}, a {.pkg ranger} model fitted with
             {.code probability = TRUE}, or wrap yours with {.fn make_model}."
    ))
  }

  cl <- stats::getCall(model)
  if (is.null(cl)) {
    cli_abort(c(
      "The {.cls {class(model)[1]}} object does not keep the call that made it, so it cannot be refitted.",
      "i" = "Wrap the model with {.fn make_model}."
    ))
  }
  cl <- pin_settings(cl, model, refit_env(f))

  make_model(
    train_fun = function(x, y) {
      check_formula_vars(f, x, what = "fitted model")
      check_row_arguments(cl, f, x, y)
      refit <- try(refit_call(cl, f, x, y), silent = TRUE)
      if (inherits(refit, "try-error")) {
        cli_abort(c(
          "Could not refit the supplied {.cls {class(model)[1]}} model on the conformal training split.",
          "x" = conditionMessage(attr(refit, "condition")),
          "i" = "Wrap the model with {.fn make_model} instead."
        ))
      }
      if (is_classification) refit <- tag_classes(refit, y)
      refit
    },
    predict_fun = if (is_classification) {
      function(object, x_new) glm_binomial_probs(object, x_new)
    } else {
      predict_response
    },
    type = type
  )
}

# The formula is usually `formula`, or first. nlme calls it `model` or `fixed`.
formula_argument <- function(cl) {
  named <- intersect(c("formula", "model", "fixed"), names(cl))
  if (length(named) > 0) named[1] else 2L
}

# Where the model was fitted, as far as its formula knows
refit_env <- function(f) {
  env <- environment(f)
  if (is.null(env)) globalenv() else env
}

# ranger keeps its call too, and its predictions need unpacking.
refit_ranger <- function(model, type) {
  cl <- model$call
  f <- stats::formula(model)
  check_response(f, type)

  if (type == "classification" && !isTRUE(model$treetype == "Probability estimation")) {
    cli_abort(c(
      "Classification requires a {.pkg ranger} model fitted with {.code probability = TRUE}.",
      "i" = "Refit as {.code ranger(y ~ ., data = ..., probability = TRUE)}."
    ))
  }

  cl <- pin_settings(cl, model, refit_env(f))
  cl[[1]] <- quote(ranger::ranger)

  make_model(
    train_fun = function(x, y) {
      if (!requireNamespace("ranger", quietly = TRUE)) {
        cli_abort("Package {.pkg ranger} is required.")
      }
      check_formula_vars(f, x, what = "fitted model")
      check_row_arguments(cl, f, x, y)
      refit_call(cl, f, x, y)
    },
    predict_fun = function(object, x_new) {
      stats::predict(object, data = as.data.frame(x_new))$predictions
    },
    type = type
  )
}

# Resolve a model argument into a predictset_model object.
# Handles: predictset_model, formula, and fitted objects that can be refitted.
resolve_model <- function(model, type = "regression") {
  if (inherits(model, "predictset_model")) {
    if (!identical(model$type, type)) {
      cli_abort(c(
        "{.arg model} was created with {.code type = \"{model$type}\"} but a {type} method was called.",
        "i" = "Rebuild it with {.code make_model(..., type = \"{type}\")}."
      ))
    }
    return(model)
  }

  if (inherits(model, "formula")) {
    return(formula_model(model, type))
  }

  # stats::formula() reads call$formula, which is only there when the user named
  # the argument: ranger(y ~ ., data = d) leaves it unnamed.
  if (inherits(model, "ranger")) {
    if (!requireNamespace("ranger", quietly = TRUE)) {
      cli_abort("Package {.pkg ranger} is required.")
    }
    model$call <- match.call(ranger::ranger, model$call)
  }

  # Any fitted object carrying a formula and an update()-able call can be
  # refitted on each conformal training split.
  if (is.object(model) && !is.data.frame(model)) {
    f <- try(stats::formula(model), silent = TRUE)
    if (!inherits(f, "try-error") && inherits(f, "formula")) {
      return(refit_model(model, type))
    }
  }

  cli_abort(c(
    "Cannot derive a training function from an object of class {.cls {class(model)[1]}}.",
    "i" = "Conformal prediction refits the model on each split, so it needs a
           training function as well as a prediction function.",
    "i" = "Wrap it with {.fn make_model}."
  ))
}
