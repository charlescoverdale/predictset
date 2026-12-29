# Predict Method for Classification Conformal Objects

Generate prediction sets for new data using a fitted conformal
prediction object.

## Usage

``` r
# S3 method for class 'predictset_class'
predict(object, newdata, ...)
```

## Arguments

- object:

  A `predictset_class` object.

- newdata:

  A numeric matrix or data frame of new predictor variables. Columns are
  matched to the training data by name when both have column names, and
  by position otherwise.

- ...:

  Additional arguments. For Mondrian objects, pass `groups_new` (a
  factor or character vector of group labels for each observation in
  `newdata`). For
  [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md)
  and
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  objects, pass `seed` to get the same sets each time.

## Value

A `predictset_class` object with updated sets and probabilities, and
everything else as in `object`, so it can be passed to
[`predict()`](https://rdrr.io/r/stats/predict.html) again.

## Details

APS and RAPS draw a random number for each new case, as published. So
[`predict()`](https://rdrr.io/r/stats/predict.html) gives slightly
different sets each time, and not those that came with `object`, even
for the same cases. With `seed`, two calls to
[`predict()`](https://rdrr.io/r/stats/predict.html) agree. The seed is
set for the duration of the call only.

## Examples

``` r
set.seed(42)
n <- 300
x <- matrix(rnorm(n * 4), ncol = 4)
y <- factor(ifelse(x[,1] > 0, "A", "B"))
x_new <- matrix(rnorm(50 * 4), ncol = 4)

clf <- make_model(
  train_fun = function(x, y) glm(y ~ ., data = data.frame(y = y, x),
                                  family = "binomial"),
  predict_fun = function(object, x_new) {
    df <- as.data.frame(x_new)
    names(df) <- paste0("X", seq_len(ncol(x_new)))
    p <- predict(object, newdata = df, type = "response")
    cbind(A = 1 - p, B = p)
  },
  type = "classification"
)

result <- conformal_lac(x, y, model = clf, x_new = x_new)
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
preds <- predict(result, newdata = matrix(rnorm(5 * 4), ncol = 4))
```
