# Getting started with predictset

## What is conformal prediction?

A model gives a point prediction: one number for regression, one class
for classification. Conformal prediction puts a range around it. For a
target coverage of 90%, it gives:

- **prediction intervals** (regression) that contain the true value at
  least 90% of the time;
- **prediction sets** (classification) that contain the true class at
  least 90% of the time.

“Of the time” means averaged over calibration samples and new cases. Any
one sample can come out a little below. The guarantee holds in finite
samples and for any distribution. The main requirement is that
calibration and test data are exchangeable, roughly that they are drawn
from the same distribution. Some methods need a little more, and the
help page of each says what.

## Regression

Split conformal prediction, with a linear model given as a formula:

``` r

library(predictset)

set.seed(42)
n <- 500
x <- matrix(rnorm(n * 5), ncol = 5)
y <- x[, 1] * 2 + x[, 2] + rnorm(n)
x_new <- matrix(rnorm(200 * 5), ncol = 5)
y_new <- x_new[, 1] * 2 + x_new[, 2] + rnorm(200)

result <- conformal_split(x, y, model = y ~ ., x_new = x_new, alpha = 0.10)
result
#> 
#> ── Conformal Prediction Intervals (Split Conformal) ────────────────────────────
#> • Coverage target: 90%
#> • Training: 250 | Calibration: 250 | Predictions: 200
#> • Conformal quantile: 1.8466
#> • Median interval width: 3.6933
```

`alpha = 0.10` asks for 90% coverage. The bounds are in `result$lower`
and `result$upper`, and
[`predict()`](https://rdrr.io/r/stats/predict.html) gives them for more
data later.

## Three ways to give a model

**A formula** fits [`lm()`](https://rdrr.io/r/stats/lm.html), as above.

**A fitted model** that keeps its formula and call, such as `lm`, `glm`
or `ranger`. It is refitted on the training half of the data and
predicted on the scale of the response:

``` r

fit <- lm(y ~ X1 + X2, data = data.frame(y = y, x))
colnames(x) <- colnames(x_new) <- paste0("X", 1:5)
result <- conformal_split(x, y, model = fit, x_new = x_new)
```

A transformed response, such as `log(y) ~ x`, is an error: transform `y`
first or use
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md).
Write settings in the call as values (`span = 0.5`) and not as
variables, because the refit reads the call again. predictset warns when
it finds a variable it cannot check.

**Anything else**, through
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md):

``` r

forest <- make_model(
  train_fun = function(x, y) {
    ranger::ranger(y ~ ., data = data.frame(y = y, x), seed = 1)
  },
  predict_fun = function(object, x_new) {
    predict(object, data = as.data.frame(x_new))$predictions
  },
  type = "regression"
)

conformal_split(x, y, model = forest, x_new = x_new)
#> 
#> ── Conformal Prediction Intervals (Split Conformal) ────────────────────────────
#> • Coverage target: 90%
#> • Training: 250 | Calibration: 250 | Predictions: 200
#> • Conformal quantile: 2.1904
#> • Median interval width: 4.3809
```

## Classification

Adaptive prediction sets (APS) are small where the model is sure of the
class and larger where it is not. The labels below are random, with
probabilities that depend on `x`, so some cases cannot be settled:

``` r

set.seed(42)
n <- 900
xc <- matrix(rnorm(n * 4), ncol = 4)
scores <- exp(1.5 * cbind(A = xc[, 1], B = xc[, 2], C = 0))
yc <- factor(apply(scores, 1, function(s) sample(c("A", "B", "C"), 1, prob = s)))

forest_class <- make_model(
  train_fun = function(x, y) {
    ranger::ranger(y ~ ., data = data.frame(y = y, x), probability = TRUE, seed = 1)
  },
  predict_fun = function(object, x_new) {
    predict(object, data = as.data.frame(x_new))$predictions
  },
  type = "classification"
)

sets <- conformal_aps(xc[1:600, ], yc[1:600], model = forest_class,
                      x_new = xc[601:900, ], alpha = 0.10, seed = 1)
table(set_size(sets))
#> 
#>   1   2   3 
#>  19 187  94
coverage(sets, yc[601:900])
#> [1] 0.92
```

APS uses random numbers, as published. Pass `seed`, here and to
[`predict()`](https://rdrr.io/r/stats/predict.html), for the same sets
each time. `randomize = FALSE` avoids them, at the cost of larger sets.

## Coverage within groups

The guarantee is an average over all cases, and coverage can be too low
in one group and too high in another. Mondrian conformal finds a
separate quantile for each group, so that the guarantee holds within
each one:

``` r

set.seed(42)
n <- 1000
x <- matrix(rnorm(n * 3), ncol = 3)
groups <- ifelse(x[, 1] > 0, "high", "low")
y <- x[, 1] * 2 + ifelse(groups == "high", 3, 0.5) * rnorm(n)
x_new <- matrix(rnorm(1000 * 3), ncol = 3)
groups_new <- ifelse(x_new[, 1] > 0, "high", "low")
y_new <- x_new[, 1] * 2 + ifelse(groups_new == "high", 3, 0.5) * rnorm(1000)

pooled <- conformal_split(x, y, model = y ~ ., x_new = x_new)
coverage_by_group(pooled, y_new, groups_new)
#>   group  coverage   n target
#> 1  high 0.7804391 501    0.9
#> 2   low 1.0000000 499    0.9

by_group <- conformal_mondrian(x, y, model = y ~ ., x_new = x_new,
                               groups = groups, groups_new = groups_new)
coverage_by_group(by_group, y_new, groups_new)
#>   group  coverage   n target
#> 1  high 0.8682635 501    0.9
#> 2   low 0.9158317 499    0.9
```

This is one sample, so the noisy group comes out a little below 90%, at
87%, and the other a little above, at 92%. Over many samples each
averages at least 90%.

Each group needs enough calibration cases of its own: at least 9 at
`alpha = 0.10`. Below that its intervals are unbounded, with a warning.

## Checking the result

With known outcomes to compare against,
[`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md)
gives the share covered,
[`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
shows whether it holds across the range of predictions, and
[`interval_width()`](https://charlescoverdale.github.io/predictset/reference/interval_width.md)
or
[`set_size()`](https://charlescoverdale.github.io/predictset/reference/set_size.md)
show how precise the result is:

``` r

coverage(pooled, y_new)
#> [1] 0.89
coverage_by_bin(pooled, y_new, bins = 4)
#>   bin coverage   n mean_width
#> 1   1    1.000 250   7.177661
#> 2   2    0.996 250   7.177661
#> 3   3    0.768 250   7.177661
#> 4   4    0.796 250   7.177661
mean(interval_width(pooled))
#> [1] 7.177661
```

[`conformal_compare()`](https://charlescoverdale.github.io/predictset/reference/conformal_compare.md)
runs several methods on the same data:

``` r

conformal_compare(x, y, model = y ~ ., x_new = x_new, y_new = y_new,
                  methods = c("split", "cv"), seed = 1)
#> 
#> ── Conformal Method Comparison ─────────────────────────────────────────────────
#> 
#> • split: coverage = 0.91, mean width = 7.871, time = 0.002s
#> • cv: coverage = 0.896, mean width = 7.34, time = 0.166s
```
