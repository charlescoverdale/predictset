# Split Conformal Prediction Intervals

Constructs prediction intervals using split conformal inference. The
data is split into training and calibration sets; nonconformity scores
are computed on the calibration set and used to form intervals on new
data.

## Usage

``` r
conformal_split(
  x,
  y,
  model,
  x_new,
  alpha = 0.1,
  cal_fraction = 0.5,
  score_type = c("absolute", "normalized"),
  scale_model = NULL,
  seed = NULL
)
```

## Arguments

- x:

  A numeric matrix or data frame of predictor variables.

- y:

  A numeric vector of response values.

- model:

  A fitted model object (e.g., from
  [`lm()`](https://rdrr.io/r/stats/lm.html)), a
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
  specification, or a formula (which will fit a linear model). The
  response must not be transformed: see Details.

- x_new:

  A numeric matrix or data frame of new predictor variables for which to
  compute prediction intervals. Columns are matched to `x` by name when
  both have column names, and by position otherwise.

- alpha:

  Miscoverage level. Default `0.10` gives 90 percent prediction
  intervals.

- cal_fraction:

  Fraction of data used for calibration. Default `0.5`.

- score_type:

  Type of nonconformity score. `"absolute"` (default) uses absolute
  residuals and produces constant-width intervals. `"normalized"`
  divides residuals by a local scale estimate from `scale_model`,
  producing locally-adaptive interval widths.

- scale_model:

  A
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
  specification for predicting absolute residuals (used only when
  `score_type = "normalized"`). Must return positive predictions. If
  `NULL` and `score_type = "normalized"`, a default model is fitted
  using [`lm()`](https://rdrr.io/r/stats/lm.html) on absolute residuals.
  Predictions below a tenth of the average scale predicted for the
  training data are raised to that value, with a warning if any are zero
  or negative.

- seed:

  Optional random seed for reproducible data splitting. Set for the
  duration of the call only; the global random stream is restored on
  exit.

## Value

A `predictset_reg` object (a list) with components:

- pred:

  Numeric vector of point predictions for `x_new`.

- lower:

  Numeric vector of lower bounds.

- upper:

  Numeric vector of upper bounds.

- alpha:

  The miscoverage level used.

- method:

  Character string `"split"`.

- scores:

  Numeric vector of calibration nonconformity scores.

- quantile:

  The conformal quantile used to form intervals.

- n_cal:

  Number of calibration observations.

- n_train:

  Number of training observations.

- fitted_model:

  The fitted model object.

- model:

  The `predictset_model` specification.

- columns:

  The training column names, and whether they were supplied.

- scale_floor:

  The smallest scale used (normalised scores only).

## Details

A fitted model is refitted on the training split and predicted on the
scale of the response, so a Poisson
[`glm()`](https://rdrr.io/r/stats/glm.html) gives predicted means, not
logs.

A formula or fitted model with a transformed response, such as
`log(y) ~ x`, is an error, because the intervals are for `y` as
supplied. For intervals on the log scale, pass `log(y)` as `y`. For
intervals on the original scale, use
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md):


    make_model(
      train_fun = function(x, y) lm(log(y) ~ ., data = data.frame(y = y, x)),
      predict_fun = function(object, x_new) {
        exp(predict(object, newdata = as.data.frame(x_new)))
      },
      type = "regression"
    )

With `score_type = "normalized"` and the default scale model, a straight
line through the absolute residuals can fall to zero or below when the
noise grows faster than linearly. The floor described under
`scale_model` keeps the intervals from becoming very wide there. It uses
the training data only, so the coverage guarantee holds, but a scale
model that is always positive gives narrower intervals.

## References

Lei, J., G'Sell, M., Rinaldo, A., Tibshirani, R.J. and Wasserman, L.
(2018). Distribution-free predictive inference for regression. *Journal
of the American Statistical Association*, 113(523), 1094-1111.
[doi:10.1080/01621459.2017.1307116](https://doi.org/10.1080/01621459.2017.1307116)

## See also

Other regression methods:
[`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md),
[`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md),
[`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md),
[`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md),
[`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md),
[`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)

## Examples

``` r
set.seed(42)
n <- 200
x <- matrix(rnorm(n * 3), ncol = 3)
y <- x[, 1] * 2 + rnorm(n)
x_new <- matrix(rnorm(50 * 3), ncol = 3)

result <- conformal_split(x, y, model = y ~ ., x_new = x_new)
print(result)
#> 
#> ── Conformal Prediction Intervals (Split Conformal) ────────────────────────────
#> • Coverage target: "90%"
#> • Training: 100 | Calibration: 100 | Predictions: 50
#> • Conformal quantile: 1.4914
#> • Median interval width: 2.9828
```
