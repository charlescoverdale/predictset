# predictset

[![CRAN
status](https://www.r-pkg.org/badges/version/predictset)](https://CRAN.R-project.org/package=predictset)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/predictset)](https://CRAN.R-project.org/package=predictset)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/predictset)](https://CRAN.R-project.org/package=predictset)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

**predictset** puts prediction intervals (regression) and prediction
sets (classification) around any model, using conformal prediction. Pass
a formula, a fitted `lm`, `glm` or `ranger`, or wrap anything else
(xgboost, keras, lightgbm) with
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md).

> **The version on CRAN, 0.4.0, has faults that change results.** They
> are corrected here and will be in the next release.
> [NEWS.md](https://charlescoverdale.github.io/predictset/NEWS.md) lists
> them. The ones most likely to matter: fitted models could be refitted
> with other settings, generalised linear models with a log link were
> predicted on the wrong scale, and prediction sets from trees could
> cover too little.

## Installation

``` r

# From CRAN
install.packages("predictset")

# The corrected version, from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/predictset")
```

## What is conformal prediction?

A model gives a point prediction: one number, or one class. Conformal
prediction measures the model’s errors on data it has not seen and turns
them into a range. For a target of 90%, the range contains the true
value at least 90% of the time, whatever the model and whatever the
distribution of the data.

The guarantee holds in finite samples and is an average over calibration
samples and new cases. The main requirement is that calibration and new
data are exchangeable, roughly that they are drawn from the same
distribution. A poor model still gets valid intervals, but wide ones.

## Regression

``` r

library(predictset)

set.seed(42)
n <- 500
x <- matrix(rnorm(n * 5), ncol = 5)
y <- x[, 1] * 2 + x[, 2] + rnorm(n)
x_new <- matrix(rnorm(500 * 5), ncol = 5)
y_new <- x_new[, 1] * 2 + x_new[, 2] + rnorm(500)  # true values, to check against

result <- conformal_split(x, y, model = y ~ ., x_new = x_new, alpha = 0.10)
result
#> 
#> -- Conformal Prediction Intervals (Split Conformal) ----------------------------
#> * Coverage target: 90%
#> * Training: 250 | Calibration: 250 | Predictions: 500
#> * Conformal quantile: 1.8763
#> * Median interval width: 3.7526

head(data.frame(pred = result$pred, lower = result$lower, upper = result$upper), 3)
#>        pred     lower      upper
#> 1 -1.061689 -2.937980  0.8146014
#> 2 -2.872889 -4.749180 -0.9965989
#> 3 -0.890400 -2.766691  0.9858906

# Close to 90%, above or below by chance
coverage(result, y_new)
#> [1] 0.928

# Predict for more data later, without fitting again
predict(result, newdata = matrix(rnorm(2 * 5), ncol = 5))
#>         pred     lower     upper
#> 1 -1.0897108 -2.966001 0.7865798
#> 2  0.3910777 -1.485213 2.2673683
```

## Classification

``` r

set.seed(42)
n <- 400
xc <- matrix(rnorm(n * 4), ncol = 4)
yc <- factor(ifelse(xc[, 1] + xc[, 2] + rnorm(n) > 0, "A", "B"))
xc_new <- matrix(rnorm(50 * 4), ncol = 4)

# A formula fits a logistic regression when there are two classes
sets <- conformal_aps(xc, yc, model = y ~ ., x_new = xc_new, alpha = 0.10, seed = 1)
sets$sets[1:3]
#> [[1]]
#> [1] "A"
#> 
#> [[2]]
#> [1] "A" "B"
#> 
#> [[3]]
#> [1] "B"
table(set_size(sets))
#> 
#>  1  2 
#> 36 14
```

With more than two classes, give a model that returns one probability
per class through
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md).

APS and RAPS use random numbers, as published, so pass `seed` for the
same sets each time. `randomize = FALSE` avoids them, at the cost of
larger sets. An empty set is replaced by the most probable class unless
`allow_empty = TRUE`.

## Three ways to give a model

**A formula** fits [`lm()`](https://rdrr.io/r/stats/lm.html), or a
logistic [`glm()`](https://rdrr.io/r/stats/glm.html) for two classes.

**A fitted model** that keeps its formula and call:

``` r

fit <- lm(y ~ X1 + X2, data = data.frame(y = y, x))
colnames(x) <- colnames(x_new) <- paste0("X", 1:5)
result <- conformal_split(x, y, model = fit, x_new = x_new)
```

Conformal prediction has to fit the model again on part of the data, so
the object you pass is a template. Its formula and settings are kept,
and models with a link function (`glm`,
[`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html),
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html)) are
predicted on the scale of the response. Write settings in the call as
values, not variables: the refit reads the call again, and predictset
warns when it finds a variable it cannot check. A transformed response,
such as `log(y) ~ x`, is an error. So is a model that cannot be
refitted.

**Anything else**, through a function that trains and a function that
predicts:

``` r

boosted <- make_model(
  train_fun = function(x, y) {
    xgboost::xgb.train(list(objective = "reg:squarederror", max_depth = 2),
                       xgboost::xgb.DMatrix(x, label = y), nrounds = 50)
  },
  predict_fun = function(object, x_new) predict(object, xgboost::xgb.DMatrix(x_new)),
  type = "regression"
)
conformal_split(x, y, model = boosted, x_new = x_new, seed = 1)
#> 
#> -- Conformal Prediction Intervals (Split Conformal) ----------------------------
#> * Coverage target: 90%
#> * Training: 250 | Calibration: 250 | Predictions: 500
#> * Conformal quantile: 2.0849
#> * Median interval width: 4.1698
```

## Choosing a method

| Situation | Method | Why |
|----|----|----|
| Regression, by default | [`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md) | Fast: one model fit |
| Small sample | [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md) or [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md)\* | Uses every row for training and calibration |
| Noise that varies with the predictors | `conformal_split(score_type = "normalized")` or [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md) | Width follows the noise |
| Classification, by default | [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md) | Larger sets for harder cases |
| Many classes | [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md) | Penalises long lists |
| Coverage needed in each group | [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md), [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md) | A quantile for each group |
| Test predictors distributed differently from training | [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md) | Reweights the calibration data |
| Data that arrive in order | [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)\*\* | Adjusts as it goes |

\*Both have a weaker guarantee than split conformal’s 1-α (Barber et
al. 2021). For Jackknife+ it is 1-2α (Theorem 1). For CV+ with K equal
folds it is a little lower, 1-2α-min{2(1-1/K)/(n/K+1), (1-K/n)/(K+1)}
(Theorem 4): 0.718 rather than 0.80 at α = 0.10 with 10 folds and 100
observations. In practice coverage is typically near 1-α. The basic
jackknife, `plus = FALSE`, has no guarantee.

\*\*The guarantee is for the average over a long run, not for each step.

## Functions

| Function | Type | Method | Reference |
|----|----|----|----|
| [`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md) | Regression | Split conformal | [Lei et al. (2018)](https://doi.org/10.1080/01621459.2017.1307116) |
| [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md) | Regression | CV+ | [Barber et al. (2021)](https://doi.org/10.1214/20-AOS1965) |
| [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md) | Regression | Jackknife+ (or basic jackknife) | [Barber et al. (2021)](https://doi.org/10.1214/20-AOS1965) |
| [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md) | Regression | Conformalized Quantile Regression | [Romano et al. (2019)](https://arxiv.org/abs/1905.03222) |
| [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md) | Regression | Mondrian (group-conditional) | [Vovk et al. (2005)](https://doi.org/10.1007/b106715) |
| [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md) | Regression | Weighted conformal (covariate shift) | [Tibshirani et al. (2019)](https://arxiv.org/abs/1904.06019) |
| [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md) | Classification | Adaptive Prediction Sets | [Romano, Sesia & Candes (2020)](https://arxiv.org/abs/2006.02544) |
| [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md) | Classification | Regularized APS | [Angelopoulos et al. (2021)](https://arxiv.org/abs/2009.14193) |
| [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md) | Classification | Least Ambiguous Classifier | [Sadinle, Lei & Wasserman (2019)](https://doi.org/10.1080/01621459.2017.1395341) |
| [`conformal_class_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_class_split.md) | Classification | The same as [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md) |  |
| [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md) | Classification | Mondrian (group-conditional) LAC | [Vovk et al. (2005)](https://doi.org/10.1007/b106715) |
| [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md) | Sequential | Adaptive Conformal Inference | [Gibbs & Candes (2021)](https://arxiv.org/abs/2106.00170) |
| [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md) | Diagnostic | Empirical coverage rate |  |
| [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md) | Diagnostic | Coverage within subgroups |  |
| [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md) | Diagnostic | Coverage by prediction quantile bin |  |
| [`interval_width()`](https://charlescoverdale.github.io/predictset/reference/interval_width.md) | Diagnostic | Width of prediction intervals |  |
| [`set_size()`](https://charlescoverdale.github.io/predictset/reference/set_size.md) | Diagnostic | Size of prediction sets |  |
| [`conformal_pvalue()`](https://charlescoverdale.github.io/predictset/reference/conformal_pvalue.md) | Diagnostic | Conformal p-values |  |
| [`conformal_compare()`](https://charlescoverdale.github.io/predictset/reference/conformal_compare.md) | Diagnostic | Compare multiple methods |  |
| [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md) | Utility | Wrap custom train/predict functions |  |

## More examples

### Noise that varies: normalised intervals

Plain split conformal gives every case the same width: too wide where
there is little noise, too narrow where there is much. The normalised
version scales each interval by an estimate of the noise.

``` r

set.seed(42)
x <- matrix(runif(500, 0, 10), ncol = 1)
y <- 2 * x[, 1] + rnorm(500, sd = 0.5 + 0.3 * x[, 1])  # noise grows with x
x_new <- matrix(seq(0, 10, length.out = 100), ncol = 1)

result <- conformal_split(x, y, model = y ~ ., x_new = x_new,
                          score_type = "normalized", seed = 1)

plot(x_new, result$pred, type = "l", ylim = range(result$lower, result$upper),
     xlab = "x", ylab = "Prediction and 90% interval")
lines(x_new, result$lower, lty = 2)
lines(x_new, result$upper, lty = 2)
```

![Prediction intervals against x: narrow near x = 0 and wide near x =
10.](reference/figures/README-normalised-1.png)

The default estimate of the noise is a straight line. Where it falls to
zero or below, predictset warns and uses a tenth of the average.
Coverage still holds, but a `scale_model` of your own, or
[`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md),
will suit such data better.

### Quantile regression

CQR starts from two models, one for a low quantile and one for a high
one, and moves them until they cover.

``` r

quantile_model <- function(tau) {
  make_model(
    train_fun = function(x, y) quantreg::rq(y ~ ., tau = tau, data = data.frame(y = y, x)),
    predict_fun = function(object, x_new) predict(object, as.data.frame(x_new)),
    type = "regression"
  )
}
colnames(x) <- colnames(x_new) <- "X1"
result <- conformal_cqr(x, y, quantile_model(0.05), quantile_model(0.95),
                        x_new = x_new, seed = 1)
range(interval_width(result))
#> [1]  0.632335 12.461757
```

### Coverage in each group

The usual guarantee is an average over everyone, and can hide a group
with too little coverage. Mondrian conformal finds a quantile for each
group.

``` r

set.seed(42)
draw <- function(n) {
  x <- matrix(rnorm(n * 3), ncol = 3)
  group <- ifelse(x[, 1] > 0, "high", "low")
  list(x = x, group = group,
       y = x[, 1] * 2 + ifelse(group == "high", 3, 0.5) * rnorm(n))
}
train <- draw(1000)
test <- draw(1000)

pooled <- conformal_split(train$x, train$y, model = y ~ ., x_new = test$x, seed = 1)
coverage_by_group(pooled, test$y, test$group)
#>   group  coverage   n target
#> 1  high 0.8203593 501    0.9
#> 2   low 1.0000000 499    0.9

by_group <- conformal_mondrian(train$x, train$y, model = y ~ ., x_new = test$x,
                               groups = train$group, groups_new = test$group, seed = 1)
coverage_by_group(by_group, test$y, test$group)
#>   group  coverage   n target
#> 1  high 0.8782435 501    0.9
#> 2   low 0.8797595 499    0.9
```

### Covariate shift

When the new data have predictors distributed differently from the
training data,
[`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
reweights the calibration data. The weight is the likelihood ratio of
new to training predictors, over every predictor that shifts. Here only
the first does:

``` r

set.seed(42)
x <- matrix(rnorm(1000 * 3), ncol = 3)
y <- x[, 1] * 2 + exp(0.6 * x[, 1]) * rnorm(1000)
x_new <- cbind(rnorm(1000, mean = 1), matrix(rnorm(1000 * 2), ncol = 2))
y_new <- x_new[, 1] * 2 + exp(0.6 * x_new[, 1]) * rnorm(1000)

ratio <- function(x) dnorm(x[, 1], mean = 1) / dnorm(x[, 1], mean = 0)
weighted <- conformal_weighted(x, y, model = y ~ ., x_new = x_new,
                               weights = ratio(x), weights_new = ratio(x_new), seed = 1)
unweighted <- conformal_split(x, y, model = y ~ ., x_new = x_new, seed = 1)

c(unweighted = coverage(unweighted, y_new), weighted = coverage(weighted, y_new))
#> unweighted   weighted 
#>      0.766      0.882
```

A new case far outside the training data gets the whole line, because
nothing in the calibration data can say how large the error is there.

### Data that arrive in order

Adaptive conformal inference widens the intervals after a miss and
narrows them after a hit.

``` r

set.seed(42)
n <- 500
y_true <- cumsum(rnorm(n, sd = 0.1)) + rnorm(n)  # a drifting series
y_pred <- c(0, y_true[-n])                       # the last value as the forecast

result <- conformal_aci(y_pred, y_true, alpha = 0.10, gamma = 0.01)
result
#> 
#> -- Adaptive Conformal Inference ------------------------------------------------
#> * Target coverage: 90%
#> * Observations: 500
#> * Learning rate (gamma): 0.01
#> * Empirical coverage: 89%
#> * Alpha range: [0.049, 0.161]
plot(result)
#> Steps not drawn: 9 where the interval is the whole line.
```

![Intervals for 500 steps above the adaptive alpha, which moves around
0.1.](reference/figures/README-aci-1.png)

For forecasts several steps ahead see
[conformalForecast](https://CRAN.R-project.org/package=conformalForecast),
and for more online methods
[AdaptiveConformal](https://github.com/herbps10/AdaptiveConformal)
(GitHub).

### Comparing methods and checking results

``` r

set.seed(42)
x <- matrix(rnorm(60 * 4), ncol = 4)
y <- x[, 1] * 2 + rnorm(60)
x_new <- matrix(rnorm(500 * 4), ncol = 4)
y_new <- x_new[, 1] * 2 + rnorm(500)

conformal_compare(x, y, model = y ~ ., x_new = x_new, y_new = y_new,
                  methods = c("split", "cv", "jackknife"), seed = 1)
#> 
#> -- Conformal Method Comparison -------------------------------------------------
#> 
#> * split: coverage = 0.938, mean width = 4.148, time = 0.001s
#> * cv: coverage = 0.906, mean width = 3.67, time = 0.03s
#> * jackknife: coverage = 0.904, mean width = 3.676, time = 0.071s

result <- conformal_split(x, y, model = y ~ ., x_new = x_new, seed = 1)
coverage_by_bin(result, y_new, bins = 4)
#>   bin coverage   n mean_width
#> 1   1    0.928 125   4.147744
#> 2   2    0.984 125   4.147744
#> 3   3    0.920 125   4.147744
#> 4   4    0.920 125   4.147744
```

One data set does not rank methods: with another seed the order can
change. Average over many before choosing one for its width.

Coverage well below target usually means that the new data are not like
the calibration data. Coverage well above it means intervals wider than
they need to be.
[`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md)
and
[`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
show where. For outlier detection,
[`conformal_pvalue()`](https://charlescoverdale.github.io/predictset/reference/conformal_pvalue.md)
turns scores into p-values.

## Limitations

- **Small samples give unbounded intervals, by design.** With fewer than
  9 calibration cases at `alpha = 0.10`, no finite interval has the
  guarantee, so predictset returns `Inf`. The same holds for each group
  in the Mondrian methods.
- **Split methods train on half the data.** Jackknife+ and CV+ use all
  of it, but fit the model once per row or per fold.
- **Time series need care.** Observations in order are not exchangeable.
  Only
  [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  is meant for them.
- **Classification needs probabilities.** Coverage holds whatever they
  are, but sets are small only when the probabilities are good.
- **Predictors must be numeric.** Encode factors first, for example with
  `stats::model.matrix(~ . - 1, data = x)`. When `x` and `x_new` both
  have column names they are matched by name, otherwise by position.

## How does it compare with other packages?

|  | **predictset** | [probably](https://probably.tidymodels.org/) | [conformalInference](https://github.com/ryantibs/conformal) | [MAPIE](https://mapie.readthedocs.io/) |
|----|----|----|----|----|
| Language | R | R | R | Python |
| Classification | Yes | No | No | Yes |
| Models | Any | tidymodels | Any | Any |
| On CRAN | Yes | Yes | No | Not applicable |
| Jackknife+ / CV+ | Both | CV+ | Jackknife+ | Both |
| Conformalized quantile regression | Yes | Yes | No | Yes |
| Group-conditional (Mondrian) | Yes | No | No | Another method |
| Weighted, for covariate shift | Yes | No | Yes | No |
| Adaptive, for data in order | Yes | No | No | Yes |

Checked in December 2026, against probably 1.2.0 and MAPIE 1.6.0. If you
work in tidymodels and need regression intervals only, probably fits
your workflow better.

## References

- **Vovk, Gammerman, Shafer (2005)**. [*Algorithmic Learning in a Random
  World*](https://doi.org/10.1007/b106715). Springer. The foundational
  book introducing conformal prediction.
- **Lei, G’Sell, Rinaldo, Tibshirani, Wasserman (2018)**.
  [Distribution-free predictive inference for
  regression](https://doi.org/10.1080/01621459.2017.1307116). *Journal
  of the American Statistical Association*, 113(523), 1094–1111.
  Formalises split conformal prediction.
- **Barber, Candes, Ramdas, Tibshirani (2021)**. [Predictive inference
  with the Jackknife+](https://doi.org/10.1214/20-AOS1965). *Annals of
  Statistics*, 49(1), 486–507. Introduces Jackknife+ and CV+, which
  avoid the efficiency loss from data splitting.
- **Romano, Patterson, Candes (2019)**. [Conformalized quantile
  regression](https://arxiv.org/abs/1905.03222). *NeurIPS 2019*.
  Combines quantile regression with conformal calibration for adaptive
  intervals.
- **Romano, Sesia, Candes (2020)**. [Classification with valid and
  adaptive coverage](https://arxiv.org/abs/2006.02544). *NeurIPS 2020*.
  Introduces Adaptive Prediction Sets (APS) for classification.
- **Angelopoulos, Bates, Malik, Jordan (2021)**. [Uncertainty sets for
  image classifiers using conformal
  prediction](https://arxiv.org/abs/2009.14193). *ICLR 2021*. Introduces
  Regularized APS (RAPS) to reduce set sizes.
- **Sadinle, Lei, Wasserman (2019)**. [Least ambiguous set-valued
  classifiers with bounded error
  levels](https://doi.org/10.1080/01621459.2017.1395341). *Journal of
  the American Statistical Association*, 114(525), 223–234. The LAC
  method for classification.
- **Tibshirani, Barber, Candes, Ramdas (2019)**. [Conformal prediction
  under covariate shift](https://arxiv.org/abs/1904.06019). *NeurIPS
  2019*. Weighted conformal prediction for distribution shift.
- **Gibbs, Candes (2021)**. [Adaptive conformal inference under
  distribution shift](https://arxiv.org/abs/2106.00170). *NeurIPS 2021*.
  Online alpha adjustment for sequential prediction.

For an introduction see Angelopoulos and Bates (2023), [A gentle
introduction to conformal prediction and distribution-free uncertainty
quantification](https://arxiv.org/abs/2107.07511).

## Related packages

| Package | Description |
|----|----|
| [`nowcast`](https://github.com/charlescoverdale/nowcast) | Economic nowcasting (pairs with predictset for prediction intervals) |
| [`ivcheck`](https://github.com/charlescoverdale/ivcheck) | IV diagnostics and LATE-assumption falsification |
| [`mpshock`](https://github.com/charlescoverdale/mpshock) | Monetary policy shock series |
| [`inflationkit`](https://github.com/charlescoverdale/inflationkit) | Inflation analysis and forecast evaluation |
| [`probably`](https://probably.tidymodels.org/) | Conformal regression within the tidymodels ecosystem |
| [`conformalInference`](https://github.com/ryantibs/conformal) | Research code by Tibshirani et al. (2019, GitHub only) |
| [`evaluatellm`](https://github.com/charlescoverdale/evaluatellm) | Statistical inference for LLM evaluations (clustered SEs, paired comparisons, prediction-powered inference) |

## Issues

Found a bug or have a feature request? Please [open an
issue](https://github.com/charlescoverdale/predictset/issues) on GitHub.
