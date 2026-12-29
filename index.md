# predictset

Put a range around any model’s predictions, and know how often the range
will be right.

## A prediction is one number. How wrong could it be?

Ask a model what an American graduate with ten years of experience
earns, and it gives you one figure: about USD 1,200 a week, on data from
the 2000 census. It does not say whether to expect USD 1,100 to 1,300 or
USD 100 to 3,000. For most decisions that is the part that matters.

The usual ways to get a range lean on assumptions. The textbook formula
for a regression takes the errors to be bell-shaped, with the same
spread for everyone. Pay is not like that. On these data, the textbook
90% range holds the true figure 98 per cent of the time: it is far too
wide. Many machine learning models give no range at all.

**Conformal prediction** gets the range from the model’s own track
record instead:

1.  Set aside part of the data, and fit the model on the rest
2.  See how far off the model is on the part it has not seen
3.  For a 90% range, find the error that 90% of those cases stay within,
    and add and subtract it from every new prediction

That is all there is to the simplest version, and it comes with a
guarantee. The range holds the true value at least 90% of the time, for
any model and any shape of data, in small samples as well as large ones.
A poor model still gets honest ranges. They are just wide.

The catch is in what the guarantee asks for and what it leaves out:

- **New cases must be like the old ones.** More exactly, the order of
  old and new cases must carry no information. Data that arrive over
  time often break this
- **It holds on average.** The range can be right 97% of the time for
  one group and 80% for another
- **The simplest range has the same width for everyone,** however easy
  or hard the case

Much of the research since has gone into versions that deal with these.
`predictset` puts the main ones behind functions that work in much the
same way, for numbers (a prediction interval) and for categories (a
prediction set), with tools to check the result.

## How is this different from what already exists?

By hand, the simplest version takes a few lines:

``` r

# Without predictset
half   <- sample(nrow(x), nrow(x) / 2)
fit    <- lm(y ~ ., data = data.frame(x, y)[half, ])
errors <- abs(y[-half] - predict(fit, x[-half, ]))
margin <- sort(errors)[ceiling((length(errors) + 1) * 0.90)]
point  <- predict(fit, x_new)
range  <- data.frame(lower = point - margin, upper = point + margin)

# With predictset
range <- conformal_split(x, y, model = y ~ ., x_new = x_new, alpha = 0.10)
```

The package earns its place in the versions that come after: ranges that
fit the case, coverage within each group, sets of categories, data in
time order. Here it is beside three that cover part of the same ground:

|  | **predictset** | [probably](https://probably.tidymodels.org/) | [conformalInference](https://github.com/ryantibs/conformal) | [MAPIE](https://github.com/scikit-learn-contrib/MAPIE) |
|----|----|----|----|----|
| Language | R | R | R | Python |
| Where to get it | CRAN | CRAN | GitHub | PyPI |
| Works with | Any model | tidymodels | Any model | Any scikit-learn style model |
| Sets of categories | Yes | No | No | Yes |
| Small samples: CV+ or Jackknife+ | Both | CV+ | Jackknife+ | Both |
| Range fitted to the case, from quantile regression | Yes | Yes | No | Yes |
| Coverage within each group | Yes | No | No | Yes, by another method |
| New cases that differ from the old | Yes | No | Yes | No |
| Data in time order | Yes | No | No | Yes |

Checked in December 2026, against probably 1.2.0 and MAPIE 1.6.0. If you
work in tidymodels and predict numbers, probably will fit your code
better. [rtemis](https://CRAN.R-project.org/package=rtemis) gives ranges
and sets for the models it trains itself, and
[pintervals](https://CRAN.R-project.org/package=pintervals) gives ranges
for any model, with coverage within groups or within bands of the
outcome. [svylearn](https://CRAN.R-project.org/package=svylearn) gives
ranges and sets for survey data. For forecasts several steps ahead, see
[conformalForecast](https://CRAN.R-project.org/package=conformalForecast).

## Installation

``` r

install.packages("predictset")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/predictset")
```

**This page describes the development version. The version on CRAN,
0.4.0, has faults that change results.** The ones most likely to matter:
fitted models could be refitted with other settings, models with a log
link were predicted on the wrong scale, and prediction sets from tree
models could cover too little. The [change
log](https://charlescoverdale.github.io/predictset/news/) lists them
all.

## Examples

The data come with R or with
[wooldridge](https://CRAN.R-project.org/package=wooldridge), the data
package for the econometrics textbook.

### 1. What will this person earn?

``` r

library(predictset)

# Weekly pay, years of schooling and years of experience, from the 2000 US census
data("census2000", package = "wooldridge")
pay    <- exp(census2000$lweekinc)
person <- census2000[c("educ", "exper")]

# Hold back some people, to check the ranges against later
set.seed(42)
new <- sample(nrow(person), 9501)

model <- y ~ educ + exper + I(exper^2)
one_width <- conformal_split(person[-new, ], pay[-new], model = model,
                         x_new = person[new, ], alpha = 0.10, seed = 1)
one_width
#> 
#> -- Conformal Prediction Intervals (Split Conformal) ----------------------------
#> * Coverage target: 90%
#> * Training: 10000 | Calibration: 10000 | Predictions: 9501
#> * Conformal quantile: 905.5268
#> * Median interval width: 1811.0536

coverage(one_width, pay[new])
#> [1] 0.9037996
```

`alpha = 0.10` asks for a range that is right 90% of the time, and it
was right for 90.4 per cent of people the model had not seen. Here are
two of them, each with ten years of experience. One has 12 years of
schooling, up to the end of high school, and one has 16, as for a
degree:

``` r

two <- data.frame(educ = c(12, 16), exper = 10)
predict(one_width, two)
#>        pred     lower    upper
#> 1  564.9076 -340.6192 1470.434
#> 2 1235.4197  329.8929 2140.946
```

The range is right on average, but not yet useful. It has the same width
for both, and for the first it starts below zero.

### 2. Is it right for everyone?

``` r

group <- cut(person$educ, c(0, 12, 15, 16), labels = c("School", "Some college", "Degree"))
coverage_by_group(one_width, pay[new], group[new])
#>          group  coverage    n target
#> 1       School 0.9635485 4554    0.9
#> 2 Some college 0.9197985 2581    0.9
#> 3       Degree 0.7713440 2366    0.9
```

No. It is right for 96 per cent of people who stopped at school and 77
per cent of people with a degree, whose pay varies more. The 90% was an
average over everyone.
[`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md)
measures the errors within each group, so that the guarantee holds in
each:

``` r

by_group <- conformal_mondrian(person[-new, ], pay[-new], model = model, x_new = person[new, ],
                               groups = group[-new], groups_new = group[new], seed = 1)
coverage_by_group(by_group, pay[new], group[new])
#>          group  coverage    n target
#> 1       School 0.8998682 4554    0.9
#> 2 Some college 0.9012011 2581    0.9
#> 3       Degree 0.8998309 2366    0.9
```

### 3. Can the range fit the person?

Conformalized quantile regression starts from two models, one for a low
guess and one for a high one, then moves both until the range between
them is right often enough.
[`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
wraps any model that can be fitted and can predict. Here it is quantile
regression from the package `quantreg`:

``` r

quantile_model <- function(tau) {
  make_model(
    train_fun   = function(x, y) quantreg::rq(y ~ educ * exper + I(exper^2), tau = tau, data = data.frame(x, y)),
    predict_fun = function(object, x_new) predict(object, as.data.frame(x_new)),
    type = "regression"
  )
}
own_width <- conformal_cqr(person[-new, ], pay[-new], quantile_model(0.05), quantile_model(0.95),
                        x_new = person[new, ], alpha = 0.10, seed = 1)
coverage(own_width, pay[new])
#> [1] 0.8983265
predict(own_width, two)
#>        pred    lower    upper
#> 1  717.0967 223.8245 1210.369
#> 2 1315.2474 342.0566 2288.438
```

![Two charts of weekly pay against years of experience, for people who
left after high school and for people with a degree. The range with one
width for everyone is too wide for the first and too narrow for the
second. The fitted range widens with experience. It is mostly narrower
for the first and wider for the
second.](reference/figures/README-earnings-1.png)

The two ranges are right about equally often, but the fitted one is
narrower where pay is predictable and wider where it is not. Nobody is
offered negative pay. (Each panel shows 700 of the people held back. 6
of the 1,400 earn more than USD 6,500 and are off the chart.)

### 4. What if the answer is yes or no?

For categories, the range becomes a set: every answer that cannot be
ruled out. Here are decisions on mortgage applications, from another
data set in the textbook. Which could be called from the figures alone?

``` r

data("loanapp", package = "wooldridge")
keep <- c("obrat", "loanprc", "unem", "pubrec", "mortlat1", "mortlat2", "chist", "sch")
loans <- na.omit(loanapp[c("approve", keep)])
decision <- factor(loans$approve, levels = 1:0, labels = c("approve", "reject"))

set.seed(42)
new_loan <- sample(nrow(loans), 700)

# A formula fits a logistic regression when there are two answers
sets <- conformal_aps(loans[-new_loan, keep], decision[-new_loan], model = y ~ .,
                      x_new = loans[new_loan, keep], alpha = 0.05, seed = 1)
coverage(sets, decision[new_loan])
#> [1] 0.9542857

answer <- vapply(sets$sets, function(s) paste(sort(s), collapse = " or "), "")
table(answer, decision = decision[new_loan])
#>                    decision
#> answer              approve reject
#>   approve               396     30
#>   approve or reject     216     51
#>   reject                  2      5
```

The model settles most cases, and for 38 per cent it says “approve or
reject”, which means a person should look. The average hides something
here too. Rejections are rare, and 35 per cent of the applications that
were rejected got the answer “approve”. Always check the group you care
about.

### 5. What if the world changes?

The guarantee needs new cases to be like old ones, and markets do not
oblige. Suppose you want a range for tomorrow’s move in the FTSE 100,
and your forecast is no change. Adaptive conformal inference widens the
range after a miss and narrows it after a hit:

``` r

move <- 100 * diff(log(EuStockMarkets[, "FTSE"]))
year <- floor(time(move) + 1e-6)

adaptive <- conformal_aci(y_pred = 0 * move, y_true = move, alpha = 0.10, gamma = 0.02)

# The same without adapting: the range that held 90% of all earlier moves
static <- conformal_aci(y_pred = 0 * move, y_true = move, alpha = 0.10, gamma = 1e-9)

round(100 * rbind(static   = tapply(static$covered, year, mean),
                  adaptive = tapply(adaptive$covered, year, mean)), 1)
#>          1991 1992 1993 1994 1995 1996 1997 1998
#> static   86.9 88.1 94.2 84.2 95.0 96.2 80.4 79.3
#> adaptive 88.5 90.8 90.8 88.8 91.5 90.0 86.9 90.5
```

![Daily moves in the FTSE 100 from 1991 to 1998 with a range for each
day. The range narrows in the calm years of the middle 1990s and widens
from 1997.](reference/figures/README-ftse-1.png)

Over the calm years the static range learned to be too narrow, and in
1998 it was right 79 per cent of the time. The adaptive one was right 91
per cent. Its promise is about the long run, not any one day. (On 20 of
the 1,859 days it was too early, or there had been too many misses, for
any finite range. Those days have no bar.)

## Functions

### Ranges for numbers

| Function | Use it when | Method |
|----|----|----|
| [`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md) | You want a fast default: one model fit. `score_type = "normalized"` lets the width vary | Split conformal |
| [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md) | The spread differs from case to case | Conformalized quantile regression |
| [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md) | The range must be right within each group | Mondrian |
| [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md) | The sample is too small to set half aside. Fits the model once per fold | CV+ |
| [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md) | As above, for very small samples. Fits the model once per row | Jackknife+ |
| [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md) | New cases have different characteristics from old ones, and you can say by how much | Weighted conformal |
| [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md) | Data arrive in order | Adaptive conformal inference |

### Sets of categories

| Function | Use it when | Method |
|----|----|----|
| [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md) | You want a default: larger sets for harder cases | Adaptive prediction sets |
| [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md) | There are many categories and sets get too long | Regularised adaptive prediction sets |
| [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md) | You want the smallest sets on average | Least ambiguous classifier |
| [`conformal_class_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_class_split.md) | Deprecated: use [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md), which is the same | Least ambiguous classifier |
| [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md) | The set must be right within each group | Mondrian |

### Checking the result

| Function | Description |
|----|----|
| [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md) | How often the range or set held the true answer |
| [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md) | The same within each group |
| [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md) | The same for low, middle and high predictions |
| [`interval_width()`](https://charlescoverdale.github.io/predictset/reference/interval_width.md) | Width of each range |
| [`set_size()`](https://charlescoverdale.github.io/predictset/reference/set_size.md) | Number of categories in each set |
| [`conformal_compare()`](https://charlescoverdale.github.io/predictset/reference/conformal_compare.md) | Several methods on the same data |
| [`conformal_pvalue()`](https://charlescoverdale.github.io/predictset/reference/conformal_pvalue.md) | How unusual a new case is, as a p-value |

### Models

| Function | Description |
|----|----|
| [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md) | Wraps any model, from two functions: one that fits and one that predicts |

Ranges and sets have [`print()`](https://rdrr.io/r/base/print.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods, and
all but those from
[`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
have [`predict()`](https://rdrr.io/r/stats/predict.html) and
[`summary()`](https://rdrr.io/r/base/summary.html) methods too. The
[guide](https://charlescoverdale.github.io/predictset/articles/predictset.html)
shows more, including a random forest.

### Good to know

- **Three ways to give a model.** A formula fits a linear regression, or
  a logistic one for two categories. A fitted model works if it keeps
  its formula and call (`lm`, `glm`, `ranger`). Anything else, such as
  xgboost, goes through
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
- **A fitted model is a template.** It is fitted again on part of the
  data. Write its settings as values and not as variables, because the
  call is read again. A transformed outcome, such as `log(y) ~ x`, is an
  error: transform `y` first
- **Small samples can give an endless range, on purpose.** With fewer
  than 9 cases to measure errors on, no finite range can promise 90%, so
  the answer is `Inf`. The same goes for each group in the Mondrian
  methods
- **CV+ and Jackknife+ promise less on paper.** At `alpha = 0.10` the
  guarantee is 80% for Jackknife+ and a little lower for CV+. In
  practice both are usually near 90%
- **One sample can land below the target.** 90% is an average over many
  samples. One data set does not rank methods either
- **Predictors must be numbers.** Turn categories into columns first,
  for example with `model.matrix(~ . - 1, data = x)`. When old and new
  data both have column names, columns are matched by name
- **APS and RAPS use random numbers,** as published. Pass `seed` to get
  the same sets again, to
  [`predict()`](https://rdrr.io/r/stats/predict.html) as well

## Academic references

- Angelopoulos, A. N. and Bates, S. (2023). Conformal prediction: a
  gentle introduction. *Foundations and Trends in Machine Learning*,
  16(4), 494-591.
  [doi:10.1561/2200000101](https://doi.org/10.1561/2200000101). The
  place to start: a hands-on introduction with worked examples.
- Lei, J., G’Sell, M., Rinaldo, A., Tibshirani, R. J. and Wasserman, L.
  (2018). Distribution-free predictive inference for regression.
  *Journal of the American Statistical Association*, 113(523),
  1094-1111.
  [doi:10.1080/01621459.2017.1307116](https://doi.org/10.1080/01621459.2017.1307116).
  The method behind
  [`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md).
- Romano, Y., Patterson, E. and Candès, E. J. (2019). Conformalized
  quantile regression. *Advances in Neural Information Processing
  Systems*, 32. [arXiv:1905.03222](https://arxiv.org/abs/1905.03222).
  The method behind
  [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md).
- Gibbs, I. and Candès, E. J. (2021). Adaptive conformal inference under
  distribution shift. *Advances in Neural Information Processing
  Systems*, 34. [arXiv:2106.00170](https://arxiv.org/abs/2106.00170).
  The method behind
  [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md).

The help page of each function names the paper it follows.

## Related packages

| Package | What it adds |
|----|----|
| [probably](https://probably.tidymodels.org/) | Conformal intervals inside tidymodels |
| [conformalForecast](https://CRAN.R-project.org/package=conformalForecast) | Conformal prediction for forecasts several steps ahead |
| [quantreg](https://CRAN.R-project.org/package=quantreg) | Quantile regression, to use with [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md) |
| [nowcast](https://github.com/charlescoverdale/nowcast) | Estimates of the current quarter from monthly data |
| [evaluatellm](https://github.com/charlescoverdale/evaluatellm) | Standard errors and comparisons for tests of language models |
| [ivcheck](https://github.com/charlescoverdale/ivcheck) | Tests of whether an instrument is valid |

## Licence

MIT. The examples use data from the
[wooldridge](https://CRAN.R-project.org/package=wooldridge) package and
`EuStockMarkets` from R itself.

Please report problems at [GitHub
Issues](https://github.com/charlescoverdale/predictset/issues).

## Keywords

conformal prediction, prediction intervals, prediction sets,
uncertainty, coverage guarantee, distribution-free, quantile regression,
machine learning, forecasting
