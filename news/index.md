# Changelog

## predictset (development version)

- `conformal_class_split()`, deprecated since it is the same as
  [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md),
  is gone. Use
  [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md).

### Arguments that are now needed

Three functions carried on without an input that their method needs, and
gave intervals with no coverage guarantee. They now stop and ask for it.

- [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md)
  and
  [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md)
  need `x_new`. Without it they gave intervals for the training data,
  which the models had already seen.
- [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  needs `weights_new` when the weights are not all equal, and so does
  [`predict()`](https://rdrr.io/r/stats/predict.html) on its result.
  Without it, every new case got the same interval, so the weights could
  not correct for the shift.

### Corrections from the last check

- Fitted models from
  [`MASS::glmmPQL()`](https://rdrr.io/pkg/MASS/man/glmmPQL.html),
  `gbm::gbm()` and `earth::earth(glm = )` are predicted on the scale of
  the response. They were predicted on the log or logit scale, without a
  message: for counts that average 21 the predictions averaged 3 and the
  intervals were more than three times as wide as they should be. The
  package now asks the
  [`predict()`](https://rdrr.io/r/stats/predict.html) method of a class
  it does not know which scale it uses.

- [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md)
  and
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md)
  give a group that was not in `groups` an endless interval or every
  class, like a group with too few cases. It got the quantile of all
  groups together, which has no guarantee for that group.

### Bug fixes

These came from checking every exported function against a second
version written from its paper. The bounds of split conformal, CV+,
Jackknife+, CQR, Mondrian and weighted intervals all matched. The faults
were in the classification sets, in how a fitted model is refitted, and
in [`predict()`](https://rdrr.io/r/stats/predict.html) and the
diagnostics.

- [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md),
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md)
  and [`predict()`](https://rdrr.io/r/stats/predict.html) include
  classes whose score equals the quantile. The set rule was a
  rearrangement of the score, and rounding dropped classes sitting
  exactly on the threshold. **Results change** for models with few
  distinct probabilities (trees, nearest neighbours, vote shares): with
  true probabilities of 0.3 and 0.9 and a 90% target, coverage was 80%
  and is now 95%. Smooth models such as `glm` give the same sets as
  before.

- A fitted `glm` with a log or other non-identity link is predicted on
  the scale of the response. It was predicted on the link scale.
  **Results change**: a Poisson `glm` with a true mean of 7.39 gave 1.94
  and now gives 6.97. The same applies to
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  `lme4::glmer()` and `glmmTMB::glmmTMB()`. `VGAM::vglm()` is now an
  error that points to
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md).
  Classification with a binomial `glm` was already right.

- A formula or fitted model with a transformed response, such as
  `log(y) ~ x`, is an error in the regression methods. It was fitted as
  `y ~ x` without a message. Transform `y` first, or use
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
  to back-transform the predictions: see
  [`?conformal_split`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md).

- [`predict()`](https://rdrr.io/r/stats/predict.html) on a
  classification object keeps the RAPS penalties and the Mondrian group
  quantiles, so its output can be predicted from again. **Results
  change** for a second call: RAPS coverage was 57% against a 90% target
  and is now 91%.

- `conformal_split(score_type = "normalized")` warns when the scale
  model predicts zero or less, including the default one, and raises
  scale estimates to at least a tenth of the average scale in the
  training data (was 1e-6). **Results change** where the default
  straight line reached zero: with noise of `exp(x)` the median width
  was 296,406 and is now 7, with coverage still at 90%. The floor uses
  the training data only, so the guarantee is unaffected.

- `x_new` and `newdata` are matched to `x` by column name when both have
  names, and a missing or extra column is an error. Columns were used by
  position. **Results change** for models that take a matrix (`glmnet`,
  `xgboost`) when the order differed: coverage was 25% in one example
  and is now 85%, the same as with the columns in order. Without names
  on both sides, position is still used.

- A fitted model is refitted with the settings it was supplied with. The
  refit reads the model’s call again, and a setting given as a variable
  was looked up at that point. **Results change** when the variable had
  changed: forests fitted in a loop over `min.node.size` were all
  refitted with the last value, and `quantreg::rq(tau = k)` could be
  refitted at another quantile. Settings that the fitted object keeps
  are now taken from it. For the rest there is a warning that names the
  variable.

- [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md),
  [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md)
  and
  [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
  stop when the true values for intervals are text or a factor. They
  compared numbers as text: 0.69 instead of 0.97 in one example.

- [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md)
  can give an empty interval, with its lower bound above its upper one,
  where the quantile models are too wide.
  [`interval_width()`](https://charlescoverdale.github.io/predictset/reference/interval_width.md)
  gives these a width of 0, not a negative one, and
  [`print()`](https://rdrr.io/r/base/print.html) counts them.

- Models that return a plain vector of probabilities for a single row,
  as [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)
  does, work. They were an error.

- [`predict()`](https://rdrr.io/r/stats/predict.html) stops when given
  an argument it does not use, such as `groups_new` for a split
  conformal object. It ignored them.

- The plot methods accept `main`, `xlab`, `ylab` and `ylim`, which were
  an error. With more than `max_points` cases they draw evenly spaced
  ones and not a random choice, which moved the user’s random numbers.

- Printing a Mondrian object shows the quantile of each group. It showed
  the pooled quantile, which no interval used.

- [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md)
  no longer warns when `quantiles` does not span `1 - alpha`. Coverage
  holds for any pair, and Romano et al. (2019) advise tuning them.

- `n_folds`, `bins`, `k_reg`, `max_points`, `plus`, `randomize`,
  `allow_empty` and `verbose` are checked.
  [`conformal_pvalue()`](https://charlescoverdale.github.io/predictset/reference/conformal_pvalue.md)
  stops when calibration scores are missing.

- Error messages no longer need a package that might not be installed:
  rlang, which cli uses to raise them, is now declared.

- Column names that are not plain R names, such as `"regionNorth East"`
  from [`model.matrix()`](https://rdrr.io/r/stats/model.matrix.html),
  work in formula models and in the default scale model.

- `ranger(y ~ ., data = d)` is accepted as a fitted model. Only
  `ranger(formula = y ~ ., ...)` was.

- [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md)
  returns `NA` when class labels are missing, as it does for intervals,
  with a warning that gives the number missing. It counted them as
  misses.
  [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md)
  does the same, and says how many rows it leaves out for want of a
  group.

- Missing predictions from a model, as
  [`loess()`](https://rdrr.io/r/stats/loess.html) gives outside its
  range, are an error in the regression methods. They were left out of
  the calibration scores, or gave `NA` bounds, without a message. So is
  a `predict_fun` that returns the wrong number of values.

- [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  with equal weights of any size gives the split conformal interval.
  Rounding could push the quantile one rank up: with 9 calibration
  points and weights of 1/3 it was infinite instead of 1.61.

- The rank of the conformal quantile no longer goes one too high through
  rounding: `alpha = 0.18` with 149 calibration points used the 124th
  score, not the 123rd.
  [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md)
  and
  [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md)
  use the same rule. Nothing changes at `alpha` 0.01, 0.05, 0.10 or
  0.20.

- [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  accepts a single test point with weight zero, and
  [`print()`](https://rdrr.io/r/base/print.html) gives the test weight,
  not too few calibration points, as the reason for an infinite
  interval.

- A factor response with an unused level works, and a predictor may be
  called `y`.

- [`predict()`](https://rdrr.io/r/stats/predict.html) always names its
  columns `pred`, `lower` and `upper`. A model that returns a one-column
  matrix changed them.

- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws a bar
  for empty prediction sets, and works on a
  [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  result with no finite interval yet.
  [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  names the steps with missing values.

- The help page for
  [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md),
  the README and the vignette give the CV+ guarantee of Barber et
  al. (2021), Theorem 4. It is slightly below the 1 - 2 alpha stated
  before: 0.718 rather than 0.80 with 100 observations, 10 folds and
  `alpha = 0.10`.

- `alpha`, `cal_fraction` and `gamma` of `NA`, and a negative `lambda`
  in
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md),
  are refused with a clear message.

- [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md)
  and
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  with `randomize = FALSE` hold every class when the quantile is at its
  highest, and warn that they do. Probabilities add up to 1 only up to
  rounding, so the last class was dropped from some sets by chance.
  **Results change** for models that tell the classes apart poorly:
  where every set should have been full, anything from 1% to all of them
  lacked a class, and more so with many classes. Probabilities that do
  not add up to 1 are now scaled so that they do. With the default
  `randomize = TRUE` and probabilities that add up to 1 the sets are the
  same as before.

- [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md),
  [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md),
  [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
  and
  [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  count an outcome that sits exactly on a bound as covered. Rounding
  could put it just outside. **Results change** a little where few
  outcomes are possible, such as prices or rates in tenths:
  [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md)
  was 0.1 to 0.4 points too low on average in simulations with 60 rows.

- [`coverage()`](https://charlescoverdale.github.io/predictset/reference/coverage.md)
  and
  [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md)
  stop when none of the true labels is a class of the model, and warn
  when some are not. Labels of 0 and 1 for a model with the classes “no”
  and “yes” gave a coverage of 0.

- [`predict()`](https://rdrr.io/r/stats/predict.html) takes a `seed` for
  [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md)
  and
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  objects. Their sets use random numbers, so two calls differed, and
  `seed` was an error.

- [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md)
  and
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md)
  warn when `groups` is missing for some rows. These rows are in no
  group’s quantile.

- A model fitted with `subset = 1:20`, `subset = d$age > 30` or anything
  else that goes with the rows of the original data is an error. It was
  refitted on those rows of the training half, which are unrelated. A
  rule on a column, such as `subset = age > 30`, works as before, and no
  longer gives a warning. The same goes for `weights = d$w`,
  `case.weights` and `offset`, which were paired with the wrong rows
  when the training half happened to have as many rows as `d`.

- The `quantiles` that
  [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md)
  records follow `alpha` when they are not given. They were 0.05 and
  0.95 whatever `alpha` was. The intervals do not use them.

- New data with no rows give an error that says so.

### Other changes

- [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  no longer clamps `alpha_t` to \[0.001, 0.999\] after each update.
  Gibbs and Candes (2021) get long-run coverage from the update
  telescoping, and the clamp broke that: every clamped step threw away
  misses the method still owed. When `alpha_t` falls to 0 or below the
  interval is now the whole real line, and when it reaches 1 or above it
  is empty (`lower = Inf`, `upper = -Inf`). On a series whose noise
  switches between sd 1 and sd 4 every 100 steps, miscoverage against a
  0.10 target was 0.107 at `gamma = 0.05` and 0.116 at `gamma = 0.1`; it
  is now 0.101 and 0.100. Results change wherever `alpha_t` would have
  left \[0.001, 0.999\].

- [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) list the class
  labels as values (`"a", "b" and "c"`) rather than as one quoted
  string.

- The README and the guide are rewritten, and every result in them now
  comes from running their code. The covariate shift example had shifted
  three predictors and weighted for one.

- Every paper cited in the help pages has a DOI or a link.

### Corrected claims about sources

- DESCRIPTION promised a finite-sample guarantee for every method.
  Adaptive conformal inference has a long-run one, the weighted method
  needs the true likelihood ratio, and the basic jackknife
  (`plus = FALSE`) has none (Barber et al. 2021, Theorem 2).

- The help for
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  said that a larger `lambda` can cost coverage. It cannot (Angelopoulos
  et al. 2021, Proposition 1).

- The help for
  [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  cited Equation 5 of Tibshirani et al. (2019). The method is Corollary
  1, and equation 10 of the arXiv version.

- The help for
  [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md)
  said that empty prediction sets are part of the method “by design” in
  Sadinle, Lei and Wasserman (2019). They treat empty sets as a flaw and
  give two ways to remove them.

- The README’s comparison with `probably`, `conformalInference` and
  MAPIE is redone from their current code. `conformalInference` has
  weighted prediction but not conformalized quantile regression, and
  MAPIE has no Mondrian or weighted method.

## predictset 0.4.0

CRAN release: 2026-09-08

This release corrects six defects that affected results, and changes two
defaults. The three headline defects are listed first; the weighted,
Mondrian and Jackknife+/CV+ fixes further down also change what you get
back. Anyone using
[`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md),
[`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md),
[`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md),
or passing a formula or fitted model as `model` should re-run their
analysis.

### Bug fixes

- [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  applied the online update with the operands reversed:
  `alpha_t + gamma * (err_t - alpha)` instead of
  `alpha_t + gamma * (alpha - err_t)` (Gibbs and Candes 2021, Eq. 2). A
  miscoverage event therefore narrowed the next interval instead of
  widening it, turning the intended negative feedback into positive
  feedback, and `alpha_t` ran away to a clip boundary.

- The `model` argument was discarded whenever it was a formula or a
  fitted model object, and a plain `lm(y ~ .)` was fitted in its place.
  `model = y ~ a` silently fitted every column of `x`;
  `lm(y ~ poly(v1, 3) + v2)` was refitted as `y ~ v1 + v2`; `ranger`
  hyperparameters were dropped. Formulas and fitted models are now
  honoured, refitted on each conformal split. Objects that cannot be
  refitted raise an error naming
  [`make_model()`](https://charlescoverdale.github.io/predictset/reference/make_model.md)
  instead of silently substituting a default.

- [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md)
  and
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  could return the full label set for every observation. The set builder
  included the class that *crossed* the threshold rather than inverting
  the calibrated score, and `randomize = TRUE` randomised the
  calibration scores but never the set construction. With oracle
  probabilities on a four-class problem, APS returned a mean set size of
  3.87 out of 4 at 99.8% coverage, averaged over 100 data sets; it now
  returns 2.77 at 89.8%.

- [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md),
  [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md),
  and [`predict()`](https://rdrr.io/r/stats/predict.html) clamped the
  interval bounds to the smallest and largest order statistics when the
  quantile index fell outside `1..n`. Barber et al. (2021) define those
  bounds as infinite, which occurs for fewer than 9 observations at
  `alpha = 0.10`. They now return `-Inf` / `Inf`, matching
  [`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md).

- [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  substituted the mean calibration weight for the test-point weight, so
  every test point received the same quantile. The new `weights_new`
  argument gives the exact procedure of Tibshirani et al. (2019), in
  which each test point receives its own quantile. Omitting it with
  non-uniform weights now warns.

- A fitted `glm` passed to any classification method failed with
  “missing columns for class levels”, because the internal probability
  matrix was unnamed.

- [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
  failed with “‘breaks’ are not unique” whenever predictions contained
  ties. Duplicate breaks are now collapsed, with a warning reporting the
  number of bins actually used.

- Conformal functions called
  [`set.seed()`](https://rdrr.io/r/base/Random.html) on the global
  random stream and left it altered. The `seed` argument now applies for
  the duration of the call only, and the user’s `.Random.seed` is
  restored on exit. Seeded calls remain reproducible.

- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) failed with
  “need finite ‘ylim’ values” on unbounded intervals. These are now
  drawn to the plot edge with a message.

- [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md)
  and
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md)
  silently substituted the pooled quantile for groups with fewer than
  three calibration points, voiding the group-conditional guarantee for
  exactly the groups that needed it. Such groups now receive an
  unbounded interval, with a warning naming the number of calibration
  points required.

- Data frames containing non-numeric columns produced the misleading
  error “must not contain NaN or Inf values”. They now name the
  offending columns and suggest
  [`stats::model.matrix()`](https://rdrr.io/r/stats/model.matrix.html).

### Changes in default behaviour

- [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md)
  and
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md)
  now default to `randomize = TRUE`, the method as published.
  Deterministic scoring (`randomize = FALSE`) remains available and now
  warns when the conformal quantile saturates at 1. Pass `seed` for
  reproducible randomised sets.

- Prediction sets are now the exact inversion of the calibrated score.
  New `allow_empty` argument on
  [`conformal_lac()`](https://charlescoverdale.github.io/predictset/reference/conformal_lac.md),
  [`conformal_aps()`](https://charlescoverdale.github.io/predictset/reference/conformal_aps.md),
  [`conformal_raps()`](https://charlescoverdale.github.io/predictset/reference/conformal_raps.md),
  `conformal_class_split()`, and
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md);
  the default `FALSE` keeps the previous behaviour of replacing an empty
  set with the most probable class.

### Other changes

- [`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md)’s
  `quantiles` argument previously had no effect. It is now validated,
  recorded on the returned object, and checked for consistency with
  `alpha`.

- [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md)
  and
  [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md)
  now validate that `x_new` has the same number of columns as `x`.

- Jackknife+ prediction makes one call to `predict_fun` per
  leave-one-out model rather than one per (model, test point) pair.

- `conformal_cv(x_new = NULL)` records `train_approximation = TRUE`, and
  [`print()`](https://rdrr.io/r/base/print.html) states that those
  intervals do not carry the CV+ guarantee.

- `inst/CITATION` now reports the installed version rather than a
  hardcoded one.

- `paper/`, `Makefile`, and `llms*.txt` are excluded from the source
  tarball, which removes an `R CMD check` WARNING about GNU extensions
  in `paper/slides/Makefile` and cuts the tarball from 4.2 MB.

- README and the accompanying paper: corrected the CRAN status,
  dependency count, and competitor versions, and softened the Mondrian
  and ACI exclusivity claims (see `conformalForecast` and
  `AdaptiveConformal`).

## predictset 0.3.2

- Fixed [`predict()`](https://rdrr.io/r/stats/predict.html) for LAC and
  Mondrian classification objects: `randomize` field now defaults to
  `FALSE` when not set by the fitting method.

## predictset 0.3.1

- Add DOI links for all DESCRIPTION references per CRAN reviewer
  feedback.

## predictset 0.3.0

CRAN release: 2026-03-19

### Documentation

- Documented Jackknife+ and CV+ theoretical coverage guarantee
  (1-2alpha) per Barber et al. (2021)
- Documented ACI asymptotic (not finite-sample) coverage guarantee per
  Gibbs and Candes (2021)
- Documented CQR dependence on quantile model quality
- Documented deterministic vs randomized APS variants
- Added coverage guarantee footnotes to README and vignette method
  tables

### Internal

- Added `graphics` and `grDevices` to DESCRIPTION Imports
- Added missing test dependencies to Suggests

## predictset 0.2.0

### New features

- [`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md)
  and
  [`conformal_mondrian_class()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian_class.md)
  for group-conditional (Mondrian) conformal prediction
- [`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)
  for weighted conformal prediction under covariate shift
- [`conformal_aci()`](https://charlescoverdale.github.io/predictset/reference/conformal_aci.md)
  for adaptive conformal inference (sequential prediction)
- [`conformal_pvalue()`](https://charlescoverdale.github.io/predictset/reference/conformal_pvalue.md)
  for conformal p-values
- [`conformal_compare()`](https://charlescoverdale.github.io/predictset/reference/conformal_compare.md)
  for benchmarking multiple methods side-by-side
- [`coverage_by_group()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_group.md)
  and
  [`coverage_by_bin()`](https://charlescoverdale.github.io/predictset/reference/coverage_by_bin.md)
  for conditional coverage diagnostics
- Progress bars via `verbose = TRUE` for
  [`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md)
  and
  [`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md)

### Improvements

- NA/NaN/Inf input validation with informative error messages
- Column dimension checks between training and test data
- Probability matrix column validation for classification methods
- Graceful handling of unseen factor levels in APS/RAPS/LAC scoring
- Negative scale model prediction warnings for normalized conformal

## predictset 0.1.0

- Initial release with split conformal, CV+, Jackknife+, CQR
  (regression) and split, APS, RAPS, LAC (classification)
