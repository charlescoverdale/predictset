# Adaptive Conformal Inference

Implements basic Adaptive Conformal Inference (ACI) for sequential
prediction. The miscoverage level alpha is adjusted online based on
whether previous predictions covered the true values, maintaining
long-run coverage even under distribution shift.

## Usage

``` r
conformal_aci(y_pred, y_true, alpha = 0.1, gamma = 0.005)
```

## Arguments

- y_pred:

  A numeric vector of point predictions (sequential).

- y_true:

  A numeric vector of true values (sequential). Missing values are an
  error, because each step depends on whether the last was covered.

- alpha:

  Target miscoverage level. Default `0.10`.

- gamma:

  Learning rate for alpha adjustment. Default `0.005`. Larger values
  adapt faster but are less stable.

## Value

A list with components:

- lower:

  Numeric vector of lower bounds (`-Inf` for the whole line, `Inf` for
  an empty interval).

- upper:

  Numeric vector of upper bounds (`Inf` for the whole line, `-Inf` for
  an empty interval).

- covered:

  Logical vector indicating whether each interval covered the true
  value.

- alphas:

  Numeric vector of the adapted alpha values at each step. These can
  leave \\\[0, 1\]\\.

- coverage:

  Overall empirical coverage.

## Details

Each interval uses the residuals of every earlier step. Until there are
enough of them the interval is the whole line, for the first 9 steps at
`alpha = 0.10`. Those steps count as covered in `coverage`.

ACI provides asymptotic coverage guarantees under distribution drift,
not the finite-sample guarantees of split conformal prediction. The
long-run average coverage converges to \\1 - \alpha\\ as the sequence
length grows (Gibbs and Candes, 2021).

The miscoverage level is updated online as \\\alpha\_{t+1} = \alpha_t +
\gamma(\alpha - \mathrm{err}\_t)\\, where \\\mathrm{err}\_t\\ indicates
that \\Y_t\\ fell outside the interval. A miss lowers \\\alpha_t\\ and
so widens the next interval.

\\\alpha_t\\ is not clipped. When \\\alpha_t \le 0\\ the interval is the
whole real line, and when \\\alpha_t \ge 1\\ it is empty (returned as
`lower = Inf`, `upper = -Inf`). The coverage guarantee depends on this:
because the update telescopes, for any sequence of length \\T\\ the
miscoverage rate is within \\(\max(\alpha, 1 - \alpha) + \gamma) /
(\gamma T)\\ of \\\alpha\\ (Gibbs and Candes, 2021). Clipping
\\\alpha_t\\ to a fixed range discards misses and breaks this bound. At
the default \\\gamma\\ of 0.005 the bound says nothing useful for
sequences shorter than about 200 steps.

Results are sensitive to \\\gamma\\: too small and the method cannot
track a shift, too large and \\\alpha_t\\ becomes volatile. Gibbs and
Candes (2024) remove this tuning problem by aggregating over a set of
learning rates; that extension is not implemented here.

## References

Gibbs, I. and Candes, E. (2021). Adaptive conformal inference under
distribution shift. *Advances in Neural Information Processing Systems*,
34.
[doi:10.48550/arXiv.2106.00170](https://doi.org/10.48550/arXiv.2106.00170)

Gibbs, I. and Candes, E.J. (2024). Conformal inference for online
prediction with arbitrary distribution shifts. *Journal of Machine
Learning Research*, 25(162), 1-36.
<https://www.jmlr.org/papers/v25/22-1218.html>

## See also

Other regression methods:
[`conformal_cqr()`](https://charlescoverdale.github.io/predictset/reference/conformal_cqr.md),
[`conformal_cv()`](https://charlescoverdale.github.io/predictset/reference/conformal_cv.md),
[`conformal_jackknife()`](https://charlescoverdale.github.io/predictset/reference/conformal_jackknife.md),
[`conformal_mondrian()`](https://charlescoverdale.github.io/predictset/reference/conformal_mondrian.md),
[`conformal_split()`](https://charlescoverdale.github.io/predictset/reference/conformal_split.md),
[`conformal_weighted()`](https://charlescoverdale.github.io/predictset/reference/conformal_weighted.md)

## Examples

``` r
set.seed(42)
n <- 200
y_true <- cumsum(rnorm(n, sd = 0.1)) + rnorm(n)
y_pred <- c(0, y_true[-n])  # naive lag-1 prediction

result <- conformal_aci(y_pred, y_true, alpha = 0.10, gamma = 0.01)
print(result$coverage)
#> [1] 0.91
```
