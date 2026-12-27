# Plot Method for ACI Objects

Creates a two-panel base R plot. The top panel shows prediction
intervals over time; the bottom panel shows the adaptive alpha trace.
Steps whose interval is the whole line or empty have nothing to draw,
and are counted in a message. The two panels fill the page, so the chart
cannot share one with others through `par(mfrow = )`.

## Usage

``` r
# S3 method for class 'predictset_aci'
plot(x, max_points = 500, ...)
```

## Arguments

- x:

  A `predictset_aci` object.

- max_points:

  Maximum number of points to display, evenly spaced. Default `500`.

- ...:

  Additional arguments for the top panel, passed to
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), such as
  `main` or `ylim`.

## Value

The input object, invisibly.

## Examples

``` r
set.seed(42)
n <- 100
y_true <- cumsum(rnorm(n, sd = 0.1)) + rnorm(n)
y_pred <- c(0, y_true[-n])

# \donttest{
result <- conformal_aci(y_pred, y_true, alpha = 0.10, gamma = 0.01)
plot(result)
#> Steps not drawn: 9 where the interval is the whole line.

# }
```
