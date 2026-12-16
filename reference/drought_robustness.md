# Robustness of drought events to detection parameters

**\[experimental\]**

For each drought event detected with a reference configuration, computes
how often an overlapping event is detected across alternative
combinations of `threshold`, `min_duration` and `max_gap`, for a single
index time scale.

## Usage

``` r
drought_robustness(
  df,
  vname,
  reference = list(threshold = -1.28, min_duration = 2, max_gap = 0),
  threshold = c(-1, -1.28, -1.5),
  min_duration = c(1, 2, 3),
  max_gap = c(0, 1, 2)
)
```

## Arguments

- df:

  A `data.frame` or `tibble`, as in
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md).

- vname:

  A single index column (one time scale).

- reference:

  A list with `threshold`, `min_duration` and `max_gap` defining the
  reference configuration.

- threshold, min_duration, max_gap:

  Vectors of alternative values, as in
  [`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md).
  The reference configuration is excluded if it is part of the grid.

## Value

The reference `drought_assessment` as a tibble, with four extra columns:
`n_configs` (alternative configurations), `n_detected`, `robustness`
(`n_detected / n_configs`) and `mean_jaccard` (mean Jaccard index over
the configurations where the event is detected; `NA` if never detected).

## Details

A reference event is detected in a configuration when at least one event
of that configuration shares at least one month with it. The Jaccard
index is the number of shared months divided by the number of months in
the union of the reference event and the overlapping events. Robustness
is not computed across time scales, because events at longer scales are
lagged by construction. Robustness is relative to the grid of
alternative configurations: short events are not detected by
configurations with a larger `min_duration` or a stricter `threshold`
than their peak, so their robustness is lower partly by construction.
Report the grid together with the results.

## See also

[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md),
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)

## Examples

``` r
data(spei_granada)
r <- drought_robustness(spei_granada, vname = "spei12")
r[, c("date_start", "date_end", "d_duration", "robustness", "mean_jaccard")]
#> # A tibble: 24 × 5
#>    date_start date_end   d_duration robustness mean_jaccard
#>    <date>     <date>          <int>      <dbl>        <dbl>
#>  1 1945-04-01 1946-03-01         12      1            0.922
#>  2 1949-04-01 1949-08-01          5      0.769        0.626
#>  3 1950-11-01 1951-01-01          3      0.846        0.472
#>  4 1965-06-01 1965-08-01          3      0.654        0.735
#>  5 1981-02-01 1981-03-01          2      0.654        0.465
#>  6 1981-10-01 1981-11-01          2      0.654        0.465
#>  7 1983-09-01 1983-10-01          2      0.538        0.582
#>  8 1992-03-01 1992-04-01          2      0.538        0.786
#>  9 1994-10-01 1995-12-01         15      1            0.858
#> 10 1998-12-01 1999-09-01         10      1            0.838
#> # ℹ 14 more rows
```
