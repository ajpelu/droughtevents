# Sensitivity of drought events to detection parameters

Runs
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
over all combinations of index time scale (`vname`), `threshold`,
`min_duration` and `max_gap`, and summarises the detected events for
each combination.

## Usage

``` r
drought_sensitivity(
  df,
  vname,
  threshold = c(-1, -1.28, -1.5),
  min_duration = c(1, 2, 3),
  max_gap = c(0, 1, 2),
  return_events = FALSE
)
```

## Arguments

- df:

  A `data.frame` or `tibble`, as in
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md).

- vname:

  Character vector with one or more index columns (e.g. different time
  scales: `c("spei6", "spei12", "spei24")`).

- threshold:

  Numeric vector of thresholds.

- min_duration:

  Integer vector of minimum durations (months).

- max_gap:

  Integer vector of maximum gaps for pooling (months).

- return_events:

  Logical. If `TRUE`, also return all events.

## Value

If `return_events = FALSE` (default), a tibble with one row per
combination and columns `vname`, `threshold`, `min_duration`, `max_gap`,
`n_events`, `total_months` (sum of `d_duration`), `total_months_dry`,
`mean_duration`, `max_duration`, `max_severity` and `date_max_severity`
(`date_start` of the most severe event). Combinations with no events
have `n_events = 0`, `total_months = 0` and `NA` in the other metrics.

If `return_events = TRUE`, a list with `summary` (the tibble above) and
`events` (the `drought_assessment` of every combination, with the
parameter columns added).

## See also

[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)

## Examples

``` r
data(spei_granada)
s <- drought_sensitivity(
  spei_granada,
  vname = c("spei6", "spei12", "spei24"),
  threshold = c(-1, -1.28, -1.5),
  min_duration = 2,
  max_gap = c(0, 2)
)
s
#> # A tibble: 18 × 11
#>    vname  threshold min_duration max_gap n_events total_months total_months_dry
#>    <chr>      <dbl>        <dbl>   <dbl>    <int>        <dbl>            <dbl>
#>  1 spei6      -1               2       0       47          210              210
#>  2 spei6      -1               2       2       41          250              223
#>  3 spei6      -1.28            2       0       32          140              140
#>  4 spei6      -1.28            2       2       30          168              151
#>  5 spei6      -1.5             2       0       16           70               70
#>  6 spei6      -1.5             2       2       18           83               77
#>  7 spei12     -1               2       0       29          233              233
#>  8 spei12     -1               2       2       24          250              237
#>  9 spei12     -1.28            2       0       23          162              162
#> 10 spei12     -1.28            2       2       20          175              166
#> 11 spei12     -1.5             2       0       11           82               82
#> 12 spei12     -1.5             2       2       10           87               83
#> 13 spei24     -1               2       0       17          239              239
#> 14 spei24     -1               2       2       14          249              241
#> 15 spei24     -1.28            2       0       16          178              178
#> 16 spei24     -1.28            2       2       14          190              182
#> 17 spei24     -1.5             2       0       11           87               87
#> 18 spei24     -1.5             2       2       10          102               93
#> # ℹ 4 more variables: mean_duration <dbl>, max_duration <dbl>,
#> #   max_severity <dbl>, date_max_severity <date>
```
