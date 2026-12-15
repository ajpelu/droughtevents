# Plot the sensitivity of drought events to detection parameters

Heatmap of a metric from
[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md):
`threshold` on the x axis, `min_duration` on the y axis, one panel per
index time scale (rows) and `max_gap` value (columns).

## Usage

``` r
plot_sensitivity(
  x,
  metric = c("n_events", "total_months", "total_months_dry", "mean_duration",
    "max_duration", "max_severity"),
  label = TRUE
)
```

## Arguments

- x:

  Output of
  [`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md):
  the summary tibble, or the list returned with `return_events = TRUE`.

- metric:

  Metric used for the fill colour. One of `"n_events"` (default),
  `"total_months"`, `"total_months_dry"`, `"mean_duration"`,
  `"max_duration"` or `"max_severity"`.

- label:

  Logical. If `TRUE` (default), print the value in each tile.

## Value

A `ggplot` object.

## See also

[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md)

## Examples

``` r
data(spei_granada)
s <- drought_sensitivity(spei_granada,
                         vname = c("spei6", "spei12", "spei24"),
                         max_gap = c(0, 2))
plot_sensitivity(s)

plot_sensitivity(s, metric = "max_duration")

```
