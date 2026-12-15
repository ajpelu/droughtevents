# Plot the robustness of drought events

Plots the output of
[`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md):
one bar per reference event, spanning its months, with height equal to
`robustness` and fill equal to `mean_jaccard`.

## Usage

``` r
plot_robustness(x, title = NULL)
```

## Arguments

- x:

  Output of
  [`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md).

- title:

  Optional plot title.

## Value

A `ggplot` object. It can be combined with
[`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md)
(e.g. with the patchwork package) to show the index and the robustness
of each event on the same time axis.

## See also

[`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)

## Examples

``` r
data(spei_granada)
r <- drought_robustness(spei_granada, vname = "spei12")
plot_robustness(r, title = "SPEI-12, Granada")

```
