## **dRought****events** [![droughtevents website](reference/figures/logo.png)](https://ajpelu.github.io/droughtevents/)

## Overview

`droughtevents` provides tools to detect, summarize, and visualize
drought events from drought-related index time series (e.g., SPEI, SPI).
Given a time series and a threshold, the package identifies periods of
sustained below-threshold values, computes summary statistics for each
event (duration, intensity, severity, peak, and timing), and offers
`ggplot2`-based plotting functions to visualize the time series and
highlight the detected events.

## Installation

Install the released version from CRAN:

``` r

install.packages("droughtevents")
```

You can install the development version of `droughtevents` from
[GitHub](https://github.com/) with:

``` r

# install.packages("remotes")
remotes::install_github("ajpelu/droughtevents")
```

## Usage

``` r

library(droughtevents)
library(ggplot2)
```

### Detect drought events

[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
identifies drought events in a time series when a given index falls
below a specified threshold for at least `min_duration` consecutive
months (2 by default).

``` r

data(spei_granada)

result <- droughts(spei_granada, vname = "spei12", threshold = -1.28)

result$drought_assessment
#> # A tibble: 23 × 15
#>    index_events d_duration d_duration_dry n_pooled d_intensity d_severity
#>           <int>      <int>          <dbl>    <int>       <dbl>      <dbl>
#>  1            4         12             12        1       -1.88       22.5
#>  2            8          5              5        1       -1.42        7.1
#>  3           12          3              3        1       -1.43        4.3
#>  4           14          2              2        1       -1.35        2.7
#>  5           20          3              3        1       -1.37        4.1
#>  6           22          2              2        1       -1.45        2.9
#>  7           26          2              2        1       -1.55        3.1
#>  8           28          2              2        1       -1.35        2.7
#>  9           30          2              2        1       -1.4         2.8
#> 10           32         15             15        1       -1.79       26.9
#> # ℹ 13 more rows
#> # ℹ 9 more variables: d_severity_dry <dbl>, peak <dbl>, month_peak <dbl>,
#> #   minyear <dbl>, maxyear <dbl>, rangeDate <chr>, date_start <date>,
#> #   date_end <date>, date_peak <date>
```

The returned object is a named list with three elements:

- `data`: the original data, with drought flags and durations added.
- `drought_events`: only the rows that belong to a detected drought
  event.
- `drought_assessment`: one row per event, with its duration, intensity,
  severity, peak (lowest index value) and timing (`date_start`,
  `date_end`, `date_peak`).

### Plot the time series

[`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md)
draws the index as a bar plot, coloring positive (wet, *blue*) and
negative (dry, *red*) periods differently.

``` r

plot_drought_ts(spei_granada, vname = "spei12", title = "SPEI-12 Time Series")
```

![](reference/figures/README-plot-ts-1.png)

You can also aggregate by year:

``` r

plot_drought_ts(spei_granada, vname = "spei12", by_year = TRUE)
```

![](reference/figures/README-plot-ts-by-year-1.png)

### Highlight drought events on the plot

[`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
adds the detected events to a plot created with
[`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md),
as shaded bands or vertical lines, or both.

``` r

p <- plot_drought_ts(spei_granada, vname = "spei12", title = "SPEI-12 Time Series")

p |>
  add_drought_events(
    drought_assessment = result$drought_assessment,
    which_events = "top",
    metric = "severity",
    top_n = 5,
    type = "both",
    show_severity = FALSE
  )
```

![](reference/figures/README-plot-with-events-1.png)

## Data

The package ships with `spei_granada`, a monthly SPEI time series (6,
12, 24, and 48-month scales) for Granada, Spain, covering 1901-2024. See
[`?spei_granada`](https://ajpelu.github.io/droughtevents/reference/spei_granada.md)
for details and the data source.

## References

Vicente-Serrano, S.M., Beguería, S., López-Moreno, J.I. (2010). A
Multiscalar Drought Index Sensitive to Global Warming: The Standardized
Precipitation Evapotranspiration Index. *Journal of Climate*, 23(7),
1696-1718.
[10.1175/2009JCLI2909.1](https://doi.org/10.1175/2009JCLI2909.1)

## License

The package code is released under the MIT license. The example datasets
(`spei_granada`, `spei_pinus`) are derived from SPEIbase and are
distributed under the [Open Database License (ODbL)
v1.0](https://opendatacommons.org/licenses/odbl/1-0/).
