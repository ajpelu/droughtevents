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
#> # A tibble: 24 × 11
#>    event_id date_start date_end   date_peak  d_duration d_severity d_intensity
#>       <int> <date>     <date>     <date>          <int>      <dbl>       <dbl>
#>  1        4 1945-04-01 1946-03-01 1945-10-01         12      22.3        -1.86
#>  2        8 1949-04-01 1949-08-01 1949-05-01          5       7.14       -1.43
#>  3       12 1950-11-01 1951-01-01 1950-12-01          3       4.35       -1.45
#>  4       18 1965-06-01 1965-08-01 1965-06-01          3       4.09       -1.36
#>  5       20 1981-02-01 1981-03-01 1981-03-01          2       2.88       -1.44
#>  6       22 1981-10-01 1981-11-01 1981-11-01          2       3.09       -1.54
#>  7       24 1983-09-01 1983-10-01 1983-10-01          2       2.75       -1.38
#>  8       26 1992-03-01 1992-04-01 1992-04-01          2       2.79       -1.40
#>  9       28 1994-10-01 1995-12-01 1995-10-01         15      26.7        -1.78
#> 10       30 1998-12-01 1999-09-01 1999-09-01         10      16.5        -1.65
#> # ℹ 14 more rows
#> # ℹ 4 more variables: peak <dbl>, d_duration_dry <dbl>, d_severity_dry <dbl>,
#> #   n_pooled <int>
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
