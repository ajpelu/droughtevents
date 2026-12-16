# Sensitivity and robustness

``` r

library(droughtevents)
```

## Why it matters

The drought events detected by
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
depend on four choices:

- the time scale of the index
- the threshold
- the minimum duration
- the maximum gap for pooling (see the section *Choosing parameters* in
  [`vignette("droughtevents")`](https://ajpelu.github.io/droughtevents/articles/droughtevents.md)).

This article shows how much these choices change the results for
Granada, and how to identify the events that do not depend on them.

## Sensitivity of the whole series

[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md)
runs
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
for every combination of time scale, threshold, minimum duration and
maximum gap. With the default grid (thresholds -1, -1.28 and -1.5;
minimum duration 1 to 3 months; maximum gap 0 to 2 months) and three
time scales, this gives 81 configurations:

``` r

sens <- drought_sensitivity(spei_granada,
                            vname = c("spei3", "spei6", "spei12"))
head(sens)
#> # A tibble: 6 × 11
#>   vname threshold min_duration max_gap n_events total_months total_months_dry
#>   <chr>     <dbl>        <dbl>   <dbl>    <int>        <dbl>            <dbl>
#> 1 spei3        -1            1       0      105          256              256
#> 2 spei3        -1            1       1       89          272              256
#> 3 spei3        -1            1       2       83          284              256
#> 4 spei3        -1            2       0       63          214              214
#> 5 spei3        -1            2       1       63          246              230
#> 6 spei3        -1            2       2       60          261              233
#> # ℹ 4 more variables: mean_duration <dbl>, max_duration <dbl>,
#> #   max_severity <dbl>, date_max_severity <date>
```

``` r

plot_sensitivity(sens, metric = "n_events")
```

![](sensitivity-robustness_files/figure-html/sensitivity-plot-1.png)

The number of events decreases with longer time scales, stricter
thresholds and longer minimum durations. Long time scales are built from
overlapping windows, so they give fewer and longer events.

Pooling usually reduces the number of events, but not always. Because
pooling is applied before `min_duration`, two short runs that are
dropped on their own can form a valid pooled event:

``` r

s0 <- sens[sens$max_gap == 0, ]
s2 <- sens[sens$max_gap == 2, ]
m <- merge(s0, s2, by = c("vname", "threshold", "min_duration"),
           suffixes = c("_gap0", "_gap2"))
inc <- m[m$n_events_gap2 > m$n_events_gap0,
         c("vname", "threshold", "min_duration", "n_events_gap0", "n_events_gap2")]
knitr::kable(inc, row.names = FALSE)
```

| vname  | threshold | min_duration | n_events_gap0 | n_events_gap2 |
|:-------|----------:|-------------:|--------------:|--------------:|
| spei12 |     -1.50 |            3 |            11 |            12 |
| spei3  |     -1.00 |            3 |            40 |            44 |
| spei3  |     -1.50 |            3 |            10 |            12 |
| spei6  |     -1.00 |            3 |            33 |            36 |
| spei6  |     -1.28 |            3 |            21 |            24 |
| spei6  |     -1.50 |            3 |            14 |            16 |

This happens in 6 of 27 combinations, all with the strictest minimum
duration (`min_duration = 3`), where more short runs are dropped on
their own.

## The most severe event depends on the choices

The choices also change which event is identified as the most severe.
For the default minimum duration and no pooling:

``` r

s <- sens[sens$min_duration == 2 & sens$max_gap == 0,
          c("vname", "threshold", "n_events", "max_severity",
            "date_max_severity")]
knitr::kable(s, row.names = FALSE, digits = 2)
```

| vname  | threshold | n_events | max_severity | date_max_severity |
|:-------|----------:|---------:|-------------:|:------------------|
| spei3  |     -1.00 |       63 |        14.52 | 2011-12-01        |
| spei3  |     -1.28 |       46 |        12.34 | 2019-02-01        |
| spei3  |     -1.50 |       29 |         9.29 | 1995-01-01        |
| spei6  |     -1.00 |       52 |        19.88 | 2011-10-01        |
| spei6  |     -1.28 |       30 |        17.89 | 1945-03-01        |
| spei6  |     -1.50 |       19 |        16.42 | 1945-03-01        |
| spei12 |     -1.00 |       29 |        45.49 | 2020-07-01        |
| spei12 |     -1.28 |       24 |        27.84 | 2021-08-01        |
| spei12 |     -1.50 |       12 |        22.58 | 1994-12-01        |

Over all 81 configurations, the most severe event starts in 9 different
years:

``` r

table(format(sens$date_max_severity, "%Y"))
#> 
#> 1945 1994 1995 2011 2012 2019 2020 2021 2023 
#>   18    6    3   18    3    9    6    6   12
```

A statement such as “the most severe drought in the record” is therefore
only meaningful for a given time scale, and should be checked against
other thresholds. Severity values should not be compared across time
scales: severity is a sum over the event, and events at long time scales
are longer.

At SPEI-12, the most severe event belongs to the recent drought with
thresholds of -1 and -1.28, but it is the 1994–1995 drought with -1.5.
From July 2020 to December 2024, 53 of 54 months were below -1, but 27
of them were between -1.5 and -1. With a threshold of -1, the recent
drought forms 2 long events; with stricter thresholds it is split into
more and shorter events, and with -1.5 none of them is more severe than
the 1994–1995 drought. Because severity is a sum over the event, it
combines duration and intensity, and the threshold controls how a long
drought with short partial recoveries is divided.

Pooling recovers part of it: with a threshold of -1.5 and `max_gap = 2`,
the most severe event starts in March 2023 and belongs to the recent
drought, but gaps longer than two months still split the drought into
several events.

## Robustness of single events

[`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)
takes the events of a reference configuration (by default, threshold
-1.28, minimum duration 2 months and no pooling) and checks whether each
event is also detected with the other configurations of the grid. An
event is detected if it overlaps at least one month with an event of the
other configuration. `robustness` is the proportion of configurations
that detect it, and `mean_jaccard` measures how well the months of the
event match, on average, in the configurations that detect it.

``` r

rob <- drought_robustness(spei_granada, vname = "spei12")
knitr::kable(rob[, c("date_start", "date_end", "d_duration",
                     "robustness", "mean_jaccard")],
             row.names = FALSE, digits = 2)
```

| date_start | date_end   | d_duration | robustness | mean_jaccard |
|:-----------|:-----------|-----------:|-----------:|-------------:|
| 1945-04-01 | 1946-03-01 |         12 |       1.00 |         0.92 |
| 1949-04-01 | 1949-08-01 |          5 |       0.77 |         0.63 |
| 1950-11-01 | 1951-01-01 |          3 |       0.85 |         0.47 |
| 1965-06-01 | 1965-08-01 |          3 |       0.65 |         0.74 |
| 1981-02-01 | 1981-03-01 |          2 |       0.65 |         0.46 |
| 1981-10-01 | 1981-11-01 |          2 |       0.65 |         0.46 |
| 1983-09-01 | 1983-10-01 |          2 |       0.54 |         0.58 |
| 1992-03-01 | 1992-04-01 |          2 |       0.54 |         0.79 |
| 1994-10-01 | 1995-12-01 |         15 |       1.00 |         0.86 |
| 1998-12-01 | 1999-09-01 |         10 |       1.00 |         0.84 |
| 2000-02-01 | 2000-03-01 |          2 |       0.54 |         0.89 |
| 2005-05-01 | 2005-12-01 |          8 |       1.00 |         0.82 |
| 2012-01-01 | 2012-10-01 |         10 |       1.00 |         0.93 |
| 2014-04-01 | 2014-09-01 |          6 |       0.77 |         0.68 |
| 2015-11-01 | 2016-04-01 |          6 |       1.00 |         0.70 |
| 2016-09-01 | 2016-10-01 |          2 |       0.65 |         0.44 |
| 2017-05-01 | 2017-07-01 |          3 |       0.65 |         0.33 |
| 2017-09-01 | 2018-04-01 |          8 |       1.00 |         0.66 |
| 2019-05-01 | 2020-04-01 |         12 |       1.00 |         0.70 |
| 2020-12-01 | 2021-01-01 |          2 |       0.73 |         0.21 |
| 2021-03-01 | 2021-05-01 |          3 |       0.65 |         0.25 |
| 2021-08-01 | 2022-12-01 |         17 |       1.00 |         0.60 |
| 2023-03-01 | 2024-03-01 |         13 |       1.00 |         0.58 |
| 2024-05-01 | 2024-09-01 |          5 |       0.96 |         0.40 |

``` r

library(patchwork)
r_ref <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
p1 <- add_drought_events(plot_drought_ts(spei_granada, vname = "spei12"),
                         r_ref, type = "polygon")
p2 <- plot_robustness(rob)
p1 / p2 + plot_layout(heights = c(2, 1), guides = "collect") &
  ggplot2::scale_x_date(date_breaks = "10 years", date_labels = "%Y") &
  ggplot2::coord_cartesian(xlim = range(spei_granada$date))
```

![](sensitivity-robustness_files/figure-html/robustness-plot-1.png)

10 of 24 events are detected by all configurations; all of them last at
least 6 months. Two-month events have robustness between 0.54 and 0.73.
This is partly a property of the grid: a two-month event cannot be
detected with `min_duration = 3`, unless a less strict threshold or
pooling makes it longer. A low robustness of a short event means that it
depends on the minimum duration, not that it is not a drought. Duration
is not the only factor: the six-month event of 2014 has a robustness of
0.77 because only one month (May 2014, -1.53) is below -1.5, so it is
missed with that threshold when the minimum duration is two or three
months.

Robustness and `mean_jaccard` answer different questions. The events
from December 2020 onwards are detected by most configurations
(robustness 0.65–1), but their mean Jaccard is low (0.21–0.6): the other
configurations divide the 2020–2024 drought in a different way. The
drought itself is robust; its division into events is not.

## Practical recommendations

- **Choose the time scale from the process.** Choose it before looking
  at the events, from the response you study. If the relevant scale is
  not known, analyse several scales and report all of them.
- **Check sensitivity before interpreting counts or rankings.** Numbers
  of events, total drought months and the identity of the most severe
  event can change with the threshold and the minimum duration. Report
  the range across a reasonable grid, not a single value.
- **Interpret robust events with more confidence.** Events detected by
  most configurations do not depend on the parameter choice. For events
  with low robustness, check whether this is due to their short duration
  (see above) or to values close to the threshold.
- **Use `mean_jaccard` for event boundaries.** A robust event with a low
  Jaccard index exists in all configurations, but its start, end and
  division into events depend on the parameters. Be careful with
  statements about its duration.
- **Do not compare severity across time scales.**
- **Report the grid.** Robustness is relative to the grid of
  configurations: a wider grid gives lower values. Report the reference
  configuration and the grid together with the results.
