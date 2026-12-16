# Get started with droughtevents

``` r

library(droughtevents)
```

## What droughtevents does

droughtevents identifies and characterises drought events in monthly
time series of standardised drought indices such as the SPEI or the SPI.
It follows run theory (Yevjevich 1967): a drought event is a run of
consecutive months in which the index is below a threshold. Each event
is described by its duration, severity, intensity, peak and timing.

The package adds three tools to this classical approach:

- **Pooling** of dependent events separated by short non-drought periods
  (`max_gap` in
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)).
- **Sensitivity and robustness** of the detected events to the choice of
  threshold, minimum duration, pooling and index time scale
  ([`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md),
  [`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)).
- **Multi-scale timing**: onset and peak of events at a shorter time
  scale
  ([`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md)).

![Run theory. Months below the threshold (red) form drought runs. With
max_gap = 1, the two runs in 2000 are pooled into one event; its
duration includes the one-month gap. Event 2 is a separate two-month
event.](droughtevents_files/figure-html/concept-1.png)

Run theory. Months below the threshold (red) form drought runs. With
max_gap = 1, the two runs in 2000 are pooled into one event; its
duration includes the one-month gap. Event 2 is a separate two-month
event.

## The data

The package includes `spei_granada`, the monthly SPEI (Vicente-Serrano
et al. 2010) for the 0.5° grid cell that contains Granada (SE Spain),
from SPEIbase v2.11 (Beguería et al. 2014), at six time scales (1 to 48
months):

``` r

data(spei_granada)
head(spei_granada)
#> # A tibble: 6 × 7
#>   date         spei1  spei3 spei6 spei12 spei24 spei48
#>   <date>       <dbl>  <dbl> <dbl>  <dbl>  <dbl>  <dbl>
#> 1 1901-06-16 -0.807   0.239 1.51      NA     NA     NA
#> 2 1901-07-16 -0.0685 -0.112 1.37      NA     NA     NA
#> 3 1901-08-16  0.937  -0.378 1.21      NA     NA     NA
#> 4 1901-09-16  1.35    1.19  0.731     NA     NA     NA
#> 5 1901-10-16  0.607   1.22  0.832     NA     NA     NA
#> 6 1901-11-16  1.41    1.64  1.25      NA     NA     NA
```

The time scale is the number of months over which the climatic water
balance is accumulated. Long scales need that many months of prior data,
so they start with `NA`. See [Choosing parameters](#choosing-parameters)
for how to choose the scale.

The SPEI is standardised: values are approximately standard normal, with
mean 0 and standard deviation 1. A threshold of -1.28 corresponds
approximately to the 10th percentile (see [Choosing
parameters](#choosing-parameters)).

A second dataset, `spei_pinus`, contains the SPEI at 1, 3, 6 and 12
months (1950-2024) for three *Pinus sylvestris* sites along a
latitudinal gradient (Sierra de Baza, Spain; Pfynwald, Switzerland;
Hyytiälä, Finland). It is used in the article on analysing several
sites.

``` r

data(spei_pinus)
head(spei_pinus)
#> # A tibble: 6 × 8
#>   site    lat   lon date         spei1    spei3  spei6 spei12
#>   <fct> <dbl> <dbl> <date>       <dbl>    <dbl>  <dbl>  <dbl>
#> 1 baza   37.2 -2.75 1950-01-16  0.244  -0.00196  0.457  0.524
#> 2 baza   37.2 -2.75 1950-02-15 -1.13   -0.255   -0.182  0.179
#> 3 baza   37.2 -2.75 1950-03-16 -1.30   -1.30    -1.59  -0.100
#> 4 baza   37.2 -2.75 1950-04-16 -1.16   -1.76    -1.34  -0.774
#> 5 baza   37.2 -2.75 1950-05-16  0.0945 -1.24    -1.12  -0.837
#> 6 baza   37.2 -2.75 1950-06-16 -1.48   -1.25    -1.61  -1.06
```

``` r

plot_drought_ts(spei_granada, vname = "spei12",
                title = "SPEI-12, Granada")
```

![](droughtevents_files/figure-html/data-plot-1.png)

## Detecting drought events

[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
detects drought events in one index column. The main arguments are the
`threshold` and the minimum duration of an event in months
(`min_duration`, default 2):

``` r

r <- droughts(spei_granada, vname = "spei12", threshold = -1.28,
              min_duration = 2)
r
#> Drought Assessment Summary:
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

The result is a list with three elements:

- `data`: the input series with helper columns (drought flag, run and
  event identifiers).
- `drought_events`: the months that belong to drought events.
- `drought_assessment`: one row per event with its metrics.

``` r

ev <- r$drought_assessment
ev[, c("date_start", "date_end", "d_duration", "d_severity",
       "d_intensity", "peak", "date_peak")]
#> # A tibble: 24 × 7
#>    date_start date_end   d_duration d_severity d_intensity  peak date_peak 
#>    <date>     <date>          <int>      <dbl>       <dbl> <dbl> <date>    
#>  1 1945-04-01 1946-03-01         12      22.3        -1.86 -2.27 1945-10-01
#>  2 1949-04-01 1949-08-01          5       7.14       -1.43 -1.61 1949-05-01
#>  3 1950-11-01 1951-01-01          3       4.35       -1.45 -1.53 1950-12-01
#>  4 1965-06-01 1965-08-01          3       4.09       -1.36 -1.38 1965-06-01
#>  5 1981-02-01 1981-03-01          2       2.88       -1.44 -1.56 1981-03-01
#>  6 1981-10-01 1981-11-01          2       3.09       -1.54 -1.79 1981-11-01
#>  7 1983-09-01 1983-10-01          2       2.75       -1.38 -1.45 1983-10-01
#>  8 1992-03-01 1992-04-01          2       2.79       -1.40 -1.41 1992-04-01
#>  9 1994-10-01 1995-12-01         15      26.7        -1.78 -2.16 1995-10-01
#> 10 1998-12-01 1999-09-01         10      16.5        -1.65 -1.89 1999-09-01
#> # ℹ 14 more rows
```

| Column | Meaning |
|----|----|
| `date_start`, `date_end` | First and last month of the event |
| `d_duration` | Duration (months) |
| `d_severity` | Severity: `-sum(x)` over the event (positive; larger is more severe) |
| `d_intensity` | Intensity: mean index value over the event (usually negative; can be above the threshold for pooled events) |
| `peak`, `date_peak` | Lowest index value and the month in which it occurs |
| `d_duration_dry`, `d_severity_dry`, `n_pooled` | Used with pooling (see below) |

Some rules that matter when interpreting the results:

- A month is a drought month when the index is strictly below the
  threshold (`x < threshold`).
- A missing value ends an event; gaps are not interpolated.
- Events at the start or end of the series are kept, although they may
  be truncated.
- If the minimum value occurs in more than one month, `date_peak` is the
  first of them.

For example, the longest events in Granada are:

``` r

head(ev[order(-ev$d_duration), c("date_start", "date_end", "d_duration",
                                 "d_severity")], 3)
#> # A tibble: 3 × 4
#>   date_start date_end   d_duration d_severity
#>   <date>     <date>          <int>      <dbl>
#> 1 2021-08-01 2022-12-01         17       27.8
#> 2 1994-10-01 1995-12-01         15       26.7
#> 3 2023-03-01 2024-03-01         13       24.3
```

## Visualising events

[`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md)
draws the index as monthly bars, and
[`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
marks the drought events on that plot. You can show all events or only
the `top_n` events ranked by a metric (`"duration"`, `"severity"`,
`"intensity"` or `"peak"`), and draw them as lines, shaded bands
(`"polygon"`) or both:

``` r

p <- plot_drought_ts(spei_granada, vname = "spei12",
                     title = "SPEI-12, Granada")
add_drought_events(p, ev, which_events = "top", metric = "severity",
                   top_n = 5, type = "polygon")
```

![](droughtevents_files/figure-html/plot-events-1.png)

Bands cover whole months, from the first day of `date_start` to the last
day of `date_end`, and are drawn under the bars. A point marks the month
of the peak. See
[`?add_drought_events`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
for the styling options.

For long series, annual means can be easier to read:

``` r

plot_drought_ts(spei_granada, vname = "spei12", by_year = TRUE,
                title = "SPEI-12, Granada (annual mean)")
```

![](droughtevents_files/figure-html/plot-year-1.png)

## Pooling dependent events

Two drought runs separated by one or two months just above the threshold
may be parts of the same drought. `max_gap` pools runs separated by up
to `max_gap` non-drought months \[inter-event time criterion; Tallaksen
et al. (1997); Fleig et al. (2006)\]. The default, `max_gap = 0`, does
not pool.

``` r

r2 <- droughts(spei_granada, vname = "spei12", threshold = -1.28,
               max_gap = 2)
nrow(r$drought_assessment)
#> [1] 24
nrow(r2$drought_assessment)
#> [1] 19

ev2 <- r2$drought_assessment
ev2[ev2$n_pooled > 1, c("date_start", "date_end", "d_duration",
                        "d_duration_dry", "n_pooled", "d_severity",
                        "d_severity_dry")]
#> # A tibble: 5 × 7
#>   date_start date_end   d_duration d_duration_dry n_pooled d_severity
#>   <date>     <date>          <int>          <dbl>    <int>      <dbl>
#> 1 1949-02-01 1949-08-01          7              6        2       9.73
#> 2 1950-09-01 1951-01-01          5              4        2       7.09
#> 3 2005-05-01 2006-02-01         10              9        2      15.8 
#> 4 2017-05-01 2018-04-01         12             11        2      18.9 
#> 5 2020-12-01 2024-09-01         46             40        5      74.0 
#> # ℹ 1 more variable: d_severity_dry <dbl>
```

For a pooled event, `d_duration`, `d_severity`, `d_intensity` and `peak`
are computed over the whole event, including the months of the gap.
`d_duration_dry` and `d_severity_dry` use only the months below the
threshold, and `n_pooled` is the number of runs that were pooled.

In Granada, pooling with `max_gap = 2` merges 5 runs between 2020 and
2024 into a single 46-month event (40 months below the threshold).

Three consequences of pooling:

- Positive values in the gap reduce `d_severity`, and `d_intensity` of a
  pooled event can be above the threshold.
- Pooling is applied before `min_duration`. Two short runs that are
  dropped on their own may form a valid pooled event, so pooling can
  *increase* the number of events.
- Pooled events have been validated against
  [`lfstat::pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html).
  Note that `lfstat` expresses the inter-event time in days.

## Choosing parameters

[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
does not decide what a drought is. The result depends on four choices:
the time scale of the index, the threshold, `min_duration` and
`max_gap`. There is no single correct value for any of them. Each choice
should follow from the process you study, and it should be reported.

### Time scale

The time scale sets which part of the water balance the index describes.
Short scales (1-3 months) follow soil moisture and short dry spells.
Longer scales (6-12 months or more) follow slower components such as
streamflow, reservoirs or groundwater. For ecological responses, the
scale with the strongest link to growth or activity differs among biomes
and species (Vicente-Serrano et al. 2013). Choose the scale for the
response you study, or test several.

Two points matter when you compare scales:

- Long scales are built from overlapping windows. Values in neighbouring
  months are strongly autocorrelated, so long-scale series give fewer
  and longer events.
- Severity is a sum of index values. It grows with duration, so severity
  values from different scales are not directly comparable.

### Threshold

SPEI and SPI are transformed to a standard normal distribution. Under
this assumption, -1.0, -1.28 and -1.5 match the 16th, 10th and 7th
percentiles. In practice the empirical frequency can differ, because the
index depends on the fitted distribution and on the reference period. If
a percentile-based definition is important for your study, check the
empirical proportion of months below the threshold in your own series.

### Minimum duration

With monthly data, a one-month event can be caused by a single anomalous
month. The default `min_duration = 2` removes these isolated months.
Larger values keep only persistent events. Remember that pooling happens
before this filter (see the previous section).

### Pooling

`max_gap` joins dry runs separated by short wet spells. Use it when
short recoveries are not relevant for your response (for example, if one
wet month is not enough for trees to recover). Keep `max_gap = 0` when
you need every interruption.

### Check how much the choices matter

[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md)
runs
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
for every combination of parameters and returns one summary row per
combination:

``` r

sens <- drought_sensitivity(spei_granada, vname = "spei12")
plot_sensitivity(sens, metric = "n_events")
```

![](droughtevents_files/figure-html/sensitivity-1.png)

[`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)
works at the level of single events. For each event of a reference
configuration, it gives the proportion of alternative configurations
that also detect it:

``` r

rob <- drought_robustness(spei_granada, vname = "spei12")
plot_robustness(rob)
```

![](droughtevents_files/figure-html/robustness-1.png)

Events with high robustness do not depend on the parameter choice.
Events with low robustness should be interpreted with care. The article
[Sensitivity and
robustness](https://ajpelu.github.io/droughtevents/articles/sensitivity-robustness.html)
gives more detail.

### What to report

To make an analysis reproducible, report at least: the index and its
source, the time scale, the reference period of the index, the
threshold, `min_duration`, `max_gap`, and the package version.

## Next steps

The articles on the package website cover more specific uses:

- [*Sensitivity and
  robustness*](https://ajpelu.github.io/droughtevents/articles/sensitivity-robustness.html):
  how to choose and justify the parameters, with
  [`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md),
  [`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md),
  [`plot_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/plot_sensitivity.md)
  and
  [`plot_robustness()`](https://ajpelu.github.io/droughtevents/reference/plot_robustness.md).
- [*Multi-scale
  timing*](https://ajpelu.github.io/droughtevents/articles/multiscale-timing.html):
  how to relate events at a long time scale to the onset and peak of
  drought at a short time scale, with
  [`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md).
- [*Several
  sites*](https://ajpelu.github.io/droughtevents/articles/several-sites.html):
  how to analyse several sites with `spei_pinus`, and what can be
  compared between them.
- [*Validation against
  lfstat*](https://ajpelu.github.io/droughtevents/articles/validation-lfstat.html):
  a comparison of
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  with
  [`lfstat::find_droughts()`](https://rdrr.io/pkg/lfstat/man/find_droughts.html)
  and
  [`lfstat::pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html).

## References

Beguería, Santiago, Sergio M. Vicente-Serrano, Fergus Reig, and Borja
Latorre. 2014. “Standardized Precipitation Evapotranspiration Index
(SPEI) Revisited: Parameter Fitting, Evapotranspiration Models, Tools,
Datasets and Drought Monitoring.” *International Journal of Climatology*
34 (10): 3001–23. <https://doi.org/10.1002/joc.3887>.

Fleig, Anne K., Lena M. Tallaksen, Hege Hisdal, and Siegfried Demuth.
2006. “A Global Evaluation of Streamflow Drought Characteristics.”
*Hydrology and Earth System Sciences* 10 (4): 535–52.
<https://doi.org/10.5194/hess-10-535-2006>.

Tallaksen, Lena M., Henrik Madsen, and Bente Clausen. 1997. “On the
Definition and Modelling of Streamflow Drought Duration and Deficit
Volume.” *Hydrological Sciences Journal* 42 (1): 15–33.
<https://doi.org/10.1080/02626669709492003>.

Vicente-Serrano, Sergio M., Santiago Beguería, and Juan I. López-Moreno.
2010. “A Multiscalar Drought Index Sensitive to Global Warming: The
Standardized Precipitation Evapotranspiration Index.” *Journal of
Climate* 23 (7): 1696–718. <https://doi.org/10.1175/2009JCLI2909.1>.

Vicente-Serrano, Sergio M., Célia Gouveia, Jesús Julio Camarero, et al.
2013. “Response of Vegetation to Drought Time-Scales Across Global Land
Biomes.” *Proceedings of the National Academy of Sciences* 110 (1):
52–57. <https://doi.org/10.1073/pnas.1207068110>.

Yevjevich, Vujica. 1967. *An Objective Approach to Definitions and
Investigations of Continental Hydrologic Droughts*. Hydrology Papers No.
23. Colorado State University.
