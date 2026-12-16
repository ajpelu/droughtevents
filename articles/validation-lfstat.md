# Validation against lfstat

``` r

library(droughtevents)
library(lfstat)
```

This article compares the drought events detected by droughtevents with
those detected by the threshold level method in the lfstat package
(Laaha and Koffler 2026). lfstat was developed for streamflow, but its
event definition is the same: a run of time steps below a threshold,
with optional pooling of runs separated by short inter-event times
(Tallaksen et al. 1997; Fleig et al. 2006). The comparison checks that
both packages assign the same months to each event.

## Matching concepts

Both packages use the threshold level method. The table shows how their
arguments and outputs correspond.

| droughtevents | lfstat | Note |
|----|----|----|
| `threshold` | `threshold`, `varying = "constant"` | in [`find_droughts()`](https://rdrr.io/pkg/lfstat/man/find_droughts.html) |
| drought month: `x < threshold` | time step below the threshold | ties are unlikely with a continuous index |
| `max_gap` (months) | `tmin` in [`pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html) (days) | `tmin = 106` matches `max_gap = 2` (see below) |
| `min_duration` | none; events are filtered after pooling | same order in both packages |
| `date_start` | `start` |  |
| `d_duration` | `duration` | full span of a pooled event |
| `d_duration_dry` | `dbt` | months below the threshold only |
| `peak`, `date_peak` | `qmin`, `tqmin` |  |
| `d_severity` = `-sum(x)` | `volume` = deficit below the threshold | different quantities (see *Severity*) |

## Preparing the data

lfstat works on regular time series. SPEIbase dates are set to the
middle of each month, so the spacing between dates is not constant. With
these dates, lfstat can split an event in February. We therefore set all
dates to day 15 before the conversion to `xts`. We also remove the
missing values at the start of the series.

``` r

to_xts <- function(date, x) {
  xts::xts(x, order.by = as.Date(format(date, "%Y-%m-15")))
}

thr <- -1.28
d <- spei_granada[!is.na(spei_granada$spei12), ]
x <- to_xts(d$date, d$spei12)
head(x)
#>                [,1]
#> 1901-12-15 1.888535
#> 1902-01-15 1.542893
#> 1902-02-15 1.566386
#> 1902-03-15 1.115387
#> 1902-04-15 1.342659
#> 1902-05-15 1.254209
```

With monthly data, lfstat measures the inter-event time in days. A gap
of `g` months lasts about `30.4 * (g + 1) - 1` days, so `tmin = 106`
pools gaps of up to two months but not gaps of three months. This
matches `max_gap = 2`.

## Events without pooling

We first compare events without pooling, for SPEI-12 in Granada, with a
threshold of -1.28 and a minimum duration of two months. lfstat has no
minimum duration, so we remove shorter events after the summary.
`drop_minor = 0` keeps all events (by default, lfstat drops events with
a small deficit volume).

``` r

dr <- find_droughts(x, threshold = thr, varying = "constant",
                    interval = "month")
lf <- summary(dr, drop_minor = 0)
lf <- lf[lf$duration >= 2, ]

de <- droughts(d, vname = "spei12", threshold = thr,
               min_duration = 2)$drought_assessment
```

The two sets of events are joined by their start month. An event found
by only one package would appear with `NA` in the other columns.

``` r

a <- data.frame(
  start    = format(de$date_start, "%Y-%m"),
  end_de   = format(de$date_end, "%Y-%m"),
  dur_de   = de$d_duration,
  peak_de  = round(de$peak, 2)
)
b <- data.frame(
  start    = format(as.Date(lf$start), "%Y-%m"),
  end_lf   = format(as.Date(lf$end), "%Y-%m"),
  dur_lf   = as.numeric(lf$duration),
  peak_lf  = round(as.numeric(lf$qmin), 2)
)
cmp <- merge(a, b, by = "start", all = TRUE)
cmp$identical <- with(cmp, end_de == end_lf & dur_de == dur_lf &
                           peak_de == peak_lf)
knitr::kable(cmp)
```

| start   | end_de  | dur_de | peak_de | end_lf  | dur_lf | peak_lf | identical |
|:--------|:--------|-------:|--------:|:--------|-------:|--------:|:----------|
| 1945-04 | 1946-03 |     12 |   -2.27 | 1946-03 |     12 |   -2.27 | TRUE      |
| 1949-04 | 1949-08 |      5 |   -1.61 | 1949-08 |      5 |   -1.61 | TRUE      |
| 1950-11 | 1951-01 |      3 |   -1.53 | 1951-01 |      3 |   -1.53 | TRUE      |
| 1965-06 | 1965-08 |      3 |   -1.38 | 1965-08 |      3 |   -1.38 | TRUE      |
| 1981-02 | 1981-03 |      2 |   -1.56 | 1981-03 |      2 |   -1.56 | TRUE      |
| 1981-10 | 1981-11 |      2 |   -1.79 | 1981-11 |      2 |   -1.79 | TRUE      |
| 1983-09 | 1983-10 |      2 |   -1.45 | 1983-10 |      2 |   -1.45 | TRUE      |
| 1992-03 | 1992-04 |      2 |   -1.41 | 1992-04 |      2 |   -1.41 | TRUE      |
| 1994-10 | 1995-12 |     15 |   -2.16 | 1995-12 |     15 |   -2.16 | TRUE      |
| 1998-12 | 1999-09 |     10 |   -1.89 | 1999-09 |     10 |   -1.89 | TRUE      |
| 2000-02 | 2000-03 |      2 |   -1.56 | 2000-03 |      2 |   -1.56 | TRUE      |
| 2005-05 | 2005-12 |      8 |   -1.83 | 2005-12 |      8 |   -1.83 | TRUE      |
| 2012-01 | 2012-10 |     10 |   -2.19 | 2012-10 |     10 |   -2.19 | TRUE      |
| 2014-04 | 2014-09 |      6 |   -1.53 | 2014-09 |      6 |   -1.53 | TRUE      |
| 2015-11 | 2016-04 |      6 |   -1.93 | 2016-04 |      6 |   -1.93 | TRUE      |
| 2016-09 | 2016-10 |      2 |   -1.67 | 2016-10 |      2 |   -1.67 | TRUE      |
| 2017-05 | 2017-07 |      3 |   -1.38 | 2017-07 |      3 |   -1.38 | TRUE      |
| 2017-09 | 2018-04 |      8 |   -2.09 | 2018-04 |      8 |   -2.09 | TRUE      |
| 2019-05 | 2020-04 |     12 |   -2.02 | 2020-04 |     12 |   -2.02 | TRUE      |
| 2020-12 | 2021-01 |      2 |   -1.65 | 2021-01 |      2 |   -1.65 | TRUE      |
| 2021-03 | 2021-05 |      3 |   -1.41 | 2021-05 |      3 |   -1.41 | TRUE      |
| 2021-08 | 2022-12 |     17 |   -2.13 | 2022-12 |     17 |   -2.13 | TRUE      |
| 2023-03 | 2024-03 |     13 |   -2.43 | 2024-03 |     13 |   -2.43 | TRUE      |
| 2024-05 | 2024-09 |      5 |   -1.67 | 2024-09 |      5 |   -1.67 | TRUE      |

``` r

c(droughtevents = nrow(de), lfstat = nrow(lf),
  identical = sum(cmp$identical, na.rm = TRUE))
#> droughtevents        lfstat     identical 
#>            24            24            24
```

All 24 of 24 events have the same start, end, duration and peak in both
packages.

## Events with pooling

We now pool runs separated by up to two months (`max_gap = 2`) and
compare them with `pool_it(tmin = 106)`. Short events are removed after
pooling in both packages.

``` r

lf_pooled <- function(tmin) {
  s <- summary(pool_it(dr, tmin = tmin), drop_minor = 0)
  s[s$duration >= 2, ]
}
lfp <- lf_pooled(106)

dep <- droughts(d, vname = "spei12", threshold = thr,
                max_gap = 2)$drought_assessment

a <- data.frame(
  start    = format(dep$date_start, "%Y-%m"),
  dur_de   = dep$d_duration,
  dry_de   = dep$d_duration_dry,
  n_pooled = dep$n_pooled
)
b <- data.frame(
  start  = format(as.Date(lfp$start), "%Y-%m"),
  dur_lf = as.numeric(lfp$duration),
  dry_lf = as.numeric(lfp$dbt)
)
cmp_p <- merge(a, b, by = "start", all = TRUE)
cmp_p$identical <- with(cmp_p, dur_de == dur_lf & dry_de == dry_lf)
knitr::kable(cmp_p[cmp_p$n_pooled > 1 | is.na(cmp_p$n_pooled), ])
```

|     | start   | dur_de | dry_de | n_pooled | dur_lf | dry_lf | identical |
|:----|:--------|-------:|-------:|---------:|-------:|-------:|:----------|
| 2   | 1949-02 |      7 |      6 |        2 |      7 |      6 | TRUE      |
| 3   | 1950-09 |      5 |      4 |        2 |      5 |      4 | TRUE      |
| 12  | 2005-05 |     10 |      9 |        2 |     10 |      9 | TRUE      |
| 17  | 2017-05 |     12 |     11 |        2 |     12 |     11 | TRUE      |
| 19  | 2020-12 |     46 |     40 |        5 |     46 |     40 | TRUE      |

The table shows the pooled events (`n_pooled > 1`). For all events:

``` r

c(droughtevents = nrow(dep), lfstat = nrow(lfp),
  identical = sum(cmp_p$identical, na.rm = TRUE))
#> droughtevents        lfstat     identical 
#>            19            19            19
```

The choice of `tmin = 106` is not critical. Any value between about 93
days (the longest two-month gap) and about 120 days (the shortest
three-month gap) gives the same events:

``` r

sapply(c(95, 106, 115), function(t) {
  identical(as.numeric(lf_pooled(t)$duration), as.numeric(lfp$duration))
})
#> [1] TRUE TRUE TRUE
```

## Severity

The two packages measure severity in different ways. In droughtevents,
`d_severity` is `-sum(x)`, the accumulated index over the event. In
lfstat, `volume` is the deficit below the threshold,
`sum(threshold - x)`, converted to a volume. For an event without
pooling, every month is below the threshold, so the deficit can be
computed from droughtevents as `d_severity + d_duration * threshold`.

``` r

deficit <- de$d_severity + de$d_duration * thr
vol <- as.numeric(lf$volume[match(format(de$date_start, "%Y-%m"),
                                  format(as.Date(lf$start), "%Y-%m"))])
range(vol / deficit)
#> [1] 31 31
```

The ratio is the same for all events: lfstat multiplies the monthly
deficit by a constant factor of 31. The units printed by lfstat (m³ and
days) refer to daily streamflow and do not apply here. Since the ratio
is constant, both packages use the same months and the same index values
in each event.

## Other series

The same comparison is repeated for other series: SPEI-3, SPEI-6 and
SPEI-12 in Granada, and SPEI-12 at the three sites of `spei_pinus`.
Short time scales give many events of one or two months, which test the
edges of the event definition.

``` r

compare_series <- function(df, vname, max_gap = 0, tmin = NULL) {
  df <- df[!is.na(df[[vname]]), ]
  df <- df[order(df$date), ]

  dr <- find_droughts(to_xts(df$date, df[[vname]]), threshold = thr,
                      varying = "constant", interval = "month")
  if (max_gap > 0) dr <- pool_it(dr, tmin = tmin)
  lf <- summary(dr, drop_minor = 0)
  lf <- lf[lf$duration >= 2, ]

  de <- droughts(df, vname = vname, threshold = thr, min_duration = 2,
                 max_gap = max_gap)$drought_assessment

  a <- data.frame(start  = format(de$date_start, "%Y-%m"),
                  dur_de = de$d_duration, dry_de = de$d_duration_dry)
  b <- data.frame(start  = format(as.Date(lf$start), "%Y-%m"),
                  dur_lf = as.numeric(lf$duration),
                  dry_lf = as.numeric(lf$dbt))
  m <- merge(a, b, by = "start", all = TRUE)

  data.frame(droughtevents = nrow(de), lfstat = nrow(lf),
             identical = sum(m$dur_de == m$dur_lf & m$dry_de == m$dry_lf,
                             na.rm = TRUE))
}

series <- list(
  "Granada, SPEI-3"    = list(spei_granada, "spei3"),
  "Granada, SPEI-6"    = list(spei_granada, "spei6"),
  "Granada, SPEI-12"   = list(spei_granada, "spei12"),
  "Baza, SPEI-12"      = list(spei_pinus[spei_pinus$site == "baza", ], "spei12"),
  "Pfynwald, SPEI-12"  = list(spei_pinus[spei_pinus$site == "pfynwald", ], "spei12"),
  "Hyytiälä, SPEI-12"  = list(spei_pinus[spei_pinus$site == "hyytiala", ], "spei12")
)

res <- do.call(rbind, lapply(names(series), function(n) {
  s <- series[[n]]
  rbind(
    data.frame(series = n, pooling = "none",
               compare_series(s[[1]], s[[2]])),
    data.frame(series = n, pooling = "max_gap = 2 / tmin = 106",
               compare_series(s[[1]], s[[2]], max_gap = 2, tmin = 106))
  )
}))
knitr::kable(res)
```

| series            | pooling                  | droughtevents | lfstat | identical |
|:------------------|:-------------------------|--------------:|-------:|----------:|
| Granada, SPEI-3   | none                     |            46 |     46 |        46 |
| Granada, SPEI-3   | max_gap = 2 / tmin = 106 |            44 |     44 |        44 |
| Granada, SPEI-6   | none                     |            30 |     30 |        30 |
| Granada, SPEI-6   | max_gap = 2 / tmin = 106 |            30 |     30 |        30 |
| Granada, SPEI-12  | none                     |            24 |     24 |        24 |
| Granada, SPEI-12  | max_gap = 2 / tmin = 106 |            19 |     19 |        19 |
| Baza, SPEI-12     | none                     |            20 |     20 |        20 |
| Baza, SPEI-12     | max_gap = 2 / tmin = 106 |            16 |     16 |        16 |
| Pfynwald, SPEI-12 | none                     |            15 |     15 |        15 |
| Pfynwald, SPEI-12 | max_gap = 2 / tmin = 106 |            14 |     14 |        14 |
| Hyytiälä, SPEI-12 | none                     |            12 |     12 |        12 |
| Hyytiälä, SPEI-12 | max_gap = 2 / tmin = 106 |            10 |     10 |        10 |

Over all series, 280 of 280 events are identical in both packages.

This agreement shows that droughtevents implements the threshold level
method and the inter-event time criterion in the same way as lfstat. It
does not show that this event definition, or a given set of parameters,
is appropriate for a particular study. That question is addressed in the
article on sensitivity and robustness.

## References

Fleig, Anne K., Lena M. Tallaksen, Hege Hisdal, and Siegfried Demuth.
2006. “A Global Evaluation of Streamflow Drought Characteristics.”
*Hydrology and Earth System Sciences* 10 (4): 535–52.
<https://doi.org/10.5194/hess-10-535-2006>.

Laaha, Gregor, and Daniel Koffler. 2026. *Lfstat: Calculation of Low
Flow Statistics for Daily Stream Flow Data*.
<https://doi.org/10.32614/CRAN.package.lfstat>.

Tallaksen, Lena M., Henrik Madsen, and Bente Clausen. 1997. “On the
Definition and Modelling of Streamflow Drought Duration and Deficit
Volume.” *Hydrological Sciences Journal* 42 (1): 15–33.
<https://doi.org/10.1080/02626669709492003>.
