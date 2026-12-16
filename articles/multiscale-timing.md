# Multi-scale timing

``` r

library(droughtevents)
library(ggplot2)
```

## Why it matters

Standardised indices at long time scales, such as SPEI-12, accumulate
the climatic water balance over many months. Events detected with them
therefore start and peak later than the deficit that causes them. Short
time scales respond faster (Vicente-Serrano et al. 2013). The lag
between the two scales shows how long a deficit takes to reach the long
time scale, and whether an event starts from normal conditions or
re-intensifies an earlier drought.

## How `drought_timing()` works

For each event detected at the long time scale (`vname`),
[`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md)
looks for drought runs at the short time scale (`vname_short`):

- **Onset.** `onset_short` is the start of the first short-scale run in
  a window of `lookback` months before `date_start`. Runs that started
  during the previous event are not used.
- **Onset type.** `"new"` if a short-scale run starts in the window,
  `"continued"` if a run from the previous event is still active, and
  `"none"` if there is no short-scale run.
- **Peak.** `peak_short` is the lowest short-scale value between
  `onset_short` and the peak of the event (`date_peak`).
- **Lags.** `lag_onset` and `lag_peak` are in months. They are positive
  when the short time scale leads.
- **Gap.** `gap_previous` is the number of months since the end of the
  previous event. If it is shorter than `lookback`, the search window is
  cut by the previous event.

## Granada: SPEI-12 events and the SPEI-3 signal

``` r

tm <- drought_timing(spei_granada, vname = "spei12", vname_short = "spei3")
knitr::kable(tm[, c("date_start", "date_peak", "gap_previous", "onset_type",
                    "onset_short", "lag_onset", "peak_short", "lag_peak")])
```

| date_start | date_peak | gap_previous | onset_type | onset_short | lag_onset | peak_short | lag_peak |
|:---|:---|---:|:---|:---|---:|:---|---:|
| 1945-04-01 | 1945-10-01 | NA | new | 1945-02-01 | 2 | 1945-04-01 | 6 |
| 1949-04-01 | 1949-05-01 | 36 | new | 1948-08-01 | 8 | 1948-11-01 | 6 |
| 1950-11-01 | 1950-12-01 | 14 | new | 1950-04-01 | 7 | 1950-04-01 | 8 |
| 1965-06-01 | 1965-06-01 | 172 | new | 1964-10-01 | 8 | 1965-06-01 | 0 |
| 1981-02-01 | 1981-03-01 | 185 | new | 1981-01-01 | 1 | 1981-02-01 | 1 |
| 1981-10-01 | 1981-11-01 | 6 | new | 1981-11-01 | -1 | 1981-11-01 | 0 |
| 1983-09-01 | 1983-10-01 | 21 | new | 1983-02-01 | 7 | 1983-03-01 | 7 |
| 1992-03-01 | 1992-04-01 | 100 | new | 1991-06-01 | 9 | 1991-06-01 | 10 |
| 1994-10-01 | 1995-10-01 | 29 | new | 1994-05-01 | 5 | 1995-05-01 | 5 |
| 1998-12-01 | 1999-09-01 | 35 | new | 1998-11-01 | 1 | 1998-12-01 | 9 |
| 2000-02-01 | 2000-03-01 | 4 | new | 2000-02-01 | 0 | 2000-03-01 | 0 |
| 2005-05-01 | 2005-12-01 | 61 | new | 2005-01-01 | 4 | 2005-06-01 | 6 |
| 2012-01-01 | 2012-08-01 | 72 | new | 2011-09-01 | 4 | 2012-02-01 | 6 |
| 2014-04-01 | 2014-05-01 | 17 | new | 2013-11-01 | 5 | 2014-05-01 | 0 |
| 2015-11-01 | 2016-03-01 | 13 | new | 2015-06-01 | 5 | 2015-07-01 | 8 |
| 2016-09-01 | 2016-10-01 | 4 | new | 2016-08-01 | 1 | 2016-09-01 | 1 |
| 2017-05-01 | 2017-06-01 | 6 | new | 2017-06-01 | -1 | 2017-06-01 | 0 |
| 2017-09-01 | 2017-12-01 | 1 | continued | NA | NA | NA | NA |
| 2019-05-01 | 2019-11-01 | 12 | new | 2019-02-01 | 3 | 2019-02-01 | 9 |
| 2020-12-01 | 2020-12-01 | 7 | new | 2020-07-01 | 5 | 2020-08-01 | 4 |
| 2021-03-01 | 2021-04-01 | 1 | none | NA | NA | NA | NA |
| 2021-08-01 | 2022-02-01 | 2 | new | 2021-08-01 | 0 | 2022-02-01 | 0 |
| 2023-03-01 | 2024-01-01 | 2 | new | 2023-03-01 | 0 | 2023-04-01 | 9 |
| 2024-05-01 | 2024-09-01 | 1 | new | 2024-06-01 | -1 | 2024-06-01 | 3 |

Of 24 events, 22 have a new onset at SPEI-3. In 1 the short-scale run
continues from the previous event, and in 1 there is no short-scale
signal.

``` r

d  <- spei_granada[spei_granada$date >= as.Date("1990-01-01"), ]
ev <- tm[tm$date_start >= as.Date("1990-01-01"), ]
ggplot(d, aes(x = date)) +
  geom_rect(data = ev, aes(xmin = date_start, xmax = date_end + 30,
                           ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey85") +
  geom_hline(yintercept = -1.28, linetype = 2) +
  geom_line(aes(y = spei3, colour = "SPEI-3")) +
  geom_line(aes(y = spei12, colour = "SPEI-12")) +
  geom_point(data = ev[ev$onset_type == "new", ],
             aes(x = onset_short, y = -1.28),
             inherit.aes = FALSE, shape = 25, fill = "black", size = 2) +
  scale_colour_manual(values = c("SPEI-3" = "#E69F00",
                                 "SPEI-12" = "#0072B2"), name = NULL) +
  labs(x = NULL, y = "SPEI") +
  theme_minimal() +
  theme(legend.position = "top")
```

![SPEI-3 and SPEI-12 in Granada since 1990. Grey bands are SPEI-12
events; triangles mark the onset of each event at SPEI-3. Events with a
continued onset or without a short-scale signal have no
triangle.](multiscale-timing_files/figure-html/timing-plot-1.png)

SPEI-3 and SPEI-12 in Granada since 1990. Grey bands are SPEI-12 events;
triangles mark the onset of each event at SPEI-3. Events with a
continued onset or without a short-scale signal have no triangle.

## Interpreting the lags

The lags depend on whether the previous event is close. We call an event
*isolated* when `gap_previous` is at least `lookback`, so that the
search window is not cut by the previous event.

- **Isolated events** (14) are preceded by a short-scale deficit:
  `lag_onset` ranges from 1 to 9 months (median 5).
- **Follow-up events** (8) start shortly after a previous event. 7 of
  them have a lag between -1 and 1 month. The long time scale still
  carries the earlier deficit and crosses the threshold again with the
  first new short-term deficit.
- **Continued onset.** The event of September 2017 has no new
  short-scale run: SPEI-3 stayed below the threshold from the previous
  event. The long time scale splits into two events a dry period that
  the short time scale sees as one.
- **No short-scale signal.** The event of March 2021 has no SPEI-3 run
  between the end of the previous event and its own end. It is carried
  by the 12-month accumulation window, which still includes the dry
  months of the previous event.

`lag_peak` should be read with care. The short-scale peak is searched
only up to the long-scale peak, so `lag_peak = 0` includes cases where
the short time scale keeps falling after the long-scale peak.

## How sensitive are the lags?

The onset is the first short-scale run in the search window, so the lags
depend on `lookback` and on the short-scale threshold:

``` r

grid <- expand.grid(lookback = c(6, 12, 18),
                    threshold_short = c(-1, -1.28, -1.5))
res <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  t <- drought_timing(spei_granada, vname = "spei12", vname_short = "spei3",
                      lookback = grid$lookback[i],
                      threshold_short = grid$threshold_short[i])
  iso <- t$onset_type == "new" &
    (is.na(t$gap_previous) | t$gap_previous >= grid$lookback[i])
  fol <- t$onset_type == "new" & !iso
  data.frame(grid[i, ],
             new = sum(t$onset_type == "new"),
             continued = sum(t$onset_type == "continued"),
             none = sum(t$onset_type == "none"),
             isolated = sum(iso),
             median_isolated = median(t$lag_onset[iso]),
             median_follow = median(t$lag_onset[fol]))
}))
knitr::kable(res, row.names = FALSE)
```

| lookback | threshold_short | new | continued | none | isolated | median_isolated | median_follow |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | -1.00 | 22 | 1 | 1 | 17 | 5.0 | 1.0 |
| 12 | -1.00 | 22 | 1 | 1 | 14 | 7.5 | 0.5 |
| 18 | -1.00 | 22 | 1 | 1 | 10 | 8.0 | 1.0 |
| 6 | -1.28 | 21 | 1 | 2 | 16 | 3.5 | 0.0 |
| 12 | -1.28 | 22 | 1 | 1 | 14 | 5.0 | 0.0 |
| 18 | -1.28 | 22 | 1 | 1 | 10 | 6.0 | 0.5 |
| 6 | -1.50 | 20 | 1 | 3 | 15 | 0.0 | 0.0 |
| 12 | -1.50 | 22 | 1 | 1 | 14 | 4.0 | -0.5 |
| 18 | -1.50 | 22 | 1 | 1 | 10 | 6.0 | 0.0 |

``` r


ok <- res$lookback <= 12 & res$threshold_short == -1.28
```

The classification of onsets hardly changes, and follow-up events have a
median lag between -0.5 and 1 months in all configurations. The lag of
isolated events is less stable. With the same threshold at both scales
and `lookback` up to 12 months, its median ranges from 3.5 to 5 months;
over the whole grid, from 0 to 8 months.

A `lookback` longer than the long time scale has no physical meaning:
SPEI-12 accumulates the previous 12 months, so an older short-scale
deficit cannot contribute to the event. The rows with `lookback = 18`
are shown only to illustrate the effect of the window.

## Practical recommendations

- **Keep `lookback` within the long time scale.** For SPEI-12, use at
  most 12 months.
- **Use similar thresholds at both scales.** A stricter short-scale
  threshold can give negative lags that only reflect the different
  thresholds.
- **Separate isolated and follow-up events.** Use `gap_previous` and
  `onset_type`; a single summary of all lags mixes two different
  processes.
- **Report lags as a range.** Give the lags for several values of
  `lookback` and of the short-scale threshold, not a single value.
- **Prefer `lag_onset` to `lag_peak`.** `lag_peak = 0` can hide a
  short-scale peak after the long-scale peak.
- **Read `onset_type = "none"` as memory.** It marks events carried by
  the accumulation window, not events without a deficit.

## References

Vicente-Serrano, Sergio M., Célia Gouveia, Jesús Julio Camarero, et al.
2013. “Response of Vegetation to Drought Time-Scales Across Global Land
Biomes.” *Proceedings of the National Academy of Sciences* 110 (1):
52–57. <https://doi.org/10.1073/pnas.1207068110>.
