# Onset and peak of drought events at a shorter time scale

**\[experimental\]**

Drought events detected at long time scales (e.g. SPEI-12) start and
peak late because of the accumulation window. For each event detected at
`vname`, this function finds its onset and peak at a shorter time scale
(`vname_short`) and returns the lags in months.

## Usage

``` r
drought_timing(
  df,
  vname,
  vname_short,
  threshold = -1.28,
  threshold_short = threshold,
  min_duration = 2,
  max_gap = 0,
  lookback = 12
)
```

## Arguments

- df:

  A `data.frame` or `tibble`, as in
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md).

- vname:

  Column with the long time scale used to detect events.

- vname_short:

  Column with the short time scale (e.g. `"spei3"`).

- threshold, min_duration, max_gap:

  Detection parameters for `vname`, as in
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md).

- threshold_short:

  Threshold for `vname_short`. Defaults to `threshold`.

- lookback:

  Number of months before `date_start` in which the onset at the short
  scale is searched. Default `12`. It should not be longer than the time
  scale of `vname`: a short-scale deficit older than the accumulation
  window cannot contribute to the long-scale event.

## Value

The `drought_assessment` of `vname` as a tibble, with extra columns
`onset_short`, `peak_short`, `peak_short_value`, `n_runs_short` (number
of short-scale runs in the window), `onset_type`, `gap_previous` (months
between the end of the previous event and the start of the event; `NA`
for the first event), `lag_onset` and `lag_peak` (in months).

## Details

All drought runs at the short scale are used (no minimum duration, no
pooling). The onset (`onset_short`) is the start of the first
short-scale run that overlaps the window from `date_start - lookback`
months to `date_end`. If that run started before the window, its real
start is used. Runs that start before the end of the previous event are
not used, so a short-scale run is never assigned to two events.

`onset_type` is `"new"` when a short-scale run starts in the window,
`"continued"` when no run starts in the window but a run that started
during the previous event is still active when the event starts, and
`"none"` when there is no short-scale run. Onset, peak and lags are `NA`
unless `onset_type` is `"new"`. An event with `onset_type = "none"` is
usually carried by the accumulation window of the long time scale,
without a new short-term deficit.

The peak (`peak_short`) is the month with the lowest short-scale value
between `onset_short` and `date_peak`, so `lag_peak` is never negative.
It is `NA` when the onset comes after `date_peak`.

Lags are positive when the short scale leads the long scale. A negative
`lag_onset` means that the long scale crosses the threshold first. This
typically happens when an event starts shortly after a previous one
(small `gap_previous`): the long scale still carries the earlier
deficit, so the new event is a re-intensification rather than a new
drought.

## See also

[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)

## Examples

``` r
data(spei_granada)
tm <- drought_timing(spei_granada, vname = "spei12", vname_short = "spei3")
tm[, c("date_start", "onset_short", "lag_onset",
       "date_peak", "peak_short", "lag_peak")]
#> # A tibble: 24 × 6
#>    date_start onset_short lag_onset date_peak  peak_short lag_peak
#>    <date>     <date>          <int> <date>     <date>        <int>
#>  1 1945-04-01 1945-02-01          2 1945-10-01 1945-04-01        6
#>  2 1949-04-01 1948-08-01          8 1949-05-01 1948-11-01        6
#>  3 1950-11-01 1950-04-01          7 1950-12-01 1950-04-01        8
#>  4 1965-06-01 1964-10-01          8 1965-06-01 1965-06-01        0
#>  5 1981-02-01 1981-01-01          1 1981-03-01 1981-02-01        1
#>  6 1981-10-01 1981-11-01         -1 1981-11-01 1981-11-01        0
#>  7 1983-09-01 1983-02-01          7 1983-10-01 1983-03-01        7
#>  8 1992-03-01 1991-06-01          9 1992-04-01 1991-06-01       10
#>  9 1994-10-01 1994-05-01          5 1995-10-01 1995-05-01        5
#> 10 1998-12-01 1998-11-01          1 1999-09-01 1998-12-01        9
#> # ℹ 14 more rows
```
