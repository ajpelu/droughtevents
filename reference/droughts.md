# Detect and summarize drought events from SPEI droughts index time series

Identifies drought events following run theory: an event is a run of
consecutive months in which the index falls below `threshold`, lasting
at least `min_duration` months. Optionally, drought runs separated by
short non-drought periods can be pooled into a single event (`max_gap`).
Returns the processed dataset, the detected drought events, and a
summary of their characteristics.

## Usage

``` r
droughts(df, vname, threshold, min_duration = 2, max_gap = 0)
```

## Arguments

- df:

  A `data.frame` or `tibble` containing the time series data. Must
  include either:

  - a `date` column of class `Date` or `POSIXct`, or

  - separate `year` and `month` columns.

  - a numeric column specified by `vname` that contains the drought
    index values.

- vname:

  A string indicating the name of the numeric column to be evaluated
  (e.g., `"spei12"`).

- threshold:

  A numeric threshold below which values are considered part of a
  drought event.

- min_duration:

  Minimum number of consecutive months below `threshold` for a run to be
  considered a drought event. A single integer \>= 1.

- max_gap:

  Maximum number of consecutive non-drought months allowed between two
  drought runs for them to be pooled into a single event (inter-event
  time criterion). Pooling is applied before `min_duration`. Default `0`
  (no pooling). Comparable to `tmin` in
  [`lfstat::pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html),
  which is expressed in days.

## Value

A named list of class `"droughts"` with three elements:

- `data`: the input data frame with helper columns: `is_drought` (1 if
  below `threshold`), `run_id`, `bridge` (non-drought month pooled into
  an event), `in_event`, `event_id` and `drought_duration`.

- `drought_events`: only the rows that belong to drought events
  (`drought_duration >= min_duration`), including pooled gap months.

- `drought_assessment`: a tibble with one row per event and columns:

  - `event_id`: event identifier.

  - `date_start`, `date_end`, `date_peak`: first, last and peak month
    (first day of the month).

  - `d_duration`: event duration in months (full span, including pooled
    gap months).

  - `d_severity`: `-sum(x)` over the event (positive values in pooled
    gaps reduce it).

  - `d_intensity`: mean index value over the event.

  - `peak`: lowest index value in the event.

  - `d_duration_dry`: number of months below `threshold`.

  - `d_severity_dry`: `-sum(x)` over months below `threshold` only.

  - `n_pooled`: number of drought runs pooled into the event (1 if not
    pooled).

## Details

- A month is classified as drought when the index is strictly below
  `threshold` (`x < threshold`); values equal to the threshold are not
  drought.

- Some sources round the index (for example, to one decimal). With
  rounded data, values equal to `threshold` are common, and they are not
  drought months. Use data with full precision when possible.

- Missing values (`NA`) terminate a drought event. Gaps are not
  interpolated.

- If the minimum index value occurs in more than one month of an event,
  `date_peak` refers to the first of them.

- Events at the start or end of the series are kept, even if they may be
  truncated.

- If no event is detected, `drought_assessment` is an empty tibble with
  all columns.

**Pooling of dependent events.** If `max_gap > 0`, drought runs
separated by `max_gap` or fewer consecutive non-drought months are
pooled into a single event (inter-event time criterion; Tallaksen et al.
1997; Fleig et al. 2006). Pooling is applied before `min_duration`, so
two short runs may form a valid event. For a pooled event, `d_duration`,
`d_severity`, `d_intensity` and `peak` are computed over the full span,
including the non-drought months of the gap. Positive values in the gap
therefore reduce `d_severity`, and `d_intensity` can be above
`threshold`. `d_duration_dry` and `d_severity_dry` use only the months
below `threshold`. NA values are never bridged: an NA always ends an
event. `max_gap` is comparable to `tmin` in
[`lfstat::pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html), but
`tmin` is expressed in days; with monthly data, `max_gap = 2`
corresponds to approximately `tmin = 106`. As a consequence, pooling can
increase the number of events: short runs that do not reach
`min_duration` alone may form a valid pooled event.

**Severity.** `d_severity` is `-sum(x)` over the event, the convention
used for standardised indices (e.g. Spinoni et al. 2019). It does not
depend on `threshold`, so the severity of the same event can be compared
across thresholds. In hydrology, severity is often the deficit below the
threshold, `sum(threshold - x)`. For an event without pooling, the
deficit is `d_severity + d_duration * threshold`. This does not hold for
pooled events, because the months of the gap are above the threshold.

## References

Tallaksen, L. M., Madsen, H., & Clausen, B. (1997). On the definition
and modelling of streamflow drought duration and deficit volume.
*Hydrological Sciences Journal*, 42(1), 15-33.
[doi:10.1080/02626669709492003](https://doi.org/10.1080/02626669709492003)

Fleig, A. K., Tallaksen, L. M., Hisdal, H., & Demuth, S. (2006). A
global evaluation of streamflow drought characteristics. *Hydrology and
Earth System Sciences*, 10(4), 535-552.
[doi:10.5194/hess-10-535-2006](https://doi.org/10.5194/hess-10-535-2006)

Spinoni, J., Barbosa, P., De Jager, A., McCormick, N., Naumann, G.,
Vogt, J. V., Magni, D., Masante, D., & Mazzeschi, M. (2019). A new
global database of meteorological drought events from 1951 to 2016.
*Journal of Hydrology: Regional Studies*, 22, 100593.
[doi:10.1016/j.ejrh.2019.100593](https://doi.org/10.1016/j.ejrh.2019.100593)

## Examples

``` r
data(spei_granada)

# Drought events in the SPEI-12 series (threshold = 10th percentile)
r <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
head(r$drought_assessment)
#> # A tibble: 6 × 11
#>   event_id date_start date_end   date_peak  d_duration d_severity d_intensity
#>      <int> <date>     <date>     <date>          <int>      <dbl>       <dbl>
#> 1        4 1945-04-01 1946-03-01 1945-10-01         12      22.3        -1.86
#> 2        8 1949-04-01 1949-08-01 1949-05-01          5       7.14       -1.43
#> 3       12 1950-11-01 1951-01-01 1950-12-01          3       4.35       -1.45
#> 4       18 1965-06-01 1965-08-01 1965-06-01          3       4.09       -1.36
#> 5       20 1981-02-01 1981-03-01 1981-03-01          2       2.88       -1.44
#> 6       22 1981-10-01 1981-11-01 1981-11-01          2       3.09       -1.54
#> # ℹ 4 more variables: peak <dbl>, d_duration_dry <dbl>, d_severity_dry <dbl>,
#> #   n_pooled <int>

# Pool events separated by up to 2 non-drought months
r_pooled <- droughts(spei_granada, vname = "spei12", threshold = -1.28,
                     max_gap = 2)
nrow(r$drought_assessment)
#> [1] 24
nrow(r_pooled$drought_assessment)
#> [1] 19

# Pooled events and their dry-month metrics
subset(r_pooled$drought_assessment, n_pooled > 1,
       select = c(date_start, date_end, d_duration, d_duration_dry,
                  n_pooled, d_severity, d_severity_dry))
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
