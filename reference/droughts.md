# Detect and summarize drought events from SPEI droughts index time series

Identifies drought events following run theory: an event is a run of
consecutive months in which the index falls below `threshold`, lasting
at least `min_duration` months. Returns the processed dataset, the
detected drought events, and a summary of their characteristics.

## Usage

``` r
droughts(df, vname, threshold, min_duration = 2)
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

  Minimum number of consecutive months below `threshold` required for an
  event to be considered a drought. Default is 2.

## Value

A named list with three elements:

- `data`: the original data frame with drought flags and durations.

- `drought_events`: only the rows that are part of drought events
  (duration \>= `min_duration`).

- `drought_assessment`: one row per event with its duration, intensity,
  severity, peak (lowest index value), and timing (`date_start`,
  `date_end`, `date_peak`, `month_peak`, `minyear`, `maxyear`,
  `rangeDate`).

## Details

- A month is classified as drought when the index is strictly below
  `threshold` (`x < threshold`); values equal to the threshold are not
  drought.

- Missing values (`NA`) terminate a drought event. Gaps are not
  interpolated.

- If the minimum index value occurs in more than one month of an event,
  `date_peak` and `month_peak` refer to the first of them.

- Events at the start or end of the series are kept, even if they may be
  truncated.

- If no event is detected, `drought_assessment` is an empty data frame
  with all columns.

## Examples

``` r
data(spei_granada)
# Detect droughts in the SPEI-12 time series with a threshold of -1.28
droughts_result <- droughts(spei_granada, vname = "spei12", threshold = -1.28)
```
