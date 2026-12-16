# Changelog

## droughtevents 1.0.0

First stable release.
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md),
its output and the plotting functions are now stable; future changes
will follow a deprecation cycle.
[`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md),
[`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)
and
[`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md)
are marked as experimental and may still change.

### Breaking changes

- [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md):
  the event identifier is now `event_id` (was `index_events`). The
  legacy columns `month_peak`, `minyear`, `maxyear` and `rangeDate` were
  removed from `drought_assessment`; use `date_start`, `date_end` and
  `date_peak` instead. Columns are now ordered: identifier, dates,
  metrics, pooling
  ([\#23](https://github.com/ajpelu/droughtevents/issues/23)).
- `add_drought_events(metric = "lowest_index")` is now defunct; use
  `metric = "peak"`
  ([\#24](https://github.com/ajpelu/droughtevents/issues/24)).

### New features

- [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  gains `max_gap` to pool dependent drought runs separated by short
  non-drought periods (inter-event time criterion; Tallaksen et
  al. 1997). Pooling is applied before `min_duration`. Default `0` keeps
  the previous behaviour
  ([\#13](https://github.com/ajpelu/droughtevents/issues/13)).
- `drought_assessment` gains `d_duration_dry`, `d_severity_dry` and
  `n_pooled`
  ([\#13](https://github.com/ajpelu/droughtevents/issues/13)).
- New
  [`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md)
  runs
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  over all combinations of index time scale (`vname`), `threshold`,
  `min_duration` and `max_gap`, and summarises the events of each
  combination. Use `return_events = TRUE` to also get all events
  ([\#15](https://github.com/ajpelu/droughtevents/issues/15)).
- New
  [`plot_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/plot_sensitivity.md)
  draws a heatmap of a
  [`drought_sensitivity()`](https://ajpelu.github.io/droughtevents/reference/drought_sensitivity.md)
  metric by `threshold`, `min_duration`, `max_gap` and time scale
  ([\#17](https://github.com/ajpelu/droughtevents/issues/17)).
- New
  [`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)
  computes, for each event of a reference configuration, the fraction of
  alternative configurations in which an overlapping event is detected
  (`robustness`) and the mean Jaccard index of event months
  (`mean_jaccard`)
  ([\#16](https://github.com/ajpelu/droughtevents/issues/16)).
- New
  [`plot_robustness()`](https://ajpelu.github.io/droughtevents/reference/plot_robustness.md)
  plots
  [`drought_robustness()`](https://ajpelu.github.io/droughtevents/reference/drought_robustness.md)
  results: one bar per event, height = robustness, fill = mean Jaccard
  index ([\#18](https://github.com/ajpelu/droughtevents/issues/18)).
- New
  [`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md)
  finds the onset and peak of each event at a shorter time scale
  (e.g. SPEI-3 for events detected with SPEI-12) and returns the lags in
  months. Each event is classified by `onset_type` (`"new"`,
  `"continued"` or `"none"`) and `gap_previous` gives the months since
  the previous event
  ([\#19](https://github.com/ajpelu/droughtevents/issues/19),
  [\#31](https://github.com/ajpelu/droughtevents/issues/31)).
- [`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
  now also accepts the `droughts` object returned by
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  ([\#26](https://github.com/ajpelu/droughtevents/issues/26)).

### Datasets

- `spei_granada` and `spei_pinus` are now built from the SPEIbase v2.11
  NetCDF files with full precision. The previous versions came from CSV
  files rounded to one decimal, which created many values equal to
  thresholds such as -1 and -1.5. Results of the examples change
  slightly ([\#28](https://github.com/ajpelu/droughtevents/issues/28)).
- `spei_granada` gains `spei1` and `spei3`; missing values are now `NA`
  instead of `NaN`
  ([\#20](https://github.com/ajpelu/droughtevents/issues/20)).
- New example dataset `spei_pinus`: monthly SPEI for three *Pinus
  sylvestris* sites (1950-2024)
  ([\#22](https://github.com/ajpelu/droughtevents/issues/22)).
- Datasets now document their license (ODbL v1.0, inherited from
  SPEIbase).

### Documentation

- New “Get started” vignette,
  [`vignette("droughtevents")`](https://ajpelu.github.io/droughtevents/articles/droughtevents.md).
- New articles on the package website: sensitivity and robustness of
  detected events
  ([\#27](https://github.com/ajpelu/droughtevents/issues/27)),
  multi-scale timing
  ([\#29](https://github.com/ajpelu/droughtevents/issues/29)), several
  sites, and validation against lfstat.
- The documentation of
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  explains the definition of severity (`-sum(x)`) and its relation to
  the deficit below the threshold
  ([\#25](https://github.com/ajpelu/droughtevents/issues/25)), and the
  effect of rounded input data on values equal to the threshold.
- Added `CITATION.cff` and updated the package description.

### Minor improvements

- `d_severity` is now computed as `-sum(x)`. Results are identical for
  non-pooled events with a negative `threshold`.
- Stricter validation of `min_duration`: it must be a single integer \>=
  1 ([\#14](https://github.com/ajpelu/droughtevents/issues/14)).
- `data.table` is no longer a dependency
  ([\#21](https://github.com/ajpelu/droughtevents/issues/21)).

### Testing and infrastructure

- Pooled events are validated against
  [`lfstat::pool_it()`](https://rdrr.io/pkg/lfstat/man/pool_ic.html)
  ([\#13](https://github.com/ajpelu/droughtevents/issues/13)).

## droughtevents 0.2.0

CRAN release: 2026-12-15

### Breaking changes

- The `drought_assessment` column `lowest_spei` has been renamed to
  `peak`, as the package works with any standardised drought index
  ([\#4](https://github.com/ajpelu/droughtevents/issues/4),
  [\#11](https://github.com/ajpelu/droughtevents/issues/11)).

### Bug fixes

- [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  excluded the last month of each drought event. As a result, durations
  were one month too short, intensity, severity and peak ignored the
  last month, and true 2-month events were discarded. Results obtained
  with version 0.1.0 should be recomputed
  ([\#6](https://github.com/ajpelu/droughtevents/issues/6)).
- [`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
  built event bands and peak lines from the onset year and the peak
  month, which shifted them by up to one year. They now use the actual
  event dates ([\#7](https://github.com/ajpelu/droughtevents/issues/7)).

### New features

- [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  now returns `date_start`, `date_end` and `date_peak` (class `Date`) in
  `drought_assessment`
  ([\#7](https://github.com/ajpelu/droughtevents/issues/7)).
- [`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
  gains `metric = "peak"`
  ([\#11](https://github.com/ajpelu/droughtevents/issues/11)).
- [`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
  gains point_col to set the colour of severity points
  ([\#5](https://github.com/ajpelu/droughtevents/issues/5)).

### Deprecations

- `add_drought_events(metric = "lowest_index")` is deprecated in favour
  of `metric = "peak"`
  ([\#11](https://github.com/ajpelu/droughtevents/issues/11)).

### Minor improvements

- [`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md)
  places monthly bars at mid-month and, with `by_year = TRUE`, annual
  bars on 1 July, so that bars and event bands align. Event bands are
  drawn underneath the bars
  ([\#8](https://github.com/ajpelu/droughtevents/issues/8)).
- Documented the behaviour of
  [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  in edge cases: the threshold is exclusive (`x < threshold`), `NA`
  values terminate an event, and ties at the peak return the first month
  ([\#9](https://github.com/ajpelu/droughtevents/issues/9)).

### Testing and infrastructure

- Added unit tests for edge cases and a validation test against
  [`lfstat::find_droughts()`](https://rdrr.io/pkg/lfstat/man/find_droughts.html)
  on `spei_granada`
  ([\#9](https://github.com/ajpelu/droughtevents/issues/9)).
- Added GitHub Actions for R CMD check and test coverage.

## droughtevents 0.1.0

CRAN release: 2026-06-30

- Initial CRAN submission.
