# Changelog

## droughtevents 0.1.1

- Fixed: the last month of each drought event was excluded, which
  shortened durations by one month, biased intensity, severity and peak,
  and discarded true 2-month events.
- [`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
  now returns `date_start`, `date_end` and `date_peak` (class `Date`) in
  `drought_assessment`.
- Fixed:
  [`add_drought_events()`](https://ajpelu.github.io/droughtevents/reference/add_drought_events.md)
  built the event bands from the onset year and the peak month, shifting
  bands and peak lines by up to a year. Bands and lines now use the
  actual event dates
  ([\#2](https://github.com/ajpelu/droughtevents/issues/2)).
- [`plot_drought_ts()`](https://ajpelu.github.io/droughtevents/reference/plot_drought_ts.md)
  now places monthly bars at mid-month, so that bars and event bands
  align whatever day the input dates use.
- `plot_drought_ts(by_year = TRUE)` now centres annual bars on
  mid-year.”
- Added GitHub Actions (R CMD check, test coverage).
- Added validation test against
  [`lfstat::find_droughts()`](https://rdrr.io/pkg/lfstat/man/find_droughts.html)
  on `spei_granada` (#).

## droughtevents 0.1.0

CRAN release: 2026-06-30

- Initial CRAN submission.
