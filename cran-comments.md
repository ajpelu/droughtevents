## R CMD check results

0 errors | 0 warnings | 0 notes

* Checked locally on macOS (aarch64), R 4.5.2.
* Checked on win-builder (R-devel).
* Checked on GitHub Actions (macOS, Windows, Ubuntu; R release, devel and oldrel).

## Submission notes

This release fixes a bug in version 0.1.0 that excluded the last month of
each detected drought event, which affected all computed event metrics
(duration, intensity, severity and peak). It also fixes the alignment of
event bands in the plotting functions.

The output column `lowest_spei` has been renamed to `peak`, as the package
works with any standardised drought index. The previous value of the
`metric` argument is kept as a deprecated alias.

## Reverse dependencies

There are currently no reverse dependencies.
