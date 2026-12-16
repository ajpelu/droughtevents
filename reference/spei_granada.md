# SPEI time series for Granada

Monthly Standardised Precipitation-Evapotranspiration Index (SPEI) for
the 0.5° grid cell centred at lat 37.25, lon -3.75 (Granada, SE Spain),
at six time scales (1, 3, 6, 12, 24 and 48 months), extracted from
SPEIbase v2.11. SPEI is a multi-scalar drought index based on the
climatic water balance (precipitation minus potential
evapotranspiration); negative values indicate drier-than-average
conditions.

Short time scales (`spei1`, `spei3`) are useful to study the onset and
peak of events detected at longer scales (see
[`drought_timing()`](https://ajpelu.github.io/droughtevents/reference/drought_timing.md)).
Longer time scales need that many months of prior data, so `spei12`,
`spei24` and `spei48` are `NA` at the start of the series.

Values are stored with full precision. The CSV files of the SPEIbase web
viewer round the index to one decimal, which creates many values equal
to common thresholds such as -1 or -1.5.

## Usage

``` r
spei_granada
```

## Format

A tibble with 1,483 rows and 7 columns:

- date:

  Date (class `Date`), monthly from 1901-06 to 2024-12. Dates are
  mid-month, as in SPEIbase (day 16; day 15 in February).

- spei1:

  SPEI at the 1-month time scale.

- spei3:

  SPEI at the 3-month time scale.

- spei6:

  SPEI at the 6-month time scale.

- spei12:

  SPEI at the 12-month time scale (6 `NA` at the start).

- spei24:

  SPEI at the 24-month time scale (18 `NA` at the start).

- spei48:

  SPEI at the 48-month time scale (42 `NA` at the start).

## Source

SPEIbase v2.11, NetCDF files (one per time scale) from
<https://spei.csic.es/spei_database_2_11/>, downloaded on 2026-12-16.
Values were extracted with full precision; see
`data-raw/speibase_cells.R` and `data-raw/spei_granada.R` in the package
source.

## License

Data derived from SPEIbase, which is made available under the Open
Database License (ODbL) v1.0,
<https://opendatacommons.org/licenses/odbl/1-0/>. This subset is also
distributed under the ODbL v1.0. Any public use must cite the SPEIbase
references below. The package code is licensed under MIT.

## References

Vicente-Serrano, S.M., Beguería, S., López-Moreno, J.I. (2010). A
Multi-scalar Drought Index Sensitive to Global Warming: The Standardized
Precipitation Evapotranspiration Index. *Journal of Climate*, 23(7),
1696-1718.
[doi:10.1175/2009JCLI2909.1](https://doi.org/10.1175/2009JCLI2909.1)

Beguería, S., Vicente-Serrano, S.M., Reig, F., Latorre, B. (2014).
Standardized precipitation evapotranspiration index (SPEI) revisited:
parameter fitting, evapotranspiration models, tools, datasets and
drought monitoring. *International Journal of Climatology*, 34(10),
3001-3023. [doi:10.1002/joc.3887](https://doi.org/10.1002/joc.3887)

## Examples

``` r
data(spei_granada)
tail(spei_granada)
#> # A tibble: 6 × 7
#>   date        spei1  spei3  spei6 spei12 spei24 spei48
#>   <date>      <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>
#> 1 2024-07-16 -1.68  -1.78  -1.06   -1.54  -1.97  -2.14
#> 2 2024-08-16 -1.98  -1.47  -1.30   -1.49  -1.99  -2.15
#> 3 2024-09-16 -0.699 -1.66  -2.23   -1.67  -1.98  -2.13
#> 4 2024-10-16  1.47   0.570 -0.979  -1.26  -1.60  -1.96
#> 5 2024-11-16 -0.697  0.287 -0.522  -1.13  -1.55  -1.98
#> 6 2024-12-16 -1.53  -0.278 -0.936  -1.23  -1.98  -2.03

# Detect drought events using the 12-month SPEI
droughts(spei_granada, vname = "spei12", threshold = -1.28)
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
