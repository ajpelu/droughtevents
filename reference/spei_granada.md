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

SPEIbase, <https://spei.csic.es/spei_database/>. Downloaded on
2026-12-15. See `data-raw/spei_granada.R` in the package source.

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
#>   date       spei1 spei3 spei6 spei12 spei24 spei48
#>   <date>     <dbl> <dbl> <dbl>  <dbl>  <dbl>  <dbl>
#> 1 2024-07-16  -1.7  -1.8  -1.1   -1.5   -2     -2.1
#> 2 2024-08-16  -2    -1.5  -1.3   -1.5   -2     -2.1
#> 3 2024-09-16  -0.7  -1.7  -2.2   -1.7   -2     -2.1
#> 4 2024-10-16   1.5   0.6  -1     -1.3   -1.6   -2  
#> 5 2024-11-16  -0.7   0.3  -0.5   -1.1   -1.6   -2  
#> 6 2024-12-16  -1.5  -0.3  -0.9   -1.2   -2     -2  

# Detect drought events using the 12-month SPEI
droughts(spei_granada, vname = "spei12", threshold = -1.28)
#> Drought Assessment Summary:
#> # A tibble: 23 × 15
#>    index_events d_duration d_duration_dry n_pooled d_intensity d_severity
#>           <int>      <int>          <dbl>    <int>       <dbl>      <dbl>
#>  1            4         12             12        1       -1.88       22.5
#>  2            8          5              5        1       -1.42        7.1
#>  3           12          3              3        1       -1.43        4.3
#>  4           14          2              2        1       -1.35        2.7
#>  5           20          3              3        1       -1.37        4.1
#>  6           22          2              2        1       -1.45        2.9
#>  7           26          2              2        1       -1.55        3.1
#>  8           28          2              2        1       -1.35        2.7
#>  9           30          2              2        1       -1.4         2.8
#> 10           32         15             15        1       -1.79       26.9
#> # ℹ 13 more rows
#> # ℹ 9 more variables: d_severity_dry <dbl>, peak <dbl>, month_peak <dbl>,
#> #   minyear <dbl>, maxyear <dbl>, rangeDate <chr>, date_start <date>,
#> #   date_end <date>, date_peak <date>
```
