# SPEI time series for Granada

Standardised Precipitation-Evapotranspiration Index (SPEI) time series
for Granada, Spain (coordinates -3.75, 37.25), at four different time
scales (6, 12, 24, and 48 months). SPEI is a multi-scalar drought index
that combines precipitation and evapotranspiration data; negative values
indicate drier-than-average conditions, positive values indicate
wetter-than-average conditions.

Note that the longer time scales (`spei12`, `spei24`, `spei48`) require
that many months of prior data to be computed, so they contain `NaN`
values at the start of the series.

## Usage

``` r
spei_granada
```

## Format

A data frame (tibble) with 1,483 rows and 5 columns:

- date:

  Date of the observation (class `Date`), monthly from 1901-06-16 to
  2024-12-16.

- spei6:

  SPEI at the 6-month time scale.

- spei12:

  SPEI at the 12-month time scale. `NaN` for the first months of the
  series.

- spei24:

  SPEI at the 24-month time scale. `NaN` for the first months of the
  series.

- spei48:

  SPEI at the 48-month time scale. `NaN` for the first months of the
  series.

## Source

<https://spei.csic.es/spei_database/>

## Value

A `tibble` with 1,483 rows and 5 columns, as described in `@format`.

## References

Vicente-Serrano, S.M., Beguería, S., López-Moreno, J.I. (2010). A
Multi-scalar Drought Index Sensitive to Global Warming: The Standardized
Precipitation Evapotranspiration Index. *Journal of Climate*, 23(7),
1696-1718.
[doi:10.1175/2009JCLI2909.1](https://doi.org/10.1175/2009JCLI2909.1)

## Examples

``` r
data(spei_granada)
tail(spei_granada)
#> # A tibble: 6 × 5
#>   date       spei6 spei12 spei24 spei48
#>   <date>     <dbl>  <dbl>  <dbl>  <dbl>
#> 1 2024-07-16  -1.1   -1.5   -2     -2.1
#> 2 2024-08-16  -1.3   -1.5   -2     -2.1
#> 3 2024-09-16  -2.2   -1.7   -2     -2.1
#> 4 2024-10-16  -1     -1.3   -1.6   -2  
#> 5 2024-11-16  -0.5   -1.1   -1.6   -2  
#> 6 2024-12-16  -0.9   -1.2   -2     -2  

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
