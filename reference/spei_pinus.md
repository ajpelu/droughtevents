# SPEI time series for three Pinus sylvestris sites

Monthly SPEI at 1, 3, 6 and 12 months (1950-2024) for three *Pinus
sylvestris* sites along a latitudinal gradient, extracted from SPEIbase
v2.11 (0.5° grid cells): Sierra de Baza (SE Spain, southern range
limit), Pfynwald (dry inner-alpine valley, Switzerland) and Hyytiälä
(boreal forest, Finland). Values are stored with full precision. The CSV
files of the SPEIbase web viewer round the index to one decimal, which
creates many values equal to common thresholds such as -1 or -1.5.

## Usage

``` r
spei_pinus
```

## Format

A tibble with 2,700 rows and 8 columns:

- site:

  Site (factor): `"baza"`, `"pfynwald"`, `"hyytiala"`.

- lat, lon:

  Centre of the 0.5° SPEIbase grid cell (decimal degrees).

- date:

  Date (class `Date`), monthly from 1950-01 to 2024-12. Dates are
  mid-month, as in SPEIbase (day 16; day 15 in February).

- spei1, spei3, spei6, spei12:

  SPEI at 1, 3, 6 and 12 months.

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
data(spei_pinus)

# Drought events per site (SPEI-12)
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
spei_pinus |>
  group_by(site) |>
  group_modify(~ droughts(.x, vname = "spei12",
                          threshold = -1.28)$drought_assessment) |>
  summarise(n_events = n(), max_duration = max(d_duration))
#> # A tibble: 3 × 3
#>   site     n_events max_duration
#>   <fct>       <int>        <int>
#> 1 baza           20           22
#> 2 pfynwald       15           11
#> 3 hyytiala       12           13
```
