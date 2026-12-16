#' SPEI time series for Granada
#'
#' @description
#' Monthly Standardised Precipitation-Evapotranspiration Index (SPEI) for the
#' 0.5° grid cell centred at lat 37.25, lon -3.75 (Granada, SE Spain), at six
#' time scales (1, 3, 6, 12, 24 and 48 months), extracted from SPEIbase v2.11.
#' SPEI is a multi-scalar drought index based on the climatic water balance
#' (precipitation minus potential evapotranspiration); negative values
#' indicate drier-than-average conditions.
#'
#' Short time scales (`spei1`, `spei3`) are useful to study the onset and
#' peak of events detected at longer scales (see [drought_timing()]).
#' Longer time scales need that many months of prior data, so `spei12`,
#' `spei24` and `spei48` are `NA` at the start of the series.
#'
#' Values are stored with full precision. The CSV files of the SPEIbase web
#' viewer round the index to one decimal, which creates many values equal
#' to common thresholds such as -1 or -1.5.
#'
#' @format A tibble with 1,483 rows and 7 columns:
#' \describe{
#'   \item{date}{Date (class `Date`), monthly from 1901-06 to 2024-12. Dates are mid-month, as in SPEIbase (day 16; day 15 in February).}
#'   \item{spei1}{SPEI at the 1-month time scale.}
#'   \item{spei3}{SPEI at the 3-month time scale.}
#'   \item{spei6}{SPEI at the 6-month time scale.}
#'   \item{spei12}{SPEI at the 12-month time scale (6 `NA` at the start).}
#'   \item{spei24}{SPEI at the 24-month time scale (18 `NA` at the start).}
#'   \item{spei48}{SPEI at the 48-month time scale (42 `NA` at the start).}
#' }
#'
#' @source SPEIbase v2.11, NetCDF files (one per time scale) from
#'   \url{https://spei.csic.es/spei_database_2_11/}, downloaded on
#'   2026-12-16. Values were extracted with full precision; see
#'   `data-raw/speibase_cells.R` and `data-raw/spei_granada.R` in the
#'   package source.
#'
#' @section License:
#' Data derived from SPEIbase, which is made available under the Open
#' Database License (ODbL) v1.0, \url{https://opendatacommons.org/licenses/odbl/1-0/}.
#' This subset is also distributed under the ODbL v1.0. Any public use must
#' cite the SPEIbase references below. The package code is licensed under MIT.
#'
#' @references
#' Vicente-Serrano, S.M., Beguería, S., López-Moreno, J.I. (2010). A
#' Multi-scalar Drought Index Sensitive to Global Warming: The Standardized
#' Precipitation Evapotranspiration Index. *Journal of Climate*, 23(7),
#' 1696-1718. \doi{10.1175/2009JCLI2909.1}
#'
#' Beguería, S., Vicente-Serrano, S.M., Reig, F., Latorre, B. (2014).
#' Standardized precipitation evapotranspiration index (SPEI) revisited:
#' parameter fitting, evapotranspiration models, tools, datasets and drought
#' monitoring. *International Journal of Climatology*, 34(10), 3001-3023.
#' \doi{10.1002/joc.3887}
#'
#' @examples
#' data(spei_granada)
#' tail(spei_granada)
#'
#' # Detect drought events using the 12-month SPEI
#' droughts(spei_granada, vname = "spei12", threshold = -1.28)
"spei_granada"
#' SPEI time series for three Pinus sylvestris sites
#'
#' @description
#' Monthly SPEI at 1, 3, 6 and 12 months (1950-2024) for three
#' *Pinus sylvestris* sites along a latitudinal gradient, extracted from
#' SPEIbase v2.11 (0.5° grid cells): Sierra de Baza (SE Spain, southern
#' range limit), Pfynwald (dry inner-alpine valley, Switzerland) and
#' Hyytiälä (boreal forest, Finland).
#' Values are stored with full precision. The CSV files of the SPEIbase web
#' viewer round the index to one decimal, which creates many values equal
#' to common thresholds such as -1 or -1.5.
#'
#' @format A tibble with 2,700 rows and 8 columns:
#' \describe{
#'   \item{site}{Site (factor): `"baza"`, `"pfynwald"`, `"hyytiala"`.}
#'   \item{lat, lon}{Centre of the 0.5° SPEIbase grid cell (decimal degrees).}
#'   \item{date}{Date (class `Date`), monthly from 1950-01 to 2024-12. Dates are mid-month, as in SPEIbase (day 16; day 15 in February).}
#'   \item{spei1, spei3, spei6, spei12}{SPEI at 1, 3, 6 and 12 months.}
#' }
#'
#' @source SPEIbase v2.11, NetCDF files (one per time scale) from
#'   \url{https://spei.csic.es/spei_database_2_11/}, downloaded on
#'   2026-12-16. Values were extracted with full precision; see
#'   `data-raw/speibase_cells.R` and `data-raw/spei_granada.R` in the
#'   package source.
#'
#' @section License:
#' Data derived from SPEIbase, which is made available under the Open
#' Database License (ODbL) v1.0, \url{https://opendatacommons.org/licenses/odbl/1-0/}.
#' This subset is also distributed under the ODbL v1.0. Any public use must
#' cite the SPEIbase references below. The package code is licensed under MIT.
#'
#' @references
#' Vicente-Serrano, S.M., Beguería, S., López-Moreno, J.I. (2010). A
#' Multi-scalar Drought Index Sensitive to Global Warming: The Standardized
#' Precipitation Evapotranspiration Index. *Journal of Climate*, 23(7),
#' 1696-1718. \doi{10.1175/2009JCLI2909.1}
#'
#' Beguería, S., Vicente-Serrano, S.M., Reig, F., Latorre, B. (2014).
#' Standardized precipitation evapotranspiration index (SPEI) revisited:
#' parameter fitting, evapotranspiration models, tools, datasets and drought
#' monitoring. *International Journal of Climatology*, 34(10), 3001-3023.
#' \doi{10.1002/joc.3887}
#'
#' @examples
#' data(spei_pinus)
#'
#' # Drought events per site (SPEI-12)
#' library(dplyr)
#' spei_pinus |>
#'   group_by(site) |>
#'   group_modify(~ droughts(.x, vname = "spei12",
#'                           threshold = -1.28)$drought_assessment) |>
#'   summarise(n_events = n(), max_duration = max(d_duration))
"spei_pinus"
