#' SPEI time series for Granada
#'
#' @description
#' Monthly Standardised Precipitation-Evapotranspiration Index (SPEI) for the
#' 0.5° grid cell centred at lat 37.25, lon -3.75 (Granada, SE Spain), at six
#' time scales (1, 3, 6, 12, 24 and 48 months), extracted from SPEIbase vX.X.
#' SPEI is a multi-scalar drought index based on the climatic water balance
#' (precipitation minus potential evapotranspiration); negative values
#' indicate drier-than-average conditions.
#'
#' Short time scales (`spei1`, `spei3`) are useful to study the onset and
#' peak of events detected at longer scales (see [drought_timing()]).
#' Longer time scales need that many months of prior data, so `spei12`,
#' `spei24` and `spei48` are `NA` at the start of the series.
#'
#' @format A tibble with 1,483 rows and 7 columns:
#' \describe{
#'   \item{date}{Date (class `Date`), monthly from 1901-06-16 to 2024-12-16.
#'   Dates fall on day 16 of each month, as in SPEIbase.}
#'   \item{spei1}{SPEI at the 1-month time scale.}
#'   \item{spei3}{SPEI at the 3-month time scale.}
#'   \item{spei6}{SPEI at the 6-month time scale.}
#'   \item{spei12}{SPEI at the 12-month time scale (6 `NA` at the start).}
#'   \item{spei24}{SPEI at the 24-month time scale (18 `NA` at the start).}
#'   \item{spei48}{SPEI at the 48-month time scale (42 `NA` at the start).}
#' }
#'
#' @source SPEIbase, \url{https://spei.csic.es/spei_database/}. Downloaded on
#'   2026-12-15. See `data-raw/spei_granada.R` in the package source.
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
