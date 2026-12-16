# spei_granada: SPEI at 1, 3, 6, 12, 24 and 48 months for the 0.5° grid
# cell centred at lat 37.25, lon -3.75 (Granada, SE Spain).
# Source: SPEIbase v2.11 (Beguería et al. 2014), NetCDF files, full
# precision. Values are extracted in data-raw/speibase_cells.R and stored in
# data-raw/speibase_cells.csv.
# License: Open Database License (ODbL) v1.0

library(dplyr)

new <- readr::read_csv("data-raw/speibase_cells.csv",
                       show_col_types = FALSE) |>
  dplyr::filter(site == "granada") |>
  dplyr::select(date, spei1, spei3, spei6, spei12, spei24, spei48) |>
  dplyr::arrange(date) |>
  dplyr::filter(!is.na(spei6))

spei_granada <- new
usethis::use_data(spei_granada, overwrite = TRUE)
