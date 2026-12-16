# spei_pinus: SPEI at 1, 3, 6 and 12 months for three Pinus sylvestris
# sites, 1950-2024.
# Source: SPEIbase v2.11 (Beguería et al. 2014), NetCDF files, full
# precision. Values are extracted in data-raw/speibase_cells.R and stored in
# data-raw/speibase_cells.csv.
# License: Open Database License (ODbL) v1.0
# 0.5° grid cells (centre): Sierra de Baza 37.25, -2.75; Pfynwald 46.25, 7.75;
# Hyytiala 61.75, 24.25

library(dplyr)

sites <- c("baza", "pfynwald", "hyytiala")

new_p <- readr::read_csv("data-raw/speibase_cells.csv",
                         show_col_types = FALSE) |>
  dplyr::filter(site %in% sites,
                date >= as.Date("1950-01-01"),
                date <= as.Date("2024-12-31")) |>
  dplyr::mutate(site = factor(site, levels = sites)) |>
  dplyr::select(site, lat, lon, date, spei1, spei3, spei6, spei12) |>
  dplyr::arrange(site, date)

spei_pinus <- new_p
usethis::use_data(spei_pinus, overwrite = TRUE)
