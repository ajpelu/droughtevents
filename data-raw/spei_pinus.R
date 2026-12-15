# Source: SPEIbase vX.X (Beguería et al.), https://spei.csic.es/spei_database/
# License: Open Database License (ODbL) v1.0
# Downloaded on 2026-12-15. One CSV per site and time scale (';' separated),
# named <site>_spei<scale>.csv, in data-raw/spei_pinus/
# 0.5° grid cells (centre): Sierra de Baza 37.25, -2.75; Pfynwald 46.25, 7.75;
# Hyytiala 61.75, 24.25

library(dplyr)
library(purrr)
library(readr)
library(tidyr)

sites <- tibble::tribble(
  ~site,      ~lat,  ~lon,
  "baza",     37.25, -2.75,
  "pfynwald", 46.25,  7.75,
  "hyytiala", 61.75, 24.25
)

read_one <- function(f) {
  site <- sub("_.*$", "", tools::file_path_sans_ext(basename(f)))
  readr::read_delim(f, delim = ";", show_col_types = FALSE) |>
    dplyr::rename(date = dates) |>
    tidyr::pivot_longer(-date, names_to = "scale", values_to = "value") |>
    dplyr::mutate(site = site)
}

files <- list.files("data-raw/spei_pinus", pattern = "\\.csv$", full.names = TRUE)

spei_pinus <- purrr::map(files, read_one) |>
  purrr::list_rbind() |>
  dplyr::mutate(scale = sub("spei0?", "spei", scale)) |>   # spei01 -> spei1
  tidyr::pivot_wider(names_from = scale, values_from = value) |>
  dplyr::mutate(dplyr::across(dplyr::starts_with("spei"),
                              ~ ifelse(is.nan(.x), NA_real_, .x))) |>
  dplyr::filter(date >= as.Date("1950-01-01"),
                date <= as.Date("2024-12-31")) |>
  dplyr::left_join(sites, by = "site") |>
  dplyr::mutate(site = factor(site, levels = sites$site)) |>
  dplyr::select(site, lat, lon, date, spei1, spei3, spei6, spei12) |>
  dplyr::arrange(site, date)

usethis::use_data(spei_pinus, overwrite = TRUE)
