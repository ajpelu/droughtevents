# Source: SPEIbase v2.11 https://spei.csic.es/spei_database/
# 0.5° grid cell centred at lat 37.25, lon -3.75 (Granada, SE Spain)
# Downloaded on 2026-12-15: monthly SPEI at 1, 3, 6, 12, 24 and 48 months

library(dplyr)
library(purrr)
library(readr)

all <- list.files("data-raw", pattern = "\\.csv$", full.names = FALSE)

spei_granada <- all |>
  purrr::map(~ readr::read_delim(file.path("data-raw", .x), delim = ";",
                                 show_col_types = FALSE)) |>
  purrr::reduce(dplyr::full_join, by = "dates") |>
  dplyr::rename(date = dates,
                spei1 = spei01,
                spei3 = spei03,
                spei6 = spei06) |>
  dplyr::relocate(spei1, spei3, spei6, spei12, spei24, spei48, .after = date) |>
  dplyr::arrange(date) |>
  dplyr::filter(!is.na(spei6)) |>
  dplyr::mutate(dplyr::across(dplyr::starts_with("spei"),
                              ~ ifelse(is.nan(.x), NA_real_, .x)))

usethis::use_data(spei_granada, overwrite = TRUE)
