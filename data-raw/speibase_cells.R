# Extract SPEI time series for selected grid cells from SPEIbase v2.11.
# Source: https://spei.csic.es/spei_database_2_11/ (one NetCDF file per
# time scale, about 380 MB each). The NetCDF files are not stored in the
# repository. Output: data-raw/speibase_cells.csv (full precision).

library(ncdf4)

nc_dir <- "~/Downloads"            # folder with the speiXX.nc files
scales <- c(1, 3, 6, 12, 24, 48)

cells <- data.frame(
  site = c("granada", "baza", "pfynwald", "hyytiala"),
  lat  = c(37.25, 37.25, 46.25, 61.75),
  lon  = c(-3.75, -2.75, 7.75, 24.25)
)

read_cell <- function(nc, lon, lat) {
  lons <- ncvar_get(nc, "lon")
  lats <- ncvar_get(nc, "lat")
  i <- which.min(abs(lons - lon))
  j <- which.min(abs(lats - lat))
  stopifnot(abs(lons[i] - lon) < 1e-6, abs(lats[j] - lat) < 1e-6)
  ncvar_get(nc, "spei", start = c(i, j, 1), count = c(1, 1, -1))
}

files <- file.path(nc_dir, sprintf("spei%02d.nc", scales))
stopifnot(all(file.exists(files)))

out <- list()
for (s in seq_along(scales)) {
  nc <- nc_open(files[s])
  dates <- as.Date(ncvar_get(nc, "time"), origin = "1900-01-01")
  for (k in seq_len(nrow(cells))) {
    out[[length(out) + 1]] <- data.frame(
      site  = cells$site[k], lat = cells$lat[k], lon = cells$lon[k],
      date  = dates,
      scale = sprintf("spei%d", scales[s]),
      value = read_cell(nc, cells$lon[k], cells$lat[k])
    )
  }
  nc_close(nc)
}

long <- do.call(rbind, out)
long$value[is.nan(long$value)] <- NA

wide <- tidyr::pivot_wider(long, names_from = scale, values_from = value)
write.csv(wide, "data-raw/speibase_cells.csv", row.names = FALSE)

# MD5 checksums of the source files, to detect changes in the future
md5 <- data.frame(file = basename(files), md5 = unname(tools::md5sum(files)))
write.csv(md5, "data-raw/speibase_md5.csv", row.names = FALSE)
