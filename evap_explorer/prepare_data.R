# Run from the tidy_evap project root, not from inside the app folder.
library(data.table)

src <- 'data/processed'
app_dir <- 'evap_explorer'
dir.create(app_dir, showWarnings = FALSE)

# Reuse the repository's existing processed data (no raw-data download).
flux <- as.data.table(readRDS(file.path(src,
  'evap_fluxnet_20000218_20221231.rds')))
gleam <- as.data.table(readRDS(file.path(src,
  'evap_gleam_1980_2023.rds')))
sites <- as.data.table(readRDS(file.path(src, 'site_locations.rds')))

# Normalize dates, including compact YYYYMMDD dates if present.
clean_date <- function(x) {
  if (inherits(x, 'Date') || inherits(x, 'POSIXt')) return(as.Date(x))
  z <- as.character(x)
  if (all(is.na(z) | grepl('^[0-9]{8}$', z))) {
    return(as.Date(z, '%Y%m%d'))
  }
  if (is.numeric(x)) return(as.Date(x, origin = '1970-01-01'))
  as.Date(z)
}

# Keep the fields used in the original comparison (R/06...).
stopifnot(all(c('lon','lat','date','value') %in% names(flux)),
          all(c('lon','lat','date','evap') %in% names(gleam)),
          all(c('site_id','lon','lat') %in% names(sites)))
f <- flux[, .(lon, lat, date = clean_date(date), obs = as.numeric(value))]
g <- gleam[, .(lon, lat, date = clean_date(date), sim = as.numeric(evap))]
s <- unique(sites[, .(site_id = as.character(site_id),
                      lon = as.numeric(lon), lat = as.numeric(lat))])
s <- s[!is.na(site_id) & nzchar(site_id) & is.finite(lon) & is.finite(lat) &
         abs(lon) <= 180 & abs(lat) <= 90]
f <- f[!is.na(date) & is.finite(lon) & is.finite(lat)]
g <- g[!is.na(date) & is.finite(lon) & is.finite(lat)]
stopifnot(nrow(f) > 0, nrow(s) > 0)
# Treat common missing-value flags as NA; retain genuine negative fluxes.
f[!is.finite(obs) | obs %in% c(-9999, -999, -6999), obs := NA_real_]
g[!is.finite(sim) | sim %in% c(-9999, -999, -6999), sim := NA_real_]
# Avoid accidental many-to-many joins; inspect duplicates if this fails.
stopifnot(!anyDuplicated(f, by = c('lon','lat','date')),
          !anyDuplicated(g, by = c('lon','lat','date')),
          !anyDuplicated(s, by = 'site_id'))

# Match GLEAM to FLUXNET station coordinates and observation dates.
g <- g[date >= min(f$date) & date <= max(f$date)]
d <- merge(f, g, by = c('lon','lat','date'), all = TRUE)
d <- merge(s, d, by = c('lon','lat'), allow.cartesian = TRUE)
d <- d[, .(site_id, date, obs, sim)]
# Keep stations with at least one valid paired observation.
keep <- unique(d[is.finite(obs) & is.finite(sim), site_id])
stopifnot(length(keep) > 0)
s <- s[site_id %in% keep][order(site_id)]
d <- d[site_id %in% keep][order(site_id, date)]
stopifnot(!anyDuplicated(d, by = c('site_id','date')))
saveRDS(list(sites = s, data = d), file.path(app_dir, 'evap_data.rds'))
cat('Stations:', nrow(s), '\nRows:', nrow(d), '\n')
cat('Date range:', as.character(min(d$date)), 'to',
    as.character(max(d$date)), '\n')
print(head(d))
