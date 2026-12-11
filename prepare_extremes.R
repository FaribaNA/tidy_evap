# Run from the tidy_evap project root, after prepare_data.R.
# Retain the original event flags; do not re-estimate thresholds.
library(data.table)
obj <- readRDS('evap_explorer/evap_data.rds')
sites <- as.data.table(obj$sites)
read_flags <- function(file, prefix) {
  d <- as.data.table(readRDS(file.path('data/processed', file)))
  stopifnot(all(c('lon','lat','date','value','extreme','evap_event') %in% names(d)))
  d <- d[, .(lon, lat, date = as.Date(date), value = as.numeric(value),
              extreme = as.logical(extreme), event = as.logical(evap_event))]
  d <- d[!is.na(date) & is.finite(lon) & is.finite(lat)]
  d[!is.finite(value) | value %in% c(-9999,-999,-6999),
    c('extreme','event') := list(NA, NA)]
  stopifnot(!anyDuplicated(d, by = c('lon','lat','date')))
  d <- merge(sites[, .(site_id, lon, lat)], d, by = c('lon','lat'),
             allow.cartesian = TRUE)
  d <- d[, .(site_id, date, extreme, event)]
  setnames(d, c('extreme','event'), paste0(prefix, c('_extreme','_event')))
  d
}
f <- read_flags('fluxnet_extreme_events_20000218_20221231.rds', 'obs')
g <- read_flags('gleam_extreme_events_20000218_20221231.rds', 'sim')
flags <- merge(f, g, by = c('site_id','date'), all = TRUE)
stopifnot(!anyDuplicated(flags, by = c('site_id','date')))
saveRDS(flags, 'evap_explorer/extreme_data.rds')
cat('Extreme flag rows:', nrow(flags), '\n')
print(summary(flags))
