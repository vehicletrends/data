source(here::here("data-raw", "scripts", "0setup.R"))
source(file.path(
  Sys.getenv('OSRM_LOCAL', '~/gh/research/osrm-local'),
  'R',
  'osrm-local.R'
))

# Finds the dealers within 30, 60 and 90 minutes' drive of every census
# tract, using the local OSRM builds in osrm-local (~/gh/research/osrm-local).
#
# Every tract is routed to every dealer that could possibly be within 90
# minutes, so the result is exact. The earlier version made single calls to
# the public OSRM server and binary-searched dealers sorted by straight-line
# distance, which assumed drive time always rises with straight-line distance.
#
# Routing takes hours, so run this detached:
#   caffeinate -i nohup Rscript data-raw/scripts/dealer-isochrone/1-dealer-isochrone.R > isochrone.log 2>&1 &
# Routes are cached, so a stopped run picks up where it left off.

time_thresholds <- c(30, 60, 90) # minutes
if (!isochrone_min %in% time_thresholds) {
  stop(
    "isochrone_min (",
    isochrone_min,
    ") is not in time_thresholds (",
    paste(time_thresholds, collapse = ", "),
    "). Add it to time_thresholds and re-run."
  )
}

# No dealer farther than this in a straight line can be within the largest
# threshold: 216 km in 90 minutes is 144 km/h as the crow flies
max_km <- max(time_thresholds) * 1.6 * 1.5

coords_dealer <- get_coords_dealer()
coords_tract <- as.data.table(get_coords_tract())

# Pairs ----

# Every tract-dealer pair within max_km, one state of tracts at a time to
# keep memory down. A box join finds the candidates, then the straight-line
# distance filters them. Dealers are routed by location, since several
# dealer IDs can share one.
dealer_locs <- unique(coords_dealer[, .(d_lat = lat_d, d_lng = lng_d)])
km_per_deg <- 111.32

pairs <- rbindlist(lapply(unique(coords_tract$state), function(s) {
  tr <- coords_tract[state == s]
  tr[, `:=`(
    lat_lo = lat_c - max_km / km_per_deg,
    lat_hi = lat_c + max_km / km_per_deg,
    lng_lo = lng_c - max_km / (km_per_deg * cos(lat_c * pi / 180)),
    lng_hi = lng_c + max_km / (km_per_deg * cos(lat_c * pi / 180))
  )]
  p <- dealer_locs[
    tr,
    on = .(d_lat >= lat_lo, d_lat <= lat_hi, d_lng >= lng_lo, d_lng <= lng_hi),
    .(GEOID, o_state = state, o_lat = lat_c, o_lng = lng_c,
      d_lat = x.d_lat, d_lng = x.d_lng),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]
  p[haversine_km(o_lat, o_lng, d_lat, d_lng) <= max_km]
}))

cat(
  "Tracts:", nrow(coords_tract),
  "| Dealer locations:", nrow(dealer_locs),
  "| Pairs within", max_km, "km:", format(nrow(pairs), big.mark = ","), "\n"
)

path_pairs <- here::here('data-local', 'isochrone_pairs.parquet')
write_parquet(pairs, path_pairs)
# The pairs take ~20 GB in memory, which the routing server needs
rm(pairs)
gc()

# Route ----

# Routes only the pairs not already in the shared cache
status <- system2(
  file.path(R.home('bin'), 'Rscript'),
  c('--no-init-file', file.path(osrm_repo, 'route.R'), shQuote(path_pairs))
)
if (status != 0) {
  stop("route.R did not finish; see its output above, then re-run")
}

# Dealers in each isochrone ----

# One state of tracts at a time, keeping only pairs within the largest
# threshold. A pair with no road between them (NA) is in no isochrone.
pairs_ds <- open_dataset(path_pairs)
times <- rbindlist(lapply(unique(coords_tract$state), function(s) {
  p <- pairs_ds %>%
    filter(o_state == s) %>%
    collect() %>%
    as.data.table()
  routes <- get_routes(p)[, .(o_key, d_key, duration_min, routed)]
  if (any(!routes$routed)) {
    stop(s, ": ", sum(!routes$routed), " pairs are not routed; re-run to retry them")
  }
  p[, `:=`(
    o_key = make_coord_key(o_lat, o_lng),
    d_key = make_coord_key(d_lat, d_lng)
  )]
  routes[p, on = .(o_key, d_key)][
    !is.na(duration_min) & duration_min <= max(time_thresholds),
    .(GEOID, lat_d = d_lat, lng_d = d_lng, duration_min)
  ]
}))

# Back from locations to dealer IDs
times <- times[
  coords_dealer,
  on = .(lat_d, lng_d),
  allow.cartesian = TRUE,
  nomatch = NULL
][, .(GEOID, dealer_id, duration_min)]
write_parquet(times, here::here('data-local', 'tract_dealer_times.parquet'))

for (time in time_thresholds) {
  times[duration_min <= time, .(GEOID, dealer_id)] %>%
    write_parquet(
      here::here('data-local', paste0('dealers_in_', time, '_min.parquet'))
    )
}

for (time in time_thresholds) {
  n <- times[duration_min <= time, .N, by = GEOID]
  cat(sprintf(
    "%d min: %d of %d tracts have a dealer; median %g dealers\n",
    time,
    nrow(n),
    nrow(coords_tract),
    median(n$N)
  ))
}
