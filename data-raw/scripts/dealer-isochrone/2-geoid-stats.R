source(here::here("data-raw", "scripts", "0setup.R"))

# Make initial count of all vehicles by dealer_id. Recount whenever
# listings.parquet is rebuilt; comment out to rerun the loop on the same counts
load_ds_prices() %>%
  # Drop national sellers: their one address doesn't locate their listings
  filter(dealer_n_states == 1) %>%
  count(
    dealer_id,
    inventory_type,
    listing_year,
    price_bin,
    powertrain,
    vehicle_type,
    make
  ) %>%
  write_parquet(here::here("data-local", "dealer_counts.parquet"))

# Make initial count of all vehicles by dealer_id
dealer_counts <- read_parquet(here::here(
  "data-local",
  "dealer_counts.parquet"
))
setDT(dealer_counts, key = 'dealer_id')

# Keep only the first and last years for size
# dealer_counts <- dealer_counts[listing_year %in% c(2018, 2025), ]

# Create output directories if they don't exist
counts_root <- 'data-local'
iso <- isochrone_min # Global var in 0setup.R
output_dir_hhi_pt <- file.path(counts_root, paste0("hhi_pt_", iso))
output_dir_hhi_vt <- file.path(counts_root, paste0("hhi_vt_", iso))
output_dir_hhi_pb <- file.path(counts_root, paste0("hhi_pb_", iso))
output_dir_p_pt <- file.path(counts_root, paste0("p_pt_", iso))
output_dir_p_vt <- file.path(counts_root, paste0("p_vt_", iso))
output_dir_p_pb <- file.path(counts_root, paste0("p_pb_", iso))
make_dir(output_dir_hhi_pt)
make_dir(output_dir_hhi_vt)
make_dir(output_dir_hhi_pb)
make_dir(output_dir_p_pt)
make_dir(output_dir_p_vt)
make_dir(output_dir_p_pb)

# Compute HHI for a given grouping variable and diversity variable
# totals: precomputed dt[, .(total = sum(n)), by = c(group, "inventory_type", "listing_year")]
get_hhi <- function(dt, group, var, totals) {
  counts <- dt[,
    .(n = sum(n)),
    by = c(group, "inventory_type", "listing_year", var)
  ]
  counts <- counts[totals, on = c(group, "inventory_type", "listing_year")]
  counts[,
    .(hhi = sum((n / total)^2)),
    by = c(group, "inventory_type", "listing_year")
  ]
}

# Compute HHI by a grouping variable (diversity of the other variables)
# group: one of "powertrain", "vehicle_type", "price_bin"
# Returns HHI for each of the other variables, merged into one data.table
all_vars <- c("make", "powertrain", "vehicle_type", "price_bin")
compute_hhi <- function(dt, group, geoid) {
  vars <- setdiff(all_vars, group)
  join_on <- c(group, "inventory_type", "listing_year")
  totals <- dt[, .(total = sum(n)), by = join_on]
  hhi <- get_hhi(dt, group, vars[1], totals)
  setnames(hhi, "hhi", paste0("hhi_", vars[1]))
  for (v in vars[-1]) {
    hhi_v <- get_hhi(dt, group, v, totals)
    setnames(hhi_v, "hhi", paste0("hhi_", v))
    hhi <- hhi[hhi_v, on = join_on]
  }
  hhi[, GEOID := geoid]
  return(hhi)
}

compute_p <- function(dt, group, geoid) {
  counts <- dt[,
    .(n = sum(n)),
    by = c(group, "inventory_type", "listing_year")
  ]
  counts[, total := sum(n), by = c("inventory_type", "listing_year")]
  counts[, p := (n / total)]
  counts[, GEOID := geoid]
  counts[, c("n", "total") := NULL]
  return(counts)
}

# Load dealer dataset for selected isochrone into memory as a keyed data.table
# to avoid ~84k individual parquet scans in the loop
dealers <- open_dataset(here::here(
  'data-local',
  paste0('dealers_in_', iso, '_min.parquet')
)) %>%
  collect() %>%
  as.data.table()
setkey(dealers, "GEOID")

# Get all unique GEOIDs from the tracts dataset
coords_tract <- get_coords_tract()
geoids <- coords_tract$GEOID

# Check for already processed GEOIDs
# Set force_reprocess = TRUE to reprocess all GEOIDs (overwrite existing)
# Set force_reprocess = FALSE to only process remaining GEOIDs (resume mode)
force_reprocess <- FALSE

# Get list of already processed GEOIDs
if (!force_reprocess && dir.exists(output_dir_hhi_pt)) {
  existing_partitions <- list.files(
    output_dir_hhi_pt,
    full.names = FALSE
  )
  existing_geoids <- gsub(".parquet", "", existing_partitions)

  print(paste("Found", length(existing_geoids), "already processed GEOIDs"))

  # Filter out already processed GEOIDs
  remaining_geoids <- setdiff(geoids, existing_geoids)
  print(paste("Remaining GEOIDs to process:", length(remaining_geoids)))
} else {
  remaining_geoids <- geoids
  existing_geoids <- character(0)
  print(
    "Starting fresh - no existing partitions found or force_reprocess = TRUE"
  )
}

# Process each remaining GEOID one at a time
total_geoids <- length(geoids)
cat('N geoids left:', length(remaining_geoids))

#  <- sample(remaining_geoids, 100)

start <- Sys.time()
for (i in seq_along(remaining_geoids)) {
  geoid <- remaining_geoids[i]

  # Get dealers for this GEOID
  dealer_ids <- dealers[GEOID == geoid, dealer_id]
  temp <- dealer_counts[dealer_id %in% dealer_ids, ]

  # Write HHI files
  write_parquet(
    compute_hhi(temp, "powertrain", geoid),
    file.path(output_dir_hhi_pt, paste0(geoid, '.parquet'))
  )
  write_parquet(
    compute_hhi(temp, "vehicle_type", geoid),
    file.path(output_dir_hhi_vt, paste0(geoid, '.parquet'))
  )
  write_parquet(
    compute_hhi(temp, "price_bin", geoid),
    file.path(output_dir_hhi_pb, paste0(geoid, '.parquet'))
  )

  # Write proportion files
  write_parquet(
    compute_p(temp, 'powertrain', geoid),
    file.path(output_dir_p_pt, paste0(geoid, '.parquet'))
  )
  write_parquet(
    compute_p(temp, 'vehicle_type', geoid),
    file.path(output_dir_p_vt, paste0(geoid, '.parquet'))
  )
  write_parquet(
    compute_p(temp, 'price_bin', geoid),
    file.path(output_dir_p_pb, paste0(geoid, '.parquet'))
  )
}
stop <- Sys.time()

# 5 hours

# Print elapsed time
elapsed_time <- as.numeric(stop - start, units = "secs")
cat("Total time:", elapsed_time, "seconds\n")

# Estimated total time:
(length(geoids) / length(remaining_geoids)) * elapsed_time / 3600

# Merge into single parquet files

# HHI files
open_dataset(output_dir_hhi_pt) %>%
  write_parquet(file.path(counts_root, paste0("hhi_pt_", iso, ".parquet")))

open_dataset(output_dir_hhi_vt) %>%
  write_parquet(file.path(counts_root, paste0("hhi_vt_", iso, ".parquet")))

open_dataset(output_dir_hhi_pb) %>%
  write_parquet(file.path(counts_root, paste0("hhi_pb_", iso, ".parquet")))

# Proportion files
open_dataset(output_dir_p_pt) %>%
  write_parquet(file.path(counts_root, paste0("p_pt_", iso, ".parquet")))

open_dataset(output_dir_p_vt) %>%
  write_parquet(file.path(counts_root, paste0("p_vt_", iso, ".parquet")))

open_dataset(output_dir_p_pb) %>%
  write_parquet(file.path(counts_root, paste0("p_pb_", iso, ".parquet")))
