# ==========================================================
# CLEAN AND GEOCODE CITY PAIRS ACROSS ALL EIGHT BATCHES
#
# No Ollama required.
# No online geocoding requests.
# Original batch outputs are not modified.
# ==========================================================

# Run once if needed:
# install.packages(c(
#   "dplyr", "readr", "stringi", "countrycode", "data.table"
# ))

rm(list = ls())
library(dplyr)
library(readr)
library(stringi)
library(countrycode)
library(data.table)

# ----------------------------------------------------------
# 1. Settings
# ----------------------------------------------------------

PROJECT_DIR <- paste0(
  "/Users/alexkucera/Library/CloudStorage/",
  "OneDrive-MichiganStateUniversity/",
  "Chandra WBE/LLM Project"
)

BATCH_ROOT <- file.path(PROJECT_DIR, "ollama_results2")

GEONAMES_ZIP <- file.path(
  PROJECT_DIR, "geonames", "cities1000.zip"
)

# FALSE: retain all city-to-city connections.
# TRUE: require both endpoints to have european == TRUE
# in the original cities.csv.
EUROPE_ONLY <- FALSE

OUTPUT_DIR <- file.path(
  PROJECT_DIR,
  paste0(
    "cleaned_city_pairs_",
    format(Sys.time(), "%Y%m%d_%H%M%S")
  )
)

starts <- seq(1L, 1601L, by = 100L)

BATCH_NAMES <- sprintf(
  "batch_%05d_%05d",
  starts,
  starts + 99L
)

BATCH_DIRS <- file.path(BATCH_ROOT, BATCH_NAMES)

# ----------------------------------------------------------
# 2. Validate inputs
# ----------------------------------------------------------

if (!file.exists(GEONAMES_ZIP)) {
  stop(
    "Missing local GeoNames database:\n", GEONAMES_ZIP,
    "\nDownload cities1000.zip from GeoNames and place it there."
  )
}

required_files <- unlist(lapply(
  BATCH_DIRS,
  function(folder) {
    file.path(folder, c("cities.csv", "connections.csv"))
  }
))

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files)) {
  stop(
    "Missing batch files:\n",
    paste(missing_files, collapse = "\n")
  )
}

if (dir.exists(OUTPUT_DIR)) {
  stop("Output directory already exists: ", OUTPUT_DIR)
}

dir.create(OUTPUT_DIR, recursive = TRUE)

# ----------------------------------------------------------
# 3. Helpers
# ----------------------------------------------------------

clean_text <- function(x) {
  x[is.na(x)] <- ""
  stri_trim_both(stri_replace_all_regex(x, "\\s+", " "))
}

# Case/accent/punctuation normalization for exact-name matching.
# No fuzzy matching is performed.
name_key <- function(x) {
  x <- clean_text(x)
  x <- stri_trans_general(x, "Latin-ASCII")
  x <- stri_trans_tolower(x)
  x <- stri_replace_all_regex(x, "[^\\p{L}\\p{N}]+", " ")
  clean_text(x)
}

collapse_values <- function(x) {
  x <- clean_text(as.character(x))
  paste(sort(unique(x[nzchar(x)])), collapse = " | ")
}

country_iso <- function(x) {
  countrycode(
    clean_text(x),
    origin = "country.name",
    destination = "iso2c",
    warn = FALSE,
    custom_match = c(
      "Kosovo" = "XK",
      "The Netherlands" = "NL",
      "the Netherlands" = "NL",
      "UK" = "GB",
      "England" = "GB",
      "Scotland" = "GB",
      "Wales" = "GB",
      "Northern Ireland" = "GB",
      "United Kingdom" = "GB"
    )
  )
}

country_label <- function(iso, original) {
  result <- countrycode(
    iso,
    origin = "iso2c",
    destination = "country.name",
    warn = FALSE,
    custom_match = c("XK" = "Kosovo")
  )
  
  bad <- is.na(result) | !nzchar(result)
  result[bad] <- clean_text(original[bad])
  result
}

read_batch <- function(filename) {
  bind_rows(lapply(seq_along(BATCH_DIRS), function(i) {
    x <- read_csv(
      file.path(BATCH_DIRS[i], filename),
      col_types = cols(.default = col_character()),
      show_col_types = FALSE,
      na = c("", "NA")
    )
    
    x$batch <- BATCH_NAMES[i]
    x
  }))
}

save_csv <- function(x, filename) {
  write_csv(x, file.path(OUTPUT_DIR, filename), na = "")
}

# ----------------------------------------------------------
# 4. Read and normalize batches
# ----------------------------------------------------------

edges <- read_batch("connections.csv")
cities <- read_batch("cities.csv")

required_edge_columns <- c(
  "document_id", "url",
  "from_city", "from_country",
  "to_city", "to_country",
  "from_location_type", "to_location_type",
  "connection_status", "relationship", "direction",
  "evidence_quote", "explanation"
)

required_city_columns <- c(
  "document_id", "city", "country",
  "location_type", "city_status", "european"
)

if (!all(required_edge_columns %in% names(edges))) {
  stop("connections.csv is missing required columns.")
}

if (!all(required_city_columns %in% names(cities))) {
  stop("cities.csv is missing required columns.")
}

edges <- edges |>
  mutate(
    across(
      c(from_city, from_country, to_city, to_country),
      clean_text
    ),
    from_iso = country_iso(from_country),
    to_iso = country_iso(to_country),
    from_country = country_label(from_iso, from_country),
    to_country = country_label(to_iso, to_country),
    from_name_key = name_key(from_city),
    to_name_key = name_key(to_city),
    from_key = paste(
      coalesce(from_iso, paste0("unmapped:", name_key(from_country))),
      from_name_key,
      sep = "::"
    ),
    to_key = paste(
      coalesce(to_iso, paste0("unmapped:", name_key(to_country))),
      to_name_key,
      sep = "::"
    ),
    record_id = sprintf("record_%07d", row_number())
  )

cities <- cities |>
  mutate(
    city = clean_text(city),
    country = clean_text(country),
    iso = country_iso(country),
    location_key = paste(
      coalesce(iso, paste0("unmapped:", name_key(country))),
      name_key(city),
      sep = "::"
    )
  )

city_metadata <- cities |>
  filter(tolower(clean_text(location_type)) == "city") |>
  group_by(batch, document_id, location_key) |>
  summarise(
    city_status_document = collapse_values(city_status),
    european_document = case_when(
      any(tolower(european) == "true", na.rm = TRUE) &
        any(tolower(european) == "false", na.rm = TRUE) ~ NA,
      any(tolower(european) == "true", na.rm = TRUE) ~ TRUE,
      any(tolower(european) == "false", na.rm = TRUE) ~ FALSE,
      TRUE ~ NA
    ),
    .groups = "drop"
  )

edges <- edges |>
  left_join(
    city_metadata |>
      rename(
        from_key = location_key,
        from_city_status_document = city_status_document,
        from_european = european_document
      ),
    by = c("batch", "document_id", "from_key")
  ) |>
  left_join(
    city_metadata |>
      rename(
        to_key = location_key,
        to_city_status_document = city_status_document,
        to_european = european_document
      ),
    by = c("batch", "document_id", "to_key")
  ) |>
  mutate(
    exclusion_reason = case_when(
      tolower(clean_text(from_location_type)) != "city" |
        tolower(clean_text(to_location_type)) != "city" ~
        "non_city_endpoint",
      
      !nzchar(from_city) | !nzchar(to_city) |
        !nzchar(from_country) | !nzchar(to_country) ~
        "missing_city_or_country",
      
      from_key == to_key ~ "self_pair",
      
      EUROPE_ONLY &
        (!(from_european %in% TRUE) |
           !(to_european %in% TRUE)) ~
        "not_both_confirmed_european_in_extraction",
      
      TRUE ~ ""
    )
  )

save_csv(
  filter(edges, exclusion_reason != ""),
  "excluded_connections.csv"
)

edges <- filter(edges, exclusion_reason == "")

if (!nrow(edges)) {
  stop(
    "No eligible city-to-city connections. See excluded_connections.csv."
  )
}

# ----------------------------------------------------------
# 5. Create unique location lookup
# ----------------------------------------------------------

locations <- bind_rows(
  edges |>
    transmute(
      location_key = from_key,
      city = from_city,
      country = from_country,
      iso = from_iso,
      name_key = from_name_key
    ),
  edges |>
    transmute(
      location_key = to_key,
      city = to_city,
      country = to_country,
      iso = to_iso,
      name_key = to_name_key
    )
) |>
  distinct(location_key, .keep_all = TRUE) |>
  mutate(location_label = paste(city, country, sep = ", "))

# ----------------------------------------------------------
# 6. Read local GeoNames database
# ----------------------------------------------------------

message("Reading local GeoNames database...")

read_geonames <- function(zip_path) {
  temp_dir <- tempfile("geonames_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  
  members <- unzip(zip_path, list = TRUE)$Name
  member <- members[basename(members) == "cities1000.txt"]
  
  if (length(member) != 1L) {
    stop("The ZIP must contain cities1000.txt.")
  }
  
  unzip(zip_path, files = member, exdir = temp_dir)
  
  fread(
    file.path(temp_dir, member),
    sep = "\t",
    header = FALSE,
    quote = "",
    fill = TRUE,
    encoding = "UTF-8",
    colClasses = "character",
    showProgress = FALSE
  )
}

geo <- read_geonames(GEONAMES_ZIP)

if (ncol(geo) != 19L) {
  stop("Unexpected GeoNames format: expected 19 columns.")
}

setnames(geo, c(
  "geoname_id", "name", "ascii_name", "alternate_names",
  "latitude", "longitude", "feature_class", "feature_code",
  "iso", "cc2", "admin1", "admin2", "admin3", "admin4",
  "population", "elevation", "dem", "timezone",
  "modification_date"
))

geo <- geo[
  feature_class == "P" &
    iso %in% unique(na.omit(locations$iso))
]

geo[, latitude := as.numeric(latitude)]
geo[, longitude := as.numeric(longitude)]

# Names and alternate names, restricted to requested country/name keys.
wanted <- as.data.table(locations |>
                          filter(!is.na(iso)) |>
                          distinct(iso, name_key))

aliases <- geo[, .(
  alias = unique(c(
    name,
    ascii_name,
    unlist(strsplit(
      ifelse(is.na(alternate_names), "", alternate_names),
      ",",
      fixed = TRUE
    ))
  ))
), by = .(geoname_id, iso)]

aliases[, name_key := name_key(alias)]
aliases <- unique(
  aliases[nzchar(name_key), .(geoname_id, iso, name_key)]
)

aliases <- merge(
  aliases,
  wanted,
  by = c("iso", "name_key"),
  all = FALSE
)

candidate_reference <- merge(
  aliases,
  geo[, .(
    geoname_id,
    geonames_name = name,
    latitude,
    longitude,
    feature_code,
    admin1,
    admin2,
    population
  )],
  by = "geoname_id",
  all.x = TRUE
)

candidates <- locations |>
  filter(!is.na(iso)) |>
  inner_join(
    as_tibble(candidate_reference),
    by = c("iso", "name_key")
  ) |>
  distinct(location_key, geoname_id, .keep_all = TRUE)

candidate_counts <- candidates |>
  count(location_key, name = "candidate_count")

single_matches <- candidates |>
  semi_join(
    filter(candidate_counts, candidate_count == 1L),
    by = "location_key"
  ) |>
  select(
    location_key, geoname_id, geonames_name,
    latitude, longitude, feature_code, admin1, admin2
  )

locations <- locations |>
  left_join(candidate_counts, by = "location_key") |>
  mutate(candidate_count = coalesce(candidate_count, 0L)) |>
  left_join(single_matches, by = "location_key") |>
  mutate(
    geocode_status = case_when(
      is.na(iso) ~ "unrecognized_country",
      candidate_count == 0L ~ "not_found",
      candidate_count == 1L ~ "matched_unique_name",
      TRUE ~ "ambiguous"
    )
  )

save_csv(locations, "locations_geocoded.csv")

save_csv(
  filter(locations, geocode_status != "matched_unique_name"),
  "locations_needing_review.csv"
)

save_csv(
  candidates |>
    semi_join(
      filter(locations, candidate_count > 1L),
      by = "location_key"
    ),
  "ambiguous_geocoding_candidates.csv"
)

# ----------------------------------------------------------
# 7. Attach coordinates to original connection records
# ----------------------------------------------------------

lookup <- locations |>
  select(
    location_key,
    location_label,
    geoname_id,
    latitude,
    longitude,
    geocode_status
  )

edges <- edges |>
  left_join(
    lookup |>
      rename_with(~ paste0("from_", .x), -location_key) |>
      rename(from_key = location_key),
    by = "from_key"
  ) |>
  left_join(
    lookup |>
      rename_with(~ paste0("to_", .x), -location_key) |>
      rename(to_key = location_key),
    by = "to_key"
  )

# Use GeoNames IDs when available so recognized aliases collapse
# to the same endpoint. Otherwise retain normalized input keys.
edges <- edges |>
  mutate(
    from_entity = if_else(
      !is.na(from_geoname_id),
      paste0("geonames:", from_geoname_id),
      paste0("input:", from_key)
    ),
    to_entity = if_else(
      !is.na(to_geoname_id),
      paste0("geonames:", to_geoname_id),
      paste0("input:", to_key)
    )
  )

# Different aliases may resolve to the same city.
resolved_self_pairs <- filter(edges, from_entity == to_entity)

save_csv(
  resolved_self_pairs,
  "excluded_same_city_after_geocoding.csv"
)

edges <- filter(edges, from_entity != to_entity)

# Canonical ordering makes A-B and B-A the same pair.
edges <- edges |>
  mutate(
    swap = from_entity > to_entity,
    city_a_id = if_else(swap, to_entity, from_entity),
    city_b_id = if_else(swap, from_entity, to_entity),
    
    city_a = if_else(
      swap, to_location_label, from_location_label
    ),
    city_b = if_else(
      swap, from_location_label, to_location_label
    ),
    
    city_a_latitude = if_else(
      swap, to_latitude, from_latitude
    ),
    city_a_longitude = if_else(
      swap, to_longitude, from_longitude
    ),
    city_b_latitude = if_else(
      swap, from_latitude, to_latitude
    ),
    city_b_longitude = if_else(
      swap, from_longitude, to_longitude
    ),
    
    city_a_geocode_status = if_else(
      swap, to_geocode_status, from_geocode_status
    ),
    city_b_geocode_status = if_else(
      swap, from_geocode_status, to_geocode_status
    )
  )

# ----------------------------------------------------------
# 8. Unique undirected pairs, with provenance summaries
# ----------------------------------------------------------

pairs <- edges |>
  group_by(city_a_id, city_b_id) |>
  summarise(
    city_a = first(city_a),
    city_b = first(city_b),
    
    city_a_latitude = first(city_a_latitude),
    city_a_longitude = first(city_a_longitude),
    city_b_latitude = first(city_b_latitude),
    city_b_longitude = first(city_b_longitude),
    
    city_a_geocode_status = first(city_a_geocode_status),
    city_b_geocode_status = first(city_b_geocode_status),
    
    extraction_record_count = n(),
    source_url_count = n_distinct(
      url[!is.na(url) & nzchar(url)]
    ),
    
    document_references = collapse_values(
      paste(batch, document_id, sep = "/")
    ),
    source_urls = collapse_values(url),
    batches = collapse_values(batch),
    
    relationships = collapse_values(relationship),
    connection_statuses = collapse_values(connection_status),
    
    has_inferred_unverified = any(
      connection_status == "inferred_unverified",
      na.rm = TRUE
    ),
    
    has_evidence_supported = any(
      connection_status == "evidence_supported",
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  arrange(city_a, city_b) |>
  mutate(
    pair_id = sprintf("pair_%06d", row_number()),
    both_geocoded =
      city_a_geocode_status == "matched_unique_name" &
      city_b_geocode_status == "matched_unique_name",
    .before = 1
  )

edges <- edges |>
  left_join(
    select(pairs, city_a_id, city_b_id, pair_id),
    by = c("city_a_id", "city_b_id")
  )

# ----------------------------------------------------------
# 8b. Keep pairs with BOTH endpoints inside geographic bounds
# ----------------------------------------------------------

# Coordinate-based filter applied after geocoding.
# Approximate study-area bounds, NOT an exact European boundary.
EUROPE_LAT_MIN <- 35
EUROPE_LAT_MAX <- 72
EUROPE_LON_MIN <- -25
EUROPE_LON_MAX <- 45

within_europe_bounds <- function(lat, lon) {
  is.finite(lat) &
    is.finite(lon) &
    dplyr::between(lat, EUROPE_LAT_MIN, EUROPE_LAT_MAX) &
    dplyr::between(lon, EUROPE_LON_MIN, EUROPE_LON_MAX)
}

# Preserve all pairs and evidence before geographic filtering.
pairs_all <- pairs
edges_all <- edges

pairs_checked <- pairs_all |>
  mutate(
    city_a_in_europe_bounds = within_europe_bounds(
      city_a_latitude, city_a_longitude
    ),
    city_b_in_europe_bounds = within_europe_bounds(
      city_b_latitude, city_b_longitude
    ),
    geography_filter_status = case_when(
      !both_geocoded ~ "missing_or_ambiguous_geocoding",
      
      !city_a_in_europe_bounds |
        !city_b_in_europe_bounds ~
        "one_or_both_endpoints_outside_bounds",
      
      TRUE ~ "retained"
    )
  )

# Preserve unresolved pairs for manual review.
save_csv(
  filter(
    pairs_checked,
    geography_filter_status == "missing_or_ambiguous_geocoding"
  ),
  "city_pairs_needing_geocoding_review.csv"
)

# Preserve geocoded pairs excluded by the geographic bounds.
save_csv(
  filter(
    pairs_checked,
    geography_filter_status ==
      "one_or_both_endpoints_outside_bounds"
  ),
  "city_pairs_excluded_geography.csv"
)

# Optional audit files: all pairs and evidence before filtering.
save_csv(pairs_checked, "city_pairs_all_before_geography_filter.csv")
save_csv(edges_all, "connection_evidence_all_before_geography_filter.csv")

# Keep only pairs where both cities pass the coordinate filter.
pairs <- pairs_checked |>
  filter(geography_filter_status == "retained")

# Keep evidence only for retained pairs.
edges <- edges_all |>
  semi_join(
    select(pairs, pair_id),
    by = "pair_id"
  )

# ----------------------------------------------------------
# 9. Save outputs
# ----------------------------------------------------------

# ----------------------------------------------------------
# 9. Save outputs
# ----------------------------------------------------------

# Both files now contain only pairs passing the bounds filter.
# Every retained pair is fully geocoded, so their rows are identical.
save_csv(pairs, "city_pairs_unique.csv")
save_csv(pairs, "city_pairs_geocoded.csv")

# Evidence for retained pairs only.
# Original direction and provenance remain unchanged.
save_csv(edges, "connection_evidence.csv")

summary_table <- tibble(
  metric = c(
    "batch_folders",
    "eligible_connection_records_before_geography_filter",
    "unique_city_pairs_before_geography_filter",
    "fully_geocoded_pairs_before_geography_filter",
    "pairs_needing_geocoding_review",
    "pairs_excluded_outside_geographic_bounds",
    "retained_connection_records",
    "retained_city_pairs_within_geographic_bounds",
    "unique_input_locations",
    "locations_matched_uniquely",
    "locations_needing_review"
  ),
  value = c(
    length(BATCH_DIRS),
    nrow(edges_all),
    nrow(pairs_all),
    sum(pairs_all$both_geocoded),
    sum(
      pairs_checked$geography_filter_status ==
        "missing_or_ambiguous_geocoding"
    ),
    sum(
      pairs_checked$geography_filter_status ==
        "one_or_both_endpoints_outside_bounds"
    ),
    nrow(edges),
    nrow(pairs),
    nrow(locations),
    sum(locations$geocode_status == "matched_unique_name"),
    sum(locations$geocode_status != "matched_unique_name")
  )
)

save_csv(summary_table, "cleaning_summary.csv")

writeLines(
  capture.output(sessionInfo()),
  file.path(OUTPUT_DIR, "session_info.txt")
)

print(summary_table)

message(
  "\nFinished.\nOutput directory:\n",
  OUTPUT_DIR
)
