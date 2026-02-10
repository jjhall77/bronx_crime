
library(here)
library(tidyverse)
library(janitor)
library(sf)
library(lubridate)


# Intersection proximity threshold (feet)
INTERSECTION_THRESHOLD <- 50

# Shooting / Shots Fired CHI weights - pulled from chi_harm_key in Section 2

# Target sample sizes
TARGET_NS <- c(100, 200, 400)

# --- Crime KY Codes ---
# CHI targeting: felony violent only
FELONY_VIOLENT_KY <- c(101, 105, 106)

# Broader reporting: all violent (felony + misd)
ALL_VIOLENT_KY <- c(101, 105, 106, 344)

# Outdoor location keywords
OUTSIDE_LOC_KEYWORDS <- c(
  "FRONT OF", "OPPOSITE OF", "OUTSIDE", "REAR OF",
  "STREET", "IN STREET", "SIDEWALK"
)

OUTSIDE_PREM_KEYWORDS <- c(
  "PARK", "STREET", "PUBLIC PLACE", "HIGHWAY",
  "BRIDGE", "SIDEWALK", "VACANT LOT",
  "PUBLIC HOUSING AREA", "OUTSIDE"
)

OUTSIDE_LOC_PATTERN  <- str_c(OUTSIDE_LOC_KEYWORDS, collapse = "|")
OUTSIDE_PREM_PATTERN <- str_c(OUTSIDE_PREM_KEYWORDS, collapse = "|")

# Crime labels for both targeting and reporting
CRIME_LABELS <- c(
  `101` = "Murder",
  `105` = "Robbery",
  `106` = "Felony Assault",
  `344` = "Misd Assault"
)




physical_blocks <- st_read(
  here("data", "physical_blocks.gpkg"), quiet = TRUE
) %>% st_transform(2263)
cat("  physical_blocks:", format(nrow(physical_blocks), big.mark = ","), "blocks\n")

physical_blocks_centroids <- physical_blocks %>% st_centroid()

intersection_nodes <- st_read(
  here("data", "intersection_nodes.gpkg"), quiet = TRUE
) %>% st_transform(2263)
cat("  intersection_nodes:", format(nrow(intersection_nodes), big.mark = ","), "nodes\n")

intersection_to_blocks <- readRDS(here("data", "intersection_to_blocks.rds"))
cat("  intersection_to_blocks:", format(nrow(intersection_to_blocks), big.mark = ","), "mappings\n")

nypp <- st_read(here("data", "nypp_25d"), quiet = TRUE) %>%
  st_transform(2263) %>%
  clean_names()
cat("  nypp:", nrow(nypp), "precincts\n")

nycha <- read_sf(here("data", "NYCHA_developments_public")) %>%
  clean_names() %>%
  st_set_crs(3857) %>%
  st_transform(2263) %>%
  filter(dwell_bldg > 3)
cat("  nycha (>3 buildings):", nrow(nycha), "developments\n")


#==============================================================================
# SECTION 3: LOAD COMPLAINT DATA
#==============================================================================

cat("\nLOADING COMPLAINT DATA...\n")
cat(strrep("-", 40), "\n")

complaints_current <- read_csv(
  here("data", "NYPD_Complaint_Data_Current_(Year_To_Date)_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))

complaints_historic <- read_csv(
  here("data", "NYPD_Complaint_Data_Historic_20251214.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa))

complaints_all <- bind_rows(complaints_historic, complaints_current) %>%
  #filter(!is.na(x_coord_cd), !is.na(y_coord_cd)) %>%
  #filter(x_coord_cd != 0, y_coord_cd != 0) %>%
  mutate(
    date = mdy(rpt_dt),
    loc_of_occur_desc = str_to_upper(coalesce(loc_of_occur_desc, "")),
    prem_typ_desc     = str_to_upper(coalesce(prem_typ_desc, "")),
    is_outdoor = str_detect(loc_of_occur_desc, OUTSIDE_LOC_PATTERN) |
      str_detect(prem_typ_desc, OUTSIDE_PREM_PATTERN),
    is_violent = ky_cd %in% ALL_VIOLENT_KY,
    is_felony_violent = ky_cd %in% FELONY_VIOLENT_KY
  )

cat("  Total complaints loaded:", format(nrow(complaints_all), big.mark = ","), "\n")
rm(complaints_current, complaints_historic)


#==============================================================================
# SECTION 5: LOAD SHOTS FIRED DATA
#==============================================================================

cat("\nLOADING SHOTS FIRED DATA...\n")
cat(strrep("-", 40), "\n")

shots_fired_since_2017 <- read_csv(
  here("data", "sf_since_2017.csv"), show_col_types = FALSE
) %>% clean_names()

shots_fired_new <- read_csv(
  here("data", "shots_fired_new.csv"), show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(date = mdy(rec_create_dt))

cutoff_date <- min(shots_fired_new$date, na.rm = TRUE)

sf_2017_std <- shots_fired_since_2017 %>%
  mutate(date = mdy(rpt_dt)) %>%
  filter(date < cutoff_date) %>%
  transmute(
    source = "shots_fired_since_2017",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(pct),
    x = as.numeric(x_coord_cd),
    y = as.numeric(y_coord_cd)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

sf_new_std <- shots_fired_new %>%
  filter(date >= cutoff_date) %>%
  transmute(
    source = "shots_fired_new",
    cmplnt_key = cmplnt_key,
    date   = as.Date(date),
    pct    = as.integer(cmplnt_pct_cd),
    x = as.numeric(x_coordinate_code),
    y = as.numeric(y_coordinate_code)
  ) %>%
  distinct(cmplnt_key, .keep_all = TRUE)

shots_fired_combined <- bind_rows(sf_2017_std, sf_new_std) %>%
  distinct(cmplnt_key, .keep_all = TRUE) %>%
  filter(!is.na(x), !is.na(y))

shots_fired_train <- shots_fired_combined %>%
  filter(date >= TRAIN_START & date <= TRAIN_END) %>%
  st_as_sf(coords = c("x", "y"), crs = 2263, remove = FALSE)

shots_fired_holdout <- shots_fired_combined %>%
  filter(date >= HOLDOUT_START & date <= HOLDOUT_END) %>%
  st_as_sf(coords = c("x", "y"), crs = 2263, remove = FALSE)

cat("  Shots fired training (2020-2024):", format(nrow(shots_fired_train), big.mark = ","), "\n")
cat("  Shots fired holdout (2025):      ", format(nrow(shots_fired_holdout), big.mark = ","), "\n")
rm(shots_fired_since_2017, shots_fired_new, sf_2017_std, sf_new_std,
   cutoff_date, shots_fired_combined)

#==============================================================================
# SECTION 6: LOAD FACILITY DATA & IDENTIFY EXCLUSIONS
#==============================================================================

cat("\nIDENTIFYING BLOCKS TO EXCLUDE...\n")
cat(strrep("-", 40), "\n")

nypd_precinct_locations_sf <- read_csv(
  here("data", "nypd_precinct_locations.csv"), show_col_types = FALSE
) %>%
  clean_names() %>%
  filter(!is.na(longitude), !is.na(latitude)) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
  st_transform(2263)

hospitals_sf <- read_csv(
  here("data", "Health_Facility_General_Information_20260115.csv"),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  filter(facility_county %in% c("Bronx", "Queens", "New York", "Richmond", "Kings")) %>%
  filter(description == "Hospital") %>%
  filter(!is.na(facility_latitude), !is.na(facility_longitude)) %>%
  st_as_sf(
    coords = c("facility_longitude", "facility_latitude"),
    crs = 4326, remove = FALSE
  ) %>%
  st_transform(2263)

precinct_block_ids <- physical_blocks$physical_id[
  st_nearest_feature(nypd_precinct_locations_sf, physical_blocks)
]

hospital_block_ids <- physical_blocks$physical_id[
  st_nearest_feature(hospitals_sf, physical_blocks)
]

nycha_buffer <- st_buffer(nycha, dist = 10)
nycha_adjacent_blocks <- physical_blocks %>%
  st_filter(nycha_buffer, .predicate = st_intersects) %>%
  pull(physical_id)

exclude_block_ids <- unique(c(
  precinct_block_ids, hospital_block_ids, nycha_adjacent_blocks
))

exclusion_summary <- tibble(
  reason = c("Precinct station house", "Hospital", "NYCHA adjacent", "Total unique"),
  n_blocks = c(
    length(unique(precinct_block_ids)),
    length(unique(hospital_block_ids)),
    length(unique(nycha_adjacent_blocks)),
    length(exclude_block_ids)
  )
)



#==============================================================================
# SECTION 7: CRIME ALLOCATION FUNCTION
#==============================================================================

cat("\nSETTING UP CRIME ALLOCATION...\n")
cat(strrep("-", 40), "\n")

allocate_crimes_to_blocks <- function(crime_sf,
                                      physical_blocks,
                                      intersection_nodes,
                                      intersection_to_blocks,
                                      threshold = INTERSECTION_THRESHOLD,
                                      value_col = NULL,
                                      verbose = FALSE) {
  n_crimes <- nrow(crime_sf)
  if (n_crimes == 0) {
    return(tibble(block_id = integer(), value = numeric()))
  }
  
  if (verbose) cat("    Allocating", format(n_crimes, big.mark = ","), "records...\n")
  
  if (!is.null(value_col)) {
    values <- crime_sf[[value_col]]
  } else {
    values <- rep(1, n_crimes)
  }
  
  nearest_node_idx <- st_nearest_feature(crime_sf, intersection_nodes)
  nearest_node_id  <- intersection_nodes$nodeid[nearest_node_idx]
  
  dist_to_intersection <- as.numeric(
    st_distance(crime_sf, intersection_nodes[nearest_node_idx, ], by_element = TRUE)
  )
  
  nearest_block_idx <- st_nearest_feature(crime_sf, physical_blocks)
  nearest_block_id  <- physical_blocks$physical_id[nearest_block_idx]
  
  crime_allocation <- tibble(
    crime_idx            = 1:n_crimes,
    value                = values,
    nearest_node_id      = nearest_node_id,
    dist_to_intersection = dist_to_intersection,
    nearest_block_id     = nearest_block_id,
    is_at_intersection   = dist_to_intersection <= threshold
  )
  
  intersection_crimes <- crime_allocation %>% filter(is_at_intersection)
  
  if (nrow(intersection_crimes) > 0) {
    intersection_split <- intersection_crimes %>%
      left_join(
        intersection_to_blocks %>% select(node_id, adjacent_blocks),
        by = c("nearest_node_id" = "node_id")
      ) %>%
      unnest(adjacent_blocks) %>%
      rename(block_id = adjacent_blocks) %>%
      group_by(crime_idx) %>%
      mutate(split_value = value / n()) %>%
      ungroup() %>%
      group_by(block_id) %>%
      summarise(value = sum(split_value), .groups = "drop")
  } else {
    intersection_split <- tibble(block_id = integer(), value = numeric())
  }
  
  non_intersection_crimes <- crime_allocation %>%
    filter(!is_at_intersection) %>%
    group_by(nearest_block_id) %>%
    summarise(value = sum(value), .groups = "drop") %>%
    rename(block_id = nearest_block_id)
  
  bind_rows(intersection_split, non_intersection_crimes) %>%
    group_by(block_id) %>%
    summarise(value = sum(value), .groups = "drop")
}

cat("  Allocation function defined (supports weighted allocation).\n")

