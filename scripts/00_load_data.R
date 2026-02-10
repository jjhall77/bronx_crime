###############################################################################
# 00_load_data.R — Bronx Crime Analysis: Data Loading & Prep
# ───────────────────────────────────────────────────────────────────────────
# Loads complaint, shooting, and spatial data; creates analysis-ready objects.
# Source this script at the top of every subsequent analysis script.
###############################################################################

library(here)
library(tidyverse)
library(janitor)
library(sf)
library(lubridate)
library(scales)

# ── File paths (update dates here only) ──────────────────────────────────────

COMPLAINTS_HISTORIC_FILE <- "NYPD_Complaint_Data_Historic_20260210.csv"
COMPLAINTS_CURRENT_FILE  <- "NYPD_Complaint_Data_Current_(Year_To_Date)_20260210.csv"
SHOOTINGS_HISTORIC_FILE  <- "NYPD_Shooting_Incident_Data_(Historic)_20251215.csv"
SHOOTINGS_CURRENT_FILE   <- "NYPD_Shooting_Incident_Data_(Year_To_Date)_20260209.csv"

# ── Theme for presentation-quality plots ─────────────────────────────────────

theme_bronx <- theme_minimal(base_size = 13, base_family = "sans") +
  theme(
    plot.title       = element_text(face = "bold", size = 16, margin = margin(b = 4)),
    plot.subtitle    = element_text(color = "grey30", size = 11, margin = margin(b = 10)),
    plot.caption     = element_text(color = "grey50", size = 8, hjust = 0,
                                    margin = margin(t = 10)),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.title       = element_text(size = 11),
    axis.text        = element_text(size = 10),
    legend.position  = "top",
    legend.title     = element_text(size = 10, face = "bold"),
    legend.text      = element_text(size = 9),
    strip.text       = element_text(face = "bold", size = 11),
    plot.margin      = margin(15, 15, 15, 15)
  )

theme_set(theme_bronx)

# ── Colour palettes ─────────────────────────────────────────────────────────

boro_colors <- c(
  "BRONX"         = "#E63946",
  "BROOKLYN"      = "#457B9D",
  "MANHATTAN"     = "#2A9D8F",
  "QUEENS"        = "#E9C46A",
  "STATEN ISLAND" = "#A8DADC"
)

crime_type_colors <- c(
  "Murder"          = "#E63946",
  "Rape"            = "#D4A017",
  "Robbery"         = "#457B9D",
  "Felony Assault"  = "#F77F00",
  "Burglary"        = "#2A9D8F",
  "Grand Larceny"   = "#6A4C93",
  "GLA"             = "#264653"
)

violent_property_colors <- c(
  "Violent" = "#E63946",
  "Property" = "#457B9D"
)

# ── Reference constants ─────────────────────────────────────────────────────

SEVEN_MAJOR_KY  <- c(101, 104, 105, 106, 107, 109, 110)
VIOLENT_KY      <- c(101, 104, 105, 106)
PROPERTY_KY     <- c(107, 109, 110)

CRIME_LABELS_7 <- c(
  
  `101` = "Murder",
  `104` = "Rape",
  `105` = "Robbery",
  `106` = "Felony Assault",
  `107` = "Burglary",
  `109` = "Grand Larceny",
  `110` = "GLA"
)

SNAPSHOT_YEARS <- c(2006, 2014, 2019, 2022, 2025)

BRONX_PCTS <- c(40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 52)

# Outdoor location keywords (for indoor/outdoor classification)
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

OUTPUT_DIR <- here("bronx_analysis", "output")
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

# ── Load complaint data ──────────────────────────────────────────────────────

cat("Loading complaint data...\n")

complaints_current <- read_csv(
  here("data", COMPLAINTS_CURRENT_FILE),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa),
         cmplnt_num  = as.character(cmplnt_num))

complaints_historic <- read_csv(
  here("data", COMPLAINTS_HISTORIC_FILE),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(housing_psa = as.character(housing_psa),
         cmplnt_num  = as.character(cmplnt_num))

complaints_all <- bind_rows(complaints_historic, complaints_current) %>%
  distinct(cmplnt_num, .keep_all = TRUE) %>%
  mutate(
    date    = mdy(rpt_dt),
    year    = year(date),
    ky_cd   = as.integer(ky_cd),
    pct     = as.integer(addr_pct_cd),
    is_seven_major    = ky_cd %in% SEVEN_MAJOR_KY,
    is_violent        = ky_cd %in% VIOLENT_KY,
    is_property       = ky_cd %in% PROPERTY_KY,
    crime_label       = CRIME_LABELS_7[as.character(ky_cd)],
    crime_label       = factor(crime_label,
                               levels = c("Murder","Rape","Robbery",
                                          "Felony Assault","Burglary",
                                          "Grand Larceny","GLA")),
    is_transit        = jurisdiction_code == 1,
    loc_of_occur_desc = str_to_upper(coalesce(loc_of_occur_desc, "")),
    prem_typ_desc     = str_to_upper(coalesce(prem_typ_desc, "")),
    is_outdoor        = str_detect(loc_of_occur_desc, OUTSIDE_LOC_PATTERN) |
      str_detect(prem_typ_desc, OUTSIDE_PREM_PATTERN),
    violent_property  = case_when(
      ky_cd %in% VIOLENT_KY  ~ "Violent",
      ky_cd %in% PROPERTY_KY ~ "Property",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(boro_nm != "(null)")

rm(complaints_current, complaints_historic)

cat("  Complaints loaded:", format(nrow(complaints_all), big.mark = ","), "\n")
cat("  Date range:", as.character(min(complaints_all$date, na.rm = TRUE)),
    "to", as.character(max(complaints_all$date, na.rm = TRUE)), "\n")


x <- complaints_all %>%
  filter(is.na(cmplnt_num))

# ── Bronx subset ─────────────────────────────────────────────────────────────

bronx_all <- complaints_all %>%
  filter(boro_nm == "BRONX")

cat("  Bronx complaints:", format(nrow(bronx_all), big.mark = ","), "\n")

# ── Load shooting data ───────────────────────────────────────────────────────

cat("Loading shooting data...\n")

shootings_historic <- read_csv(
  here("data", SHOOTINGS_HISTORIC_FILE),
  show_col_types = FALSE
) %>%
  clean_names() %>%
  mutate(statistical_murder_flag = as.character(statistical_murder_flag))

shootings_current <- read_csv(
  here("data", SHOOTINGS_CURRENT_FILE),
  show_col_types = FALSE
) %>%
  clean_names()

shootings_all <- bind_rows(shootings_historic, shootings_current) %>%
  mutate(
    date = mdy(occur_date),
    year = year(date)
  )

rm(shootings_historic, shootings_current)

bronx_shootings <- shootings_all %>%
  filter(boro == "BRONX")

cat("  Shootings loaded:", format(nrow(shootings_all), big.mark = ","), "\n")
cat("  Bronx shootings:", format(nrow(bronx_shootings), big.mark = ","), "\n")

# ── Helper: annualize partial year ───────────────────────────────────────────
# For 2025 YTD, we compute an annualized rate so it's comparable

max_date_2025 <- complaints_all %>%
  filter(year == 2025) %>%
  pull(date) %>%
  max(na.rm = TRUE)

days_in_2025 <- as.numeric(max_date_2025 - as.Date("2025-01-01")) + 1
annualize_factor_2025 <- 365 / days_in_2025

cat("  2025 data through:", as.character(max_date_2025),
    sprintf("(%.0f days, annualize factor: %.2f)\n", days_in_2025, annualize_factor_2025))

# ── Helper function: build annual counts with optional annualization ─────────

build_annual <- function(df, ..., annualize_current = TRUE) {
  grp_vars <- enquos(...)
  
  result <- df %>%
    filter(!is.na(year), year >= 2006) %>%
    count(year, !!!grp_vars, name = "n")
  
  if (annualize_current) {
    current_year <- max(result$year)
    result <- result %>%
      mutate(
        n_raw = n,
        n = if_else(year == current_year,
                    round(n * annualize_factor_2025),
                    n),
        is_annualized = year == current_year
      )
  }
  result
}

cat("\n✓ Data loaded. Ready for analysis.\n")
cat("  Objects: complaints_all, bronx_all, shootings_all, bronx_shootings\n")
cat("  Functions: build_annual()\n")
cat("  Constants: SEVEN_MAJOR_KY, VIOLENT_KY, PROPERTY_KY, CRIME_LABELS_7\n")
cat("  Theme: theme_bronx (auto-set)\n")

# ── Diagnostic: year range per crime type in Bronx ───────────────────────────
cat("\n  Bronx 7-major year ranges:\n")
bronx_all %>%
  filter(is_seven_major, !is.na(crime_label)) %>%
  group_by(crime_label) %>%
  summarise(min_yr = min(year, na.rm = TRUE),
            max_yr = max(year, na.rm = TRUE),
            n = n(), .groups = "drop") %>%
  print()