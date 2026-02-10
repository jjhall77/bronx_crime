###############################################################################
# 06_transit_shootings.R — Bronx Transit Crime & Shooting Situation
# ───────────────────────────────────────────────────────────────────────────
# Transit crime (jurisdiction_code == 1) trends in the Bronx.
# Shooting overview (not shots fired — user specified no shots fired).
###############################################################################

#source(here::here("bronx_analysis", "00_load_data.R"))

# =============================================================================
# PART A: TRANSIT CRIME
# =============================================================================

cat("\n", strrep("=", 60), "\n")
cat("TRANSIT CRIME ANALYSIS (jurisdiction_code == 1)\n")
cat(strrep("=", 60), "\n")

# ── Bronx transit complaints ────────────────────────────────────────────────

bronx_transit <- bronx_all %>%
  filter(is_transit)

cat("Bronx transit complaints:", format(nrow(bronx_transit), big.mark = ","), "\n")

# ── 6A. Transit 7 Majors trend ──────────────────────────────────────────────

transit_7maj <- bronx_transit %>%
  filter(is_seven_major) %>%
  build_annual(crime_label)

p6a <- ggplot(transit_7maj, aes(year, n, color = crime_label)) +
  geom_line(linewidth = 1) +
  geom_point(
    data = transit_7maj %>% filter(year %in% SNAPSHOT_YEARS),
    size = 2.5
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx Transit Crime: Seven Major Felonies, 2006–2025",
    subtitle = "Jurisdiction code = 1 (Transit Bureau) · Individual crime types",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data (jurisdiction_code == 1) | 2025 annualized"
  )

ggsave(file.path(OUTPUT_DIR, "06a_transit_7maj_types.png"),
       p6a, width = 12, height = 7, dpi = 300, bg = "white")

# ── 6B. Transit total & indexed ─────────────────────────────────────────────

transit_total <- bronx_transit %>%
  filter(is_seven_major) %>%
  build_annual()

p6b <- ggplot(transit_total, aes(year, n)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = transit_total %>% filter(year %in% SNAPSHOT_YEARS),
    size = 3, color = "#E63946"
  ) +
  geom_text(
    data = transit_total %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = comma(n)), vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Bronx Transit: Total Seven Major Felonies, 2006–2025",
    subtitle = "Total transit crime volume with snapshot labels",
    x = NULL, y = "Reported Incidents",
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p6b
ggsave(file.path(OUTPUT_DIR, "06b_transit_total.png"),
       p6b, width = 11, height = 6, dpi = 300, bg = "white")

# ── 6C. Transit crime as share of all Bronx crime ───────────────────────────

transit_share <- bronx_all %>%
  filter(is_seven_major, !is.na(year), year >= 2006) %>%
  mutate(is_t = is_transit) %>%
  count(year, is_t, name = "n") %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  filter(is_t)

p6c <- ggplot(transit_share, aes(year, share)) +
  geom_line(linewidth = 1.1, color = "#457B9D") +
  geom_point(
    data = transit_share %>% filter(year %in% SNAPSHOT_YEARS),
    size = 3, color = "#457B9D"
  ) +
  geom_text(
    data = transit_share %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = percent(share, accuracy = 0.1)),
    vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(
    title    = "Transit Crime as Share of All Bronx Seven Major Felonies",
    subtitle = "How much of Bronx crime is on the transit system?",
    x = NULL, y = "Transit Share",
    caption  = "Source: NYPD Complaint Data"
  )
p6c
ggsave(file.path(OUTPUT_DIR, "06c_transit_share.png"),
       p6c, width = 11, height = 6, dpi = 300, bg = "white")

# ── 6D. Bronx transit vs other boroughs transit ─────────────────────────────

transit_boro <- complaints_all %>%
  filter(is_transit, is_seven_major) %>%
  build_annual(boro_nm)

p6d <- ggplot(transit_boro, aes(year, n, color = boro_nm)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Transit Crime (7 Majors) by Borough, 2006–2025",
    subtitle = "Borough comparison for transit-specific crime",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data (jurisdiction_code == 1) | 2025 annualized"
  )
p6d
ggsave(file.path(OUTPUT_DIR, "06d_transit_boro_comparison.png"),
       p6d, width = 12, height = 7, dpi = 300, bg = "white")

# ── Borough indexed ──────────────────────────────────────────────────────────

transit_boro_idx <- transit_boro %>%
  group_by(boro_nm) %>%
  mutate(
    base = n[year == min(year[n > 0])],
    index = n / base * 100
  ) %>%
  ungroup() %>%
  filter(is.finite(index))

# Use 2006 base where available
transit_boro_idx2 <- transit_boro %>%
  group_by(boro_nm) %>%
  filter(any(year == 2006 & n > 0)) %>%
  mutate(index = n / n[year == 2006] * 100) %>%
  ungroup()

p6d2 <- ggplot(transit_boro_idx2, aes(year, index, color = boro_nm)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Transit Crime Indexed (2006 = 100) by Borough",
    subtitle = "Relative change — which borough's transit crime grew most?",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p6d2
ggsave(file.path(OUTPUT_DIR, "06d2_transit_boro_indexed.png"),
       p6d2, width = 12, height = 7, dpi = 300, bg = "white")

# ── 6E. Transit PD descriptions ─────────────────────────────────────────────

transit_pd <- bronx_transit %>%
  filter(is_seven_major, year %in% c(2006, 2019, 2024)) %>%
  count(year, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg_19_24 = `2024` - `2019`, chg_06_24 = `2024` - `2006`) %>%
  arrange(desc(chg_19_24))

cat("\nTop transit PD desc changes (2019→2024):\n")
print(head(transit_pd, 15), width = Inf)

write_csv(transit_pd, file.path(OUTPUT_DIR, "06e_transit_pd_changes.csv"))

# ── 6F. Transit monthly recent ──────────────────────────────────────────────

transit_monthly <- bronx_transit %>%
  filter(is_seven_major, date >= as.Date("2022-01-01")) %>%
  mutate(month = floor_date(date, "month")) %>%
  count(month, name = "n")

p6f <- ggplot(transit_monthly, aes(month, n)) +
  geom_line(color = "#457B9D", linewidth = 0.9) +
  geom_smooth(method = "loess", span = 0.3, se = FALSE,
              color = "#E63946", linetype = "dashed", linewidth = 0.7) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y") +
  labs(
    title    = "Bronx Transit 7 Majors: Monthly Trend (2022–Present)",
    subtitle = "Solid = actual monthly; dashed = LOESS smoother",
    x = NULL, y = "Monthly Incidents",
    caption  = "Source: NYPD Complaint Data"
  )
p6f
ggsave(file.path(OUTPUT_DIR, "06f_transit_monthly.png"),
       p6f, width = 11, height = 6, dpi = 300, bg = "white")


# =============================================================================
# PART B: SHOOTINGS
# =============================================================================

cat("\n", strrep("=", 60), "\n")
cat("SHOOTING SITUATION\n")
cat(strrep("=", 60), "\n")

# ── Shooting data extent ────────────────────────────────────────────────────

cat("Shooting data range:",
    as.character(min(shootings_all$date, na.rm = TRUE)), "to",
    as.character(max(shootings_all$date, na.rm = TRUE)), "\n")

# ── Annualize for shootings ─────────────────────────────────────────────────

max_shooting_date_2025 <- shootings_all %>%
  filter(year == max(year, na.rm = TRUE)) %>%
  pull(date) %>%
  max(na.rm = TRUE)

max_shooting_year <- year(max_shooting_date_2025)
days_shooting_current <- as.numeric(max_shooting_date_2025 - as.Date(paste0(max_shooting_year, "-01-01"))) + 1
ann_factor_shoot <- 365 / days_shooting_current

build_annual_shoot <- function(df, ...) {
  grp_vars <- enquos(...)
  current_yr <- max(df$year, na.rm = TRUE)
  
  df %>%
    filter(!is.na(year)) %>%
    count(year, !!!grp_vars, name = "n") %>%
    mutate(
      n_raw = n,
      n = if_else(year == current_yr, round(n * ann_factor_shoot), n),
      is_annualized = (year == current_yr)
    )
}

# ── 6G. Bronx shootings trend ───────────────────────────────────────────────

bronx_shoot_annual <- build_annual_shoot(bronx_shootings)

p6g <- ggplot(bronx_shoot_annual, aes(year, n)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = bronx_shoot_annual %>% filter(year %in% c(2006, 2011, 2014, 2019, 2020, 2022, max(bronx_shoot_annual$year))),
    size = 3, color = "#E63946"
  ) +
  geom_text(
    data = bronx_shoot_annual %>% filter(year %in% c(2006, 2011, 2019, 2020, 2024, max(bronx_shoot_annual$year))),
    aes(label = comma(n)), vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = seq(2006, 2026, 2)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Bronx Shooting Incidents, 2006–Present",
    subtitle = "Victim-level shooting incidents (not shots fired)",
    x = NULL, y = "Shooting Incidents",
    caption  = sprintf("Source: NYPD Shooting Data | %d annualized from %s",
                        max_shooting_year, as.character(max_shooting_date_2025))
  )
p6g
ggsave(file.path(OUTPUT_DIR, "06g_bronx_shootings.png"),
       p6g, width = 12, height = 6, dpi = 300, bg = "white")

# ── 6H. Shootings by borough ────────────────────────────────────────────────

shoot_boro <- build_annual_shoot(shootings_all, boro)

p6h <- ggplot(shoot_boro, aes(year, n, color = boro)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(2006, 2026, 2)) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Shooting Incidents by Borough, 2006–Present",
    subtitle = "The COVID-era spike and recovery trajectory",
    x = NULL, y = "Shooting Incidents", color = NULL,
    caption  = "Source: NYPD Shooting Data | Current year annualized"
  )
p6h
ggsave(file.path(OUTPUT_DIR, "06h_shootings_boro.png"),
       p6h, width = 12, height = 7, dpi = 300, bg = "white")

# ── 6I. Shooting indexed ────────────────────────────────────────────────────

shoot_boro_idx <- shoot_boro %>%
  group_by(boro) %>%
  filter(any(year == 2006)) %>%
  mutate(index = n / n[year == 2006] * 100) %>%
  ungroup()

# Also use a pre-COVID base (2019)
shoot_boro_idx19 <- shoot_boro %>%
  group_by(boro) %>%
  filter(any(year == 2019)) %>%
  mutate(index = n / n[year == 2019] * 100) %>%
  ungroup()

p6i <- ggplot(shoot_boro_idx, aes(year, index, color = boro)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(2006, 2026, 2)) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Shootings Indexed (2006 = 100) by Borough",
    subtitle = "All boroughs well below 2006 — but how close did COVID get us?",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption  = "Source: NYPD Shooting Data"
  )
p6i
ggsave(file.path(OUTPUT_DIR, "06i_shootings_indexed.png"),
       p6i, width = 12, height = 7, dpi = 300, bg = "white")

# ── 6J. Bronx shootings by precinct ─────────────────────────────────────────

shoot_pct <- bronx_shootings %>%
  filter(precinct %in% BRONX_PCTS) %>%
  build_annual_shoot(precinct)

shoot_pct_snap <- shoot_pct %>%
  filter(year %in% c(2006, 2011, 2019, 2020, 2024)) %>%
  select(precinct, year, n) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_19_24 = `2024` - `2019`,
    ratio_to_2019 = round(`2024` / `2019`, 2)
  ) %>%
  arrange(desc(`2024`))

cat("\nBronx Shootings by Precinct (snapshot):\n")
print(shoot_pct_snap, width = Inf)

# ── 6K. Bronx shooting fatality rate ────────────────────────────────────────

bronx_fatal <- bronx_shootings %>%
  filter(!is.na(year)) %>%
  mutate(fatal = str_to_upper(statistical_murder_flag) == "TRUE" |
           statistical_murder_flag == "1") %>%
  group_by(year) %>%
  summarise(
    total = n(),
    fatal = sum(fatal, na.rm = TRUE),
    fatality_rate = fatal / total,
    .groups = "drop"
  )

p6k <- ggplot(bronx_fatal, aes(year)) +
  geom_col(aes(y = total), fill = "#457B9D", alpha = 0.4) +
  geom_col(aes(y = fatal), fill = "#E63946", alpha = 0.8) +
  geom_line(aes(y = fatality_rate * max(total)),
            color = "black", linewidth = 1) +
  scale_x_continuous(breaks = seq(2006, 2026, 2)) +
  scale_y_continuous(
    labels = comma,
    sec.axis = sec_axis(~ . / max(bronx_fatal$total),
                         labels = percent_format(accuracy = 1),
                         name = "Fatality Rate")
  ) +
  labs(
    title    = "Bronx Shootings: Volume and Fatality Rate",
    subtitle = "Blue bars = total incidents · Red = fatal · Line = fatality rate (right axis)",
    x = NULL, y = "Shooting Incidents",
    caption  = "Source: NYPD Shooting Data"
  )
p6k
ggsave(file.path(OUTPUT_DIR, "06k_bronx_shooting_fatality.png"),
       p6k, width = 12, height = 7, dpi = 300, bg = "white")

# ── Print shooting summary ──────────────────────────────────────────────────

cat("\n══════════════════════════════════════════════════════════════════\n")
cat("SHOOTING SITUATION SUMMARY\n")
cat("══════════════════════════════════════════════════════════════════\n")
cat("\nBronx annual shootings at key years:\n")
bronx_shoot_annual %>%
  filter(year %in% c(2006, 2011, 2014, 2019, 2020, 2021, 2022, 2023, 2024, max(year))) %>%
  print(width = Inf)

cat("\nBronx fatality data:\n")
bronx_fatal %>%
  filter(year %in% c(2006, 2011, 2019, 2020, 2024)) %>%
  print(width = Inf)

cat("\n✓ Script 06 complete.\n")

