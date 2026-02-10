###############################################################################
# 01_long_term_trends.R — Bronx Crime Trends 2006–2025
# ───────────────────────────────────────────────────────────────────────────
# Long-term trend lines for each of the 7 majors, violent vs property,
# snapshot comparisons (2006, 2014, 2019, 2022, 2025), and borough context.
###############################################################################

source(here::here("scripts","00_load_data.R"))

# =============================================================================
# 1A. BRONX 7 MAJORS — INDIVIDUAL CRIME TYPE TRENDS
# =============================================================================

bronx_7maj_annual <- bronx_all %>%
  filter(is_seven_major) %>%
  build_annual(crime_label)

# ── Faceted trend lines ──────────────────────────────────────────────────────

p1a <- ggplot(bronx_7maj_annual, aes(year, n)) +
  geom_line(aes(color = crime_label), linewidth = 1) +
  geom_point(
    data = bronx_7maj_annual %>% filter(year %in% SNAPSHOT_YEARS),
    aes(color = crime_label), size = 2.5
  ) +
  geom_text(
    data = bronx_7maj_annual %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = comma(n)), size = 2.8, vjust = -1, fontface = "bold"
  ) +
  facet_wrap(~ crime_label, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = crime_type_colors, guide = "none") +
  labs(
    title    = "Bronx: Seven Major Felony Trends, 2006–2025",
    subtitle = "Each crime type on its own scale · 2025 annualized from YTD",
    x = NULL, y = "Reported Incidents",
    caption  = "Source: NYPD Complaint Data (rpt_dt) | 2025 annualized"
  )
p1a
ggsave(file.path(OUTPUT_DIR, "01a_bronx_7maj_faceted.png"),
       p1a, width = 12, height = 10, dpi = 300, bg = "white")

# ── Single combined chart (indexed to 2006 = 100) ───────────────────────────

bronx_indexed <- bronx_7maj_annual %>%
  group_by(crime_label) %>%
  mutate(
    base_n = n[year == 2006],
    index  = n / base_n * 100
  ) %>%
  ungroup() %>%
  filter(!is.na(index))

p1b <- ggplot(bronx_indexed, aes(year, index, color = crime_label)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(
    data = bronx_indexed %>% filter(year %in% SNAPSHOT_YEARS),
    size = 2.5
  ) +
  annotate("text", x = 2006.5, y = 103, label = "2006 baseline",
           color = "grey50", size = 3, hjust = 0) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_color_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Indexed Crime Trends (2006 = 100)",
    subtitle = "Values above 100 = higher than 2006; below 100 = lower",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p1b
ggsave(file.path(OUTPUT_DIR, "01b_bronx_indexed_trends.png"),
       p1b, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 1C. VIOLENT vs PROPERTY AGGREGATE
# =============================================================================

bronx_vp <- bronx_all %>%
  filter(is_seven_major, !is.na(violent_property)) %>%
  build_annual(violent_property)

p1c <- ggplot(bronx_vp, aes(year, n, color = violent_property)) +
  geom_line(linewidth = 1.2) +
  geom_point(
    data = bronx_vp %>% filter(year %in% SNAPSHOT_YEARS),
    size = 3
  ) +
  geom_text(
    data = bronx_vp %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = comma(n)), size = 3, vjust = -1.3, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = violent_property_colors) +
  labs(
    title    = "Bronx: Violent vs Property Crime, 2006–2025",
    subtitle = "Violent = Murder + Rape + Robbery + Felony Assault | Property = Burglary + Grand Larceny + GLA",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p1c
ggsave(file.path(OUTPUT_DIR, "01c_bronx_violent_v_property.png"),
       p1c, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 1D. SNAPSHOT TABLE
# =============================================================================

snapshot_tbl <- bronx_7maj_annual %>%
  filter(year %in% SNAPSHOT_YEARS) %>%
  select(crime_label, year, n) %>%
  pivot_wider(names_from = year, values_from = n) %>%
  mutate(
    chg_06_to_19 = `2019` - `2006`,
    pct_06_to_19 = (`2019` - `2006`) / `2006` * 100,
    chg_19_to_25 = `2025` - `2019`,
    pct_19_to_25 = (`2025` - `2019`) / `2019` * 100,
    chg_06_to_25 = `2025` - `2006`,
    pct_06_to_25 = (`2025` - `2006`) / `2006` * 100
  )

cat("\n══════════════════════════════════════════════════════════════════\n")
cat("BRONX SNAPSHOT COMPARISON\n")
cat("══════════════════════════════════════════════════════════════════\n\n")
print(snapshot_tbl, width = Inf)

write_csv(snapshot_tbl, file.path(OUTPUT_DIR, "01d_bronx_snapshot_table.csv"))

# =============================================================================
# 1E. BOROUGH COMPARISON — 7 MAJORS TOTAL
# =============================================================================

boro_7maj <- complaints_all %>%
  filter(is_seven_major) %>%
  build_annual(boro_nm)

p1e <- ggplot(boro_7maj, aes(year, n, color = boro_nm)) +
  geom_line(linewidth = 1) +
  geom_point(
    data = boro_7maj %>% filter(year %in% SNAPSHOT_YEARS),
    size = 2
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Seven Major Felonies by Borough, 2006–2025",
    subtitle = "Total reported incidents per year",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p1e
ggsave(file.path(OUTPUT_DIR, "01e_boro_7maj_total.png"),
       p1e, width = 12, height = 7, dpi = 300, bg = "white")

# ── Borough indexed ──────────────────────────────────────────────────────────

boro_indexed <- boro_7maj %>%
  group_by(boro_nm) %>%
  mutate(index = n / n[year == 2006] * 100) %>%
  ungroup()

p1f <- ggplot(boro_indexed, aes(year, index, color = boro_nm)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Seven Major Felonies by Borough — Indexed (2006 = 100)",
    subtitle = "Shows relative change trajectory; Bronx highlighted in red",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p1f
ggsave(file.path(OUTPUT_DIR, "01f_boro_indexed.png"),
       p1f, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 1G. BOROUGH COMPARISON — BY CRIME TYPE (faceted)
# =============================================================================

boro_by_type <- complaints_all %>%
  filter(is_seven_major) %>%
  build_annual(boro_nm, crime_label)

p1g <- ggplot(boro_by_type, aes(year, n, color = boro_nm)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ crime_label, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = c(2006, 2014, 2019, 2025)) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Seven Major Felonies by Borough & Crime Type",
    subtitle = "Each panel on its own scale to show within-crime borough comparisons",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p1g
ggsave(file.path(OUTPUT_DIR, "01g_boro_by_crime_type.png"),
       p1g, width = 13, height = 11, dpi = 300, bg = "white")

# =============================================================================
# 1H. BRONX SHARE OF CITYWIDE
# =============================================================================

bronx_share <- complaints_all %>%
  filter(is_seven_major, !is.na(year), year >= 2006) %>%
  count(year, crime_label, boro_nm) %>%
  group_by(year, crime_label) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  filter(boro_nm == "BRONX")

p1h <- ggplot(bronx_share, aes(year, share, color = crime_label)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.2, linetype = "dotted", color = "grey60") +
  annotate("text", x = 2007, y = 0.205, label = "20% (population share ≈ 17%)",
           size = 3, color = "grey50", hjust = 0) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, NA)) +
  scale_color_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx Share of Citywide Seven Major Felonies",
    subtitle = "How much of each crime type occurs in the Bronx",
    x = NULL, y = "Share of Citywide Total", color = NULL,
    caption  = "Source: NYPD Complaint Data"
  )
p1h
ggsave(file.path(OUTPUT_DIR, "01h_bronx_share_citywide.png"),
       p1h, width = 12, height = 7, dpi = 300, bg = "white")

cat("\n✓ Script 01 complete. Outputs in", OUTPUT_DIR, "\n")

