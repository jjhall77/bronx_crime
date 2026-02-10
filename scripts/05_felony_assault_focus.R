###############################################################################
# 05_felony_assault_focus.R — Bronx Felony Assault Deep Dive
# ───────────────────────────────────────────────────────────────────────────
# Felony Assault (KY 106) has been the Bronx's signature crime trend.
# PD descriptions, premises, temporal patterns, precinct breakdown.
###############################################################################

source(here::here("bronx_analysis", "00_load_data.R"))

FA_KY <- 106

fa_bronx <- bronx_all %>%
  filter(ky_cd == FA_KY)

cat("Bronx Felony Assault records:", format(nrow(fa_bronx), big.mark = ","), "\n")

# =============================================================================
# 5A. FELONY ASSAULT TREND — BRONX vs OTHER BOROUGHS
# =============================================================================

fa_all_boro <- complaints_all %>%
  filter(ky_cd == FA_KY) %>%
  build_annual(boro_nm)

p5a <- ggplot(fa_all_boro, aes(year, n, color = boro_nm)) +
  geom_line(linewidth = 1) +
  geom_point(
    data = fa_all_boro %>% filter(year %in% SNAPSHOT_YEARS),
    size = 2.5
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Felony Assault by Borough, 2006–2025",
    subtitle = "Bronx trajectory vs rest of city",
    x = NULL, y = "Reported Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p5a
ggsave(file.path(OUTPUT_DIR, "05a_fa_boro_comparison.png"),
       p5a, width = 12, height = 7, dpi = 300, bg = "white")

# ── Indexed ──────────────────────────────────────────────────────────────────

fa_indexed <- fa_all_boro %>%
  group_by(boro_nm) %>%
  mutate(index = n / n[year == 2006] * 100) %>%
  ungroup()

p5a2 <- ggplot(fa_indexed, aes(year, index, color = boro_nm)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_color_manual(values = boro_colors) +
  labs(
    title    = "Felony Assault Indexed (2006 = 100) by Borough",
    subtitle = "Which borough diverged most?",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p5a2
ggsave(file.path(OUTPUT_DIR, "05a2_fa_indexed_boro.png"),
       p5a2, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 5B. PD DESCRIPTION BREAKDOWN — WHAT KIND OF FELONY ASSAULTS?
# =============================================================================

fa_pd <- fa_bronx %>%
  filter(!is.na(year), year >= 2006) %>%
  count(year, pd_desc, name = "n") %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

# Top PD descriptions
top_fa_pd <- fa_pd %>%
  group_by(pd_desc) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  slice_max(total, n = 8) %>%
  pull(pd_desc)

fa_pd_top <- fa_pd %>%
  mutate(pd_desc_grouped = if_else(pd_desc %in% top_fa_pd, pd_desc, "Other"))

fa_pd_summary <- fa_pd_top %>%
  group_by(year, pd_desc_grouped) %>%
  summarise(n = sum(n), .groups = "drop")

p5b <- ggplot(fa_pd_summary, aes(year, n, fill = pd_desc_grouped)) +
  geom_area(alpha = 0.85) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Bronx Felony Assault: PD Description Composition, 2006–2025",
    subtitle = "Which subcategories are growing?",
    x = NULL, y = "Incidents", fill = "PD Description",
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  ) +
  theme(legend.position = "bottom") +
  guides(fill = guide_legend(ncol = 2))
p5b
ggsave(file.path(OUTPUT_DIR, "05b_fa_pd_composition.png"),
       p5b, width = 13, height = 8, dpi = 300, bg = "white")

# ── PD desc changes: biggest movers ─────────────────────────────────────────

fa_pd_change <- fa_bronx %>%
  filter(year %in% c(2006, 2014, 2019, 2024)) %>%
  count(year, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06_24 = `2024` - `2006`,
    chg_19_24 = `2024` - `2019`
  ) %>%
  arrange(desc(chg_06_24))

cat("\nFelony Assault PD Description Changes (top 10 by 2006→2024):\n")
print(head(fa_pd_change, 10), width = Inf)

p5b2 <- ggplot(head(fa_pd_change, 10),
               aes(reorder(str_wrap(pd_desc, 35), chg_06_24), chg_06_24)) +
  geom_col(fill = "#F77F00", width = 0.7) +
  geom_text(aes(label = sprintf("%+d", chg_06_24)),
            hjust = if_else(head(fa_pd_change, 10)$chg_06_24 >= 0, -0.1, 1.1),
            size = 3.5, fontface = "bold") +
  coord_flip() +
  labs(
    title    = "Bronx Felony Assault: Biggest Movers by PD Desc (2006 → 2024)",
    x = NULL, y = "Change in Annual Count",
    caption  = "Source: NYPD Complaint Data"
  )
p5b2
ggsave(file.path(OUTPUT_DIR, "05b2_fa_pd_movers.png"),
       p5b2, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 5C. PREMISE TYPE ANALYSIS — WHERE DO FELONY ASSAULTS HAPPEN?
# =============================================================================

fa_prem <- fa_bronx %>%
  filter(!is.na(year), year >= 2006) %>%
  mutate(prem_typ_desc = str_to_upper(coalesce(prem_typ_desc, "UNKNOWN"))) %>%
  count(year, prem_typ_desc, name = "n")

top_prems <- fa_prem %>%
  group_by(prem_typ_desc) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  slice_max(total, n = 8) %>%
  pull(prem_typ_desc)

fa_prem_top <- fa_prem %>%
  mutate(prem = if_else(prem_typ_desc %in% top_prems, prem_typ_desc, "OTHER")) %>%
  group_by(year, prem) %>%
  summarise(n = sum(n), .groups = "drop")

p5c <- ggplot(fa_prem_top, aes(year, n, color = prem)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Bronx Felony Assault by Premise Type, 2006–2025",
    subtitle = "Where felony assaults occur — shifts in location type over time",
    x = NULL, y = "Incidents", color = "Premise",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(legend.position = "right")
p5c
ggsave(file.path(OUTPUT_DIR, "05c_fa_premise.png"),
       p5c, width = 13, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 5D. FELONY ASSAULT BY PRECINCT
# =============================================================================

fa_pct <- fa_bronx %>%
  filter(pct %in% BRONX_PCTS) %>%
  build_annual(pct)

fa_pct_snap <- fa_pct %>%
  filter(year %in% c(2006, 2019, 2024)) %>%
  select(pct, year, n) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06 = `2024` - `2006`,
    pct_chg_06 = chg_06 / `2006` * 100,
    chg_19 = `2024` - `2019`,
    pct_chg_19 = chg_19 / `2019` * 100
  ) %>%
  arrange(desc(pct_chg_06))

cat("\nFelony Assault by Precinct (2006 vs 2024):\n")
print(fa_pct_snap, width = Inf)

p5d <- ggplot(fa_pct_snap,
              aes(reorder(factor(pct), pct_chg_06), pct_chg_06)) +
  geom_col(aes(fill = pct_chg_06 > 0), width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%+.0f%%\n(%+d)", pct_chg_06, chg_06)),
            hjust = if_else(fa_pct_snap$pct_chg_06 >= 0, -0.05, 1.05),
            size = 3, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(
    title    = "Bronx Felony Assault: % Change by Precinct (2006 - 2024)",
    subtitle = "Absolute change shown in parentheses",
    x = "Precinct", y = "% Change from 2006",
    caption  = "Source: NYPD Complaint Data"
  )
p5d
ggsave(file.path(OUTPUT_DIR, "05d_fa_precinct_change.png"),
       p5d, width = 11, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 5E. TEMPORAL PATTERNS — HOUR OF DAY & DAY OF WEEK
# =============================================================================

fa_temporal <- fa_bronx %>%
  filter(year %in% c(2006, 2014, 2019, 2024)) %>%
  mutate(
    hour = hour(cmplnt_fr_tm),
    dow  = wday(date, label = TRUE, abbr = TRUE)
  ) %>%
  filter(!is.na(hour))

# Hour of day
fa_hourly <- fa_temporal %>%
  count(year, hour, name = "n") %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p5e <- ggplot(fa_hourly, aes(hour, share, color = factor(year))) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title    = "Bronx Felony Assault: Hour-of-Day Distribution",
    subtitle = "Has the temporal pattern shifted?",
    x = "Hour of Day", y = "Share of Daily Incidents", color = "Year",
    caption  = "Source: NYPD Complaint Data"
  )
p5e
ggsave(file.path(OUTPUT_DIR, "05e_fa_hourly.png"),
       p5e, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# 5F. VICTIM & SUSPECT DEMOGRAPHICS
# =============================================================================

fa_demo <- fa_bronx %>%
  filter(year %in% c(2006, 2014, 2019, 2024)) %>%
  select(year, vic_age_group, vic_sex, vic_race) %>%
  filter(vic_age_group != "(null)", vic_sex != "(null)", vic_race != "(null)")

# Age group shifts
fa_age <- fa_demo %>%
  count(year, vic_age_group, name = "n") %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p5f <- ggplot(fa_age, aes(factor(year), share, fill = vic_age_group)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent) +
  scale_fill_brewer(palette = "YlOrRd") +
  labs(
    title    = "Bronx Felony Assault: Victim Age Distribution",
    subtitle = "Snapshot years — shifting demographics?",
    x = NULL, y = "Share", fill = "Age Group",
    caption  = "Source: NYPD Complaint Data"
  )
p5f
ggsave(file.path(OUTPUT_DIR, "05f_fa_victim_age.png"),
       p5f, width = 10, height = 6, dpi = 300, bg = "white")

# =============================================================================
# 5G. INDOOR vs OUTDOOR FA
# =============================================================================

fa_loc <- fa_bronx %>%
  filter(!is.na(year), year >= 2006) %>%
  mutate(
    loc_type = case_when(
      is_outdoor ~ "Outdoor",
      TRUE ~ "Indoor/Other"
    )
  ) %>%
  build_annual(loc_type)

p5g <- ggplot(fa_loc, aes(year, n, color = loc_type)) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = c("Outdoor" = "#E63946", "Indoor/Other" = "#457B9D")) +
  labs(
    title    = "Bronx Felony Assault: Indoor vs Outdoor, 2006–2025",
    subtitle = "Outdoor assaults are more amenable to place-based intervention",
    x = NULL, y = "Incidents", color = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )

ggsave(file.path(OUTPUT_DIR, "05g_fa_indoor_outdoor.png"),
       p5g, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# 5H. BRONX FA SHARE OF CITYWIDE
# =============================================================================

fa_share <- complaints_all %>%
  filter(ky_cd == FA_KY, !is.na(year), year >= 2006) %>%
  count(year, boro_nm, name = "n") %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  filter(boro_nm == "BRONX")

p5h <- ggplot(fa_share, aes(year, share)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = fa_share %>% filter(year %in% SNAPSHOT_YEARS),
    color = "#E63946", size = 3
  ) +
  geom_text(
    data = fa_share %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = percent(share, accuracy = 0.1)),
    vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent, limits = c(0, NA)) +
  labs(
    title    = "Bronx Share of Citywide Felony Assault",
    subtitle = "Is the Bronx becoming a larger or smaller share of the city's felony assault problem?",
    x = NULL, y = "Bronx Share",
    caption  = "Source: NYPD Complaint Data"
  )
p5h
ggsave(file.path(OUTPUT_DIR, "05h_fa_bronx_share.png"),
       p5h, width = 11, height = 6, dpi = 300, bg = "white")

write_csv(fa_pd_change, file.path(OUTPUT_DIR, "05b_fa_pd_changes.csv"))
write_csv(fa_pct_snap, file.path(OUTPUT_DIR, "05d_fa_precinct_snap.csv"))

cat("\n✓ Script 05 complete.\n")
