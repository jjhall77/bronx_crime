###############################################################################
# 04_precinct_analysis.R — Bronx Precinct-Level Deep Dive
# ───────────────────────────────────────────────────────────────────────────
# Which precincts are at or near 2006 levels? What's driving their increases?
# Comparing 2024/2025 to baseline years.
###############################################################################

source(here::here("bronx_analysis", "00_load_data.R"))

# =============================================================================
# 4A. PRECINCT LEVEL COMPARISON: 2006 vs 2024
# =============================================================================

pct_comparison <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS,
         year %in% c(2006, 2014, 2019, 2024)) %>%
  count(year, pct, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_vs_2006     = `2024` - `2006`,
    pct_chg_vs_2006 = chg_vs_2006 / `2006` * 100,
    chg_vs_2019     = `2024` - `2019`,
    pct_chg_vs_2019 = chg_vs_2019 / `2019` * 100,
    ratio_to_2006   = `2024` / `2006`
  ) %>%
  arrange(desc(ratio_to_2006))

cat("\n══════════════════════════════════════════════════════════════════\n")
cat("PRECINCT COMPARISON: 7 MAJORS\n")
cat("══════════════════════════════════════════════════════════════════\n\n")
print(pct_comparison, width = Inf)

# ── Bar chart: 2024 as ratio of 2006 ────────────────────────────────────────

p4a <- ggplot(pct_comparison,
              aes(reorder(factor(pct), ratio_to_2006), ratio_to_2006)) +
  geom_col(aes(fill = ratio_to_2006 >= 1), width = 0.7, show.legend = FALSE) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.0f%%", pct_chg_vs_2006)),
            hjust = -0.15, size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Bronx Precincts: 2024 Seven Major Felonies as Ratio of 2006",
    subtitle = "Red = above 2006 level · Blue = below · Dashed line = 2006 level",
    x = "Precinct", y = "Ratio (2024 / 2006)",
    caption  = "Source: NYPD Complaint Data"
  )
p4a
ggsave(file.path(OUTPUT_DIR, "04a_pct_ratio_to_2006.png"),
       p4a, width = 10, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 4B. PRECINCT TREND LINES (small multiples)
# =============================================================================

pct_trends <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS) %>%
  build_annual(pct)

# Order by 2024 level
pct_order <- pct_trends %>%
  filter(year == 2024) %>%
  arrange(desc(n)) %>%
  pull(pct)

pct_trends <- pct_trends %>%
  mutate(pct_f = factor(pct, levels = pct_order))

p4b <- ggplot(pct_trends, aes(year, n)) +
  geom_line(color = "#E63946", linewidth = 0.8) +
  geom_point(
    data = pct_trends %>% filter(year %in% c(2006, 2019, 2024)),
    color = "#E63946", size = 1.5
  ) +
  facet_wrap(~ pct_f, scales = "free_y", ncol = 4,
             labeller = labeller(pct_f = function(x) paste("Pct", x))) +
  scale_x_continuous(breaks = c(2006, 2014, 2019, 2025)) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Bronx: Seven Major Felony Trends by Precinct",
    subtitle = "Ordered by 2024 volume (highest - lowest) · Free y-scales",
    x = NULL, y = "Incidents",
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p4b
ggsave(file.path(OUTPUT_DIR, "04b_precinct_trends.png"),
       p4b, width = 14, height = 9, dpi = 300, bg = "white")

# =============================================================================
# 4C. WHAT'S DRIVING HIGH PRECINCTS? — Crime type decomposition
# =============================================================================

# Identify precincts above 2006 levels or close
hot_pcts <- pct_comparison %>%
  filter(ratio_to_2006 >= 0.85) %>%
  pull(pct)

cat("\nPrecincts at or near 2006 levels (ratio >= 0.85):", paste(hot_pcts, collapse = ", "), "\n")

driver_detail <- bronx_all %>%
  filter(is_seven_major, pct %in% hot_pcts,
         year %in% c(2006, 2019, 2024)) %>%
  count(year, pct, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06_24 = `2024` - `2006`,
    chg_19_24 = `2024` - `2019`
  ) %>%
  arrange(pct, desc(chg_06_24))

cat("\nDrivers for high precincts (2006 → 2024 change):\n")
driver_detail %>%
  filter(chg_06_24 > 0) %>%
  print(n = 40, width = Inf)

# ── Grouped bar chart for each hot precinct ──────────────────────────────────

driver_long <- bronx_all %>%
  filter(is_seven_major, pct %in% hot_pcts,
         year %in% c(2006, 2019, 2024)) %>%
  count(year, pct, crime_label, name = "n")

p4c <- ggplot(driver_long,
              aes(crime_label, n, fill = factor(year))) +
  geom_col(position = "dodge", width = 0.75) +
  facet_wrap(~ pct, scales = "free_y", ncol = 2,
             labeller = labeller(pct = function(x) paste("Precinct", x))) +
  scale_fill_manual(values = c("2006" = "#457B9D", "2019" = "#2A9D8F", "2024" = "#E63946")) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Precincts Near/Above 2006 Levels: Crime Type Breakdown",
    subtitle = "Comparing 2006, 2019, and 2024 — what's driving the return to high levels?",
    x = NULL, y = "Incidents", fill = "Year",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 8))
p4c
ggsave(file.path(OUTPUT_DIR, "04c_hot_precinct_drivers.png"),
       p4c, width = 14, height = 10, dpi = 300, bg = "white")

# =============================================================================
# 4D. PRECINCT CRIME TYPE HEATMAP
# =============================================================================

pct_type_ratios <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2006, 2024)) %>%
  count(year, pct, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    change = `2024` - `2006`,
    pct_change = if_else(`2006` > 10, change / `2006` * 100, NA_real_)
  )

p4d <- ggplot(pct_type_ratios %>% filter(!is.na(pct_change)),
              aes(crime_label, factor(pct), fill = pct_change)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%+.0f%%", pct_change)), size = 2.8) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                        midpoint = 0, limits = c(-80, 80), oob = squish) +
  labs(
    title    = "Bronx: % Change by Precinct × Crime Type (2006 → 2024)",
    subtitle = "Red = increase from 2006; Blue = decrease · Cells with <10 in 2006 suppressed",
    x = NULL, y = "Precinct", fill = "% Change",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
p4d
ggsave(file.path(OUTPUT_DIR, "04d_pct_type_heatmap.png"),
       p4d, width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# 4E. ALSO DO 2024 vs 2019 HEATMAP
# =============================================================================

pct_type_short <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2019, 2024)) %>%
  count(year, pct, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    change = `2024` - `2019`,
    pct_change = if_else(`2019` > 10, change / `2019` * 100, NA_real_)
  )

p4e <- ggplot(pct_type_short %>% filter(!is.na(pct_change)),
              aes(crime_label, factor(pct), fill = pct_change)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%+.0f%%", pct_change)), size = 2.8) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                        midpoint = 0, limits = c(-50, 50), oob = squish) +
  labs(
    title    = "Bronx: % Change by Precinct × Crime Type (2019 → 2024)",
    subtitle = "Short-term view — post-COVID trajectories by precinct",
    x = NULL, y = "Precinct", fill = "% Change",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
p4e
ggsave(file.path(OUTPUT_DIR, "04e_pct_type_heatmap_short.png"),
       p4e, width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# 4F. PD_DESC DRIVERS FOR TOP PRECINCTS (short-term)
# =============================================================================

pd_drivers <- bronx_all %>%
  filter(is_seven_major, pct %in% hot_pcts, year %in% c(2019, 2024)) %>%
  count(year, pct, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(change = `2024` - `2019`) %>%
  group_by(pct) %>%
  slice_max(change, n = 5) %>%
  ungroup() %>%
  arrange(pct, desc(change))

cat("\nTop PD_DESC drivers for high precincts (2019 → 2024):\n")
print(pd_drivers, n = 50, width = Inf)

write_csv(pct_comparison, file.path(OUTPUT_DIR, "04a_precinct_comparison.csv"))
write_csv(driver_detail, file.path(OUTPUT_DIR, "04c_precinct_drivers.csv"))
write_csv(pd_drivers, file.path(OUTPUT_DIR, "04f_pd_desc_drivers_hot_pcts.csv"))

cat("\n✓ Script 04 complete.\n")

