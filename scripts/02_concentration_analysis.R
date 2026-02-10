###############################################################################
# 02_concentration_analysis.R — Crime Concentration in the Bronx
# ───────────────────────────────────────────────────────────────────────────
# How has concentration of 7 majors across precincts changed over time?
# Lorenz curves, Gini coefficients, top-precinct shares, and HHI.
###############################################################################

source(here::here("bronx_analysis", "00_load_data.R"))
library(ineq)  # for Gini coefficient

# =============================================================================
# 2A. PRECINCT-LEVEL CONCENTRATION WITHIN THE BRONX
# =============================================================================

# Annual counts by precinct
bronx_pct_annual <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, !is.na(year), year >= 2006) %>%
  count(year, pct, name = "n")

# ── Gini coefficient per year ────────────────────────────────────────────────

gini_by_year <- bronx_pct_annual %>%
  group_by(year) %>%
  summarise(
    gini = Gini(n),
    hhi  = sum((n / sum(n))^2),
    .groups = "drop"
  )

p2a <- ggplot(gini_by_year, aes(year, gini)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = gini_by_year %>% filter(year %in% SNAPSHOT_YEARS),
    size = 3, color = "#E63946"
  ) +
  geom_text(
    data = gini_by_year %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = sprintf("%.3f", gini)), size = 3.2, vjust = -1.3, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  labs(
    title    = "Bronx: Concentration of Seven Major Felonies Across Precincts",
    subtitle = "Gini coefficient — higher = more concentrated in fewer precincts",
    x = NULL, y = "Gini Coefficient",
    caption  = "Source: NYPD Complaint Data | Computed across 12 Bronx precincts"
  )
p2a
ggsave(file.path(OUTPUT_DIR, "02a_gini_over_time.png"),
       p2a, width = 11, height = 6, dpi = 300, bg = "white")

# ── Gini by crime type ──────────────────────────────────────────────────────

gini_by_type <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, !is.na(year), year >= 2006) %>%
  count(year, pct, crime_label) %>%
  group_by(year, crime_label) %>%
  summarise(gini = Gini(n), .groups = "drop")

p2a2 <- ggplot(gini_by_type, aes(year, gini, color = crime_label)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = c(2006, 2010, 2014, 2019, 2022, 2025)) +
  scale_color_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Crime Concentration by Type (Gini Across Precincts)",
    subtitle = "Murder most concentrated; Grand Larceny & GLA more dispersed",
    x = NULL, y = "Gini Coefficient", color = NULL,
    caption  = "Source: NYPD Complaint Data"
  )
p2a2
ggsave(file.path(OUTPUT_DIR, "02a2_gini_by_crime_type.png"),
       p2a2, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 2B. LORENZ CURVES — SNAPSHOT YEARS
# =============================================================================

lorenz_data <- bronx_pct_annual %>%
  filter(year %in% SNAPSHOT_YEARS) %>%
  arrange(year, n) %>%
  group_by(year) %>%
  mutate(
    cum_pct_precincts = row_number() / n(),
    cum_pct_crime     = cumsum(n) / sum(n)
  ) %>%
  ungroup() %>%
  # Add origins
  bind_rows(
    tibble(year = rep(SNAPSHOT_YEARS, each = 1),
           cum_pct_precincts = 0, cum_pct_crime = 0)
  )

p2b <- ggplot(lorenz_data, aes(cum_pct_precincts, cum_pct_crime,
                                color = factor(year))) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title    = "Bronx: Lorenz Curves for Seven Major Felonies",
    subtitle = "Cumulative share of crime vs cumulative share of precincts (sorted low→high)",
    x = "Cumulative % of Precincts", y = "Cumulative % of Crime",
    color = "Year",
    caption  = "Dashed = perfect equality | Source: NYPD Complaint Data"
  )
p2b
ggsave(file.path(OUTPUT_DIR, "02b_lorenz_curves.png"),
       p2b, width = 9, height = 8, dpi = 300, bg = "white")

# =============================================================================
# 2C. TOP-3 PRECINCT SHARE OVER TIME
# =============================================================================

top3_share <- bronx_pct_annual %>%
  group_by(year) %>%
  mutate(
    rank = rank(-n, ties.method = "first"),
    total = sum(n)
  ) %>%
  filter(rank <= 3) %>%
  summarise(
    top3_share = sum(n) / first(total),
    top3_pcts  = paste(pct[order(rank)], collapse = ", "),
    .groups = "drop"
  )

p2c <- ggplot(top3_share, aes(year, top3_share)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = top3_share %>% filter(year %in% SNAPSHOT_YEARS),
    size = 3, color = "#E63946"
  ) +
  geom_text(
    data = top3_share %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = percent(top3_share, accuracy = 0.1)),
    size = 3.2, vjust = -1.3, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title    = "Bronx: Share of Seven Major Felonies in Top 3 Precincts",
    subtitle = "Has crime become more or less geographically concentrated?",
    x = NULL, y = "Top-3 Precinct Share",
    caption  = "Source: NYPD Complaint Data"
  )
p2c
ggsave(file.path(OUTPUT_DIR, "02c_top3_share.png"),
       p2c, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# 2D. PRECINCT HEATMAP — SHARES OVER TIME
# =============================================================================

pct_shares <- bronx_pct_annual %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p2d <- ggplot(pct_shares, aes(year, factor(pct), fill = share)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_viridis_c(option = "inferno", labels = percent_format(accuracy = 1),
                        direction = -1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS, expand = c(0, 0)) +
  labs(
    title    = "Bronx Precinct Crime Shares Over Time (7 Majors)",
    subtitle = "Each row = precinct; shade = share of Bronx total that year",
    x = NULL, y = "Precinct", fill = "Share of\nBronx Total",
    caption  = "Source: NYPD Complaint Data"
  )
p2d
ggsave(file.path(OUTPUT_DIR, "02d_precinct_heatmap.png"),
       p2d, width = 13, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 2E. PRINT SUMMARY
# =============================================================================

cat("\n══════════════════════════════════════════════════════════════════\n")
cat("CONCENTRATION SUMMARY\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("Gini coefficient at snapshot years:\n")
gini_by_year %>% filter(year %in% SNAPSHOT_YEARS) %>% print()

cat("\nTop-3 precinct share at snapshot years:\n")
top3_share %>% filter(year %in% SNAPSHOT_YEARS) %>% print(width = Inf)

cat("\n✓ Script 02 complete.\n")
