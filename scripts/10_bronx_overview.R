###############################################################################
# 10_bronx_overview.R — Bronx Crime Overview Briefing
# ───────────────────────────────────────────────────────────────────────────
# Assumes 00_load_data.R already sourced.
# Covers: long-term trend, composition shift, precinct highs, concentration,
# current problems, precinct-level drivers, and shooting context.
###############################################################################

# =============================================================================
# (1) LONG-TERM BRONX 7-MAJOR TREND
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(1) LONG-TERM BRONX 7-MAJOR TREND\n")
cat(strrep("=", 70), "\n")

bronx_annual_total <- bronx_all %>%
  filter(is_seven_major) %>%
  build_annual()

cat("\nAnnual totals:\n")
bronx_annual_total %>% print(n = 25)

p10_1 <- ggplot(bronx_annual_total, aes(year, n)) +
  geom_line(color = "#E63946", linewidth = 1.2) +
  geom_point(
    data = bronx_annual_total %>% filter(year %in% SNAPSHOT_YEARS),
    color = "#E63946", size = 3
  ) +
  geom_text(
    data = bronx_annual_total %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = comma(n)), vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Bronx: Total Seven Major Felonies, 2006–2025",
    subtitle = "2025 annualized from YTD",
    x = NULL, y = "Reported Incidents",
    caption = "Source: NYPD Complaint Data (rpt_dt)"
  )
print(p10_1)
ggsave(file.path(OUTPUT_DIR, "10_1_bronx_total_trend.png"),
       p10_1, width = 11, height = 6, dpi = 300, bg = "white")

# Key change metrics
yr06 <- bronx_annual_total$n[bronx_annual_total$year == 2006]
yr19 <- bronx_annual_total$n[bronx_annual_total$year == 2019]
yr24 <- bronx_annual_total$n[bronx_annual_total$year == 2024]

cat(sprintf("\n  2006→2024: %+.1f%% (%+d)\n", (yr24 - yr06)/yr06*100, yr24 - yr06))
cat(sprintf("  2019→2024: %+.1f%% (%+d)\n", (yr24 - yr19)/yr19*100, yr24 - yr19))

# =============================================================================
# (2) COMPOSITION SHIFT — WHAT'S GROWING, WHAT'S SHRINKING?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(2) COMPOSITION SHIFT\n")
cat(strrep("=", 70), "\n")

bronx_by_type <- bronx_all %>%
  filter(is_seven_major) %>%
  build_annual(crime_label)

# Shift-share: 2006 → 2024 and 2019 → 2024
shift_table <- bronx_by_type %>%
  filter(year %in% c(2006, 2019, 2024)) %>%
  select(crime_label, year, n) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06_24     = `2024` - `2006`,
    pct_chg_06_24 = round(chg_06_24 / `2006` * 100, 1),
    chg_19_24     = `2024` - `2019`,
    pct_chg_19_24 = round(chg_19_24 / `2019` * 100, 1)
  ) %>%
  arrange(desc(chg_19_24))

cat("\nShift table (absolute & % change):\n")
print(shift_table, width = Inf)

# Shares over time
share_table <- bronx_by_type %>%
  filter(year %in% c(2006, 2014, 2019, 2024)) %>%
  group_by(year) %>%
  mutate(share = round(n / sum(n) * 100, 1)) %>%
  ungroup() %>%
  select(crime_label, year, share) %>%
  pivot_wider(names_from = year, values_from = share)

cat("\nComposition shares (%):\n")
print(share_table, width = Inf)

# Stacked area
p10_2 <- ggplot(bronx_by_type, aes(year, n, fill = crime_label)) +
  geom_area(alpha = 0.85) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title = "Bronx: Seven Major Felony Composition, 2006–2025",
    subtitle = "Stacked area — total height = volume, color = crime mix",
    x = NULL, y = "Incidents", fill = NULL,
    caption = "Source: NYPD Complaint Data | 2025 annualized"
  )
print(p10_2)
ggsave(file.path(OUTPUT_DIR, "10_2_composition_stacked.png"),
       p10_2, width = 12, height = 7, dpi = 300, bg = "white")

# Shift-share bar
p10_2b <- ggplot(shift_table, aes(reorder(crime_label, chg_19_24), chg_19_24,
                                  fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+d (%+.0f%%)", chg_19_24, pct_chg_19_24)),
            hjust = ifelse(shift_table$chg_19_24 >= 0, -0.05, 1.05),
            size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors, guide = "none") +
  labs(
    title = "Bronx: What Changed Most? (2019 → 2024)",
    subtitle = "Absolute change with % shown",
    x = NULL, y = "Change in Annual Count",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_2b)
ggsave(file.path(OUTPUT_DIR, "10_2b_shift_share.png"),
       p10_2b, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (3) WHICH PRECINCTS ARE AT HIGHEST/2ND-HIGHEST LEVELS SINCE 2006?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(3) PRECINCT HIGHS — 2024–2025 vs HISTORICAL\n")
cat(strrep("=", 70), "\n")

pct_annual <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, !is.na(year), year >= 2006) %>%
  count(year, pct, name = "n")

# For each precinct: rank 2024 among all years
pct_ranks <- pct_annual %>%
  group_by(pct) %>%
  mutate(
    rank_desc = rank(-n, ties.method = "min"),
    peak_year = year[which.max(n)],
    peak_n    = max(n),
    n_2024    = n[year == 2024],
    n_2006    = n[year == 2006]
  ) %>%
  ungroup()

pct_summary <- pct_ranks %>%
  filter(year == 2024) %>%
  transmute(
    pct,
    n_2024,
    rank_of_2024 = rank_desc,
    peak_year,
    peak_n,
    n_2006,
    pct_vs_2006 = round((n_2024 - n_2006) / n_2006 * 100, 1),
    pct_of_peak = round(n_2024 / peak_n * 100, 1)
  ) %>%
  arrange(rank_of_2024)

cat("\nPrecinct 2024 ranking among all years since 2006:\n")
cat("(rank 1 = highest year on record)\n\n")
print(pct_summary, width = Inf)

# Also flag 2025 annualized
pct_2025 <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year == 2025) %>%
  count(pct, name = "n_ytd") %>%
  mutate(n_2025_ann = round(n_ytd * annualize_factor_2025))

pct_summary_25 <- pct_summary %>%
  left_join(pct_2025, by = "pct") %>%
  mutate(
    trending = case_when(
      n_2025_ann > n_2024 ~ "↑ UP",
      n_2025_ann < n_2024 * 0.95 ~ "↓ DOWN",
      TRUE ~ "→ FLAT"
    )
  )

cat("\nWith 2025 annualized pace:\n")
print(pct_summary_25 %>% select(pct, n_2024, rank_of_2024, n_2025_ann, trending, pct_vs_2006),
      width = Inf)

# Bar chart: 2024 as % of 2006
p10_3 <- ggplot(pct_summary, aes(reorder(factor(pct), -pct_vs_2006), pct_vs_2006)) +
  geom_col(aes(fill = pct_vs_2006 >= 0), width = 0.7, show.legend = FALSE) +
  geom_hline(yintercept = 0, linewidth = 0.8) +
  geom_text(aes(label = sprintf("%+.0f%%", pct_vs_2006)),
            vjust = ifelse(pct_summary$pct_vs_2006 >= 0, -0.3, 1.3),
            size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  labs(
    title = "Bronx Precincts: 2024 vs 2006 Seven Major Felonies",
    subtitle = "Red = above 2006, Blue = below · Rank among all years shown in table",
    x = "Precinct", y = "% Change from 2006",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_3)
ggsave(file.path(OUTPUT_DIR, "10_3_pct_vs_2006.png"),
       p10_3, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (4) IS 7-MAJOR CRIME CONCENTRATED IN THE BRONX?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(4) CONCENTRATION — BRONX SHARE OF CITYWIDE\n")
cat(strrep("=", 70), "\n")

boro_annual <- complaints_all %>%
  filter(is_seven_major, !is.na(year), year >= 2006) %>%
  count(year, boro_nm, name = "n")

bronx_share <- boro_annual %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  filter(boro_nm == "BRONX")

cat("\nBronx share of citywide 7 majors:\n")
bronx_share %>%
  filter(year %in% c(2006, 2010, 2014, 2019, 2022, 2024)) %>%
  transmute(year, n, share = percent(share, accuracy = 0.1)) %>%
  print()

# Bronx share by crime type, current year
bronx_share_by_type <- complaints_all %>%
  filter(is_seven_major, year == 2024) %>%
  count(boro_nm, crime_label, name = "n") %>%
  group_by(crime_label) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  filter(boro_nm == "BRONX") %>%
  arrange(desc(share))

cat("\nBronx share of citywide by crime type (2024):\n")
bronx_share_by_type %>%
  transmute(crime_label, n, share = percent(share, accuracy = 0.1)) %>%
  print()

p10_4 <- ggplot(bronx_share, aes(year, share)) +
  geom_line(linewidth = 1.1, color = "#E63946") +
  geom_point(
    data = bronx_share %>% filter(year %in% SNAPSHOT_YEARS),
    color = "#E63946", size = 3
  ) +
  geom_text(
    data = bronx_share %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = percent(share, accuracy = 0.1)),
    vjust = -1.3, size = 3.5, fontface = "bold"
  ) +
  geom_hline(yintercept = 0.17, linetype = "dotted", color = "grey50") +
  annotate("text", x = 2008, y = 0.173, label = "~17% population share",
           color = "grey50", size = 3) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0.10, NA)) +
  labs(
    title = "Bronx Share of Citywide Seven Major Felonies",
    subtitle = "Bronx has ~17% of NYC population — is it over/under-represented?",
    x = NULL, y = "Bronx Share",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_4)
ggsave(file.path(OUTPUT_DIR, "10_4_bronx_share.png"),
       p10_4, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (5) CURRENT COMPELLING PROBLEMS — WHAT'S UP IN THE BRONX?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(5) CURRENT COMPELLING PROBLEMS\n")
cat(strrep("=", 70), "\n")

# Year-over-year: 2024 vs 2023 by crime type
yoy <- bronx_all %>%
  filter(is_seven_major, year %in% c(2023, 2024)) %>%
  count(year, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg = `2024` - `2023`,
    pct_chg = round(chg / `2023` * 100, 1)
  ) %>%
  arrange(desc(chg))

cat("\n2024 vs 2023 by crime type:\n")
print(yoy, width = Inf)

# Biggest PD code movers: 2023 → 2024
pd_movers <- bronx_all %>%
  filter(is_seven_major, year %in% c(2023, 2024)) %>%
  count(year, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg = `2024` - `2023`) %>%
  arrange(desc(chg))

cat("\nTop 15 PD description increases (2023→2024):\n")
print(head(pd_movers, 15), width = Inf)

cat("\nTop 10 PD description decreases (2023→2024):\n")
print(tail(pd_movers %>% arrange(desc(chg)), 10), width = Inf)

# 2025 YTD pace vs 2024
ytd_cutoff <- max_date_2025
ytd_comp <- bronx_all %>%
  filter(is_seven_major, year %in% c(2024, 2025),
         date <= as.Date(paste0(year, substr(as.character(ytd_cutoff), 5, 10)))) %>%
  count(year, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg = `2025` - `2024`,
    pct_chg = round(chg / `2024` * 100, 1)
  ) %>%
  arrange(desc(chg))

cat(sprintf("\n2025 YTD (thru %s) vs same period 2024:\n", as.character(ytd_cutoff)))
print(ytd_comp, width = Inf)

# Horizontal bar: YoY by type
p10_5 <- ggplot(yoy, aes(reorder(crime_label, chg), chg, fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+d (%+.1f%%)", chg, pct_chg)),
            hjust = ifelse(yoy$chg >= 0, -0.05, 1.05),
            size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors, guide = "none") +
  labs(
    title = "Bronx: Year-over-Year Change by Crime Type (2023 → 2024)",
    x = NULL, y = "Change",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_5)
ggsave(file.path(OUTPUT_DIR, "10_5_yoy_problems.png"),
       p10_5, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (5B) WHAT'S DRIVING THE CHANGE — PD CODE DEEP DIVE
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(5B) PD CODE DRIVERS — WHAT'S BEHIND THE NUMBERS?\n")
cat(strrep("=", 70), "\n")

# ── Medium-term: 2019 → 2024 (the real structural shift) ────────────────────

pd_medium <- bronx_all %>%
  filter(is_seven_major, year %in% c(2019, 2024)) %>%
  count(year, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg = `2024` - `2019`,
    pct_chg = if_else(`2019` > 0, round(chg / `2019` * 100, 1), NA_real_)
  )

# Top 20 increases driving the +10,762 gap
top20_up <- pd_medium %>% arrange(desc(chg)) %>% head(20)

cat("\nTop 20 PD code increases (2019→2024) — these explain the surge:\n")
print(top20_up, width = Inf)

cat(sprintf("\n  These top 20 PD codes account for %+d of the %+d total change (%.0f%%)\n",
            sum(top20_up$chg),
            sum(pd_medium$chg),
            sum(top20_up$chg) / sum(pd_medium$chg) * 100))

# ── Categorize the drivers into thematic buckets ─────────────────────────────

pd_medium <- pd_medium %>%
  mutate(
    driver_category = case_when(
      str_detect(pd_desc, "AUTO|MOTORCYCLE|VEHICULAR|MOPED") ~ "Auto/Vehicle Theft & Parts",
      str_detect(pd_desc, "ASSAULT|STRANGULATION")           ~ "Assault / DV",
      str_detect(pd_desc, "ELECTRONIC|SNATCH|NECK CHAI")     ~ "Street Robbery / Snatches",
      str_detect(pd_desc, "ROBBERY")                         ~ "Other Robbery",
      str_detect(pd_desc, "BURGLARY")                        ~ "Burglary",
      str_detect(pd_desc, "SHOPLIFTING|STORE")               ~ "Retail Theft",
      str_detect(pd_desc, "CREDIT CARD|IDENTITY|FALSE PROMISE|EXTORTION|ACQUIRING LOST") ~ "Fraud / Scams",
      TRUE ~ "Other"
    )
  )

driver_summary <- pd_medium %>%
  group_by(driver_category) %>%
  summarise(
    n_2019 = sum(`2019`),
    n_2024 = sum(`2024`),
    chg    = sum(chg),
    .groups = "drop"
  ) %>%
  mutate(pct_chg = round(chg / n_2019 * 100, 1),
         share_of_increase = round(chg / sum(chg[chg > 0]) * 100, 1)) %>%
  arrange(desc(chg))

cat("\nDrivers grouped by theme (2019→2024):\n")
print(driver_summary, width = Inf)

p10_5b1 <- ggplot(driver_summary %>% filter(chg != 0),
                  aes(reorder(driver_category, chg), chg,
                      fill = chg > 0)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%+d (%+.0f%%)", chg, pct_chg)),
            hjust = ifelse(driver_summary$chg[driver_summary$chg != 0] >= 0, -0.05, 1.05),
            size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.25))) +
  labs(
    title = "Bronx: Crime Drivers by Category (2019 → 2024)",
    subtitle = "Thematic grouping of PD codes — what's really pushing numbers up?",
    x = NULL, y = "Change in Annual Count",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_5b1)
ggsave(file.path(OUTPUT_DIR, "10_5b1_driver_categories.png"),
       p10_5b1, width = 12, height = 6, dpi = 300, bg = "white")

# ── Top individual PD codes bar chart ────────────────────────────────────────

top15_plot <- top20_up %>% head(15)

p10_5b2 <- ggplot(top15_plot,
                  aes(reorder(str_wrap(paste0(crime_label, ": ", pd_desc), 45), chg),
                      chg, fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+d", chg)),
            hjust = -0.1, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Bronx: Top 15 PD Code Increases (2019 → 2024)",
    subtitle = "The specific offenses driving the Bronx surge",
    x = NULL, y = "Change in Annual Count", fill = NULL,
    caption = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.y = element_text(size = 8))
print(p10_5b2)
ggsave(file.path(OUTPUT_DIR, "10_5b2_top_pd_drivers.png"),
       p10_5b2, width = 13, height = 8, dpi = 300, bg = "white")

# ── Emerging offenses: near-zero in 2019, significant in 2024 ────────────────

emerging <- pd_medium %>%
  filter(`2019` <= 20, `2024` >= 100) %>%
  arrange(desc(`2024`))

if (nrow(emerging) > 0) {
  cat("\nEmerging offenses (≤20 in 2019, ≥100 in 2024):\n")
  print(emerging, width = Inf)
} else {
  cat("\nNo offenses went from ≤20 to ≥100.\n")
  # Relax threshold
  emerging <- pd_medium %>%
    filter(`2019` <= 50, `2024` >= 75, chg >= 50) %>%
    arrange(desc(chg))
  cat("Emerging offenses (≤50 in 2019, ≥75 in 2024):\n")
  print(emerging, width = Inf)
}

# ── What's declining? ────────────────────────────────────────────────────────

top10_down <- pd_medium %>% arrange(chg) %>% head(10)
cat("\nTop 10 PD code DECREASES (2019→2024) — what's getting better:\n")
print(top10_down, width = Inf)

# ── Trend lines for top PD codes (annual) ────────────────────────────────────

# Identify the top 8 PD codes by absolute change
top8_pds <- top20_up %>% head(8) %>% pull(pd_desc)

pd_trend_data <- bronx_all %>%
  filter(is_seven_major, pd_desc %in% top8_pds, !is.na(year), year >= 2006) %>%
  count(year, crime_label, pd_desc, name = "n")

p10_5b3 <- ggplot(pd_trend_data,
                  aes(year, n, color = crime_label)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~ str_wrap(pd_desc, 35), scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = c(2006, 2014, 2019, 2024)) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = crime_type_colors) +
  labs(
    title = "Bronx: Trend Lines for Top PD Code Drivers",
    subtitle = "The 8 offenses with largest absolute increase (2019→2024)",
    x = NULL, y = "Annual Count", color = NULL,
    caption = "Source: NYPD Complaint Data"
  ) +
  theme(strip.text = element_text(size = 8))
print(p10_5b3)
ggsave(file.path(OUTPUT_DIR, "10_5b3_pd_trend_lines.png"),
       p10_5b3, width = 14, height = 10, dpi = 300, bg = "white")

# =============================================================================
# (6) PRECINCT DRIVERS — WHAT PD CODES ARE PUSHING PRECINCTS UP?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(6) PRECINCT-LEVEL DRIVERS (2019 → 2024)\n")
cat(strrep("=", 70), "\n")

# Net change by precinct
pct_net <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2019, 2024)) %>%
  count(year, pct, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg = `2024` - `2019`, pct_chg = round(chg / `2019` * 100, 1)) %>%
  arrange(desc(chg))

cat("\nPrecinct net change 2019→2024:\n")
print(pct_net, width = Inf)

# Top PD code drivers per precinct (top 5 increases per precinct)
pct_pd_drivers <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2019, 2024)) %>%
  count(year, pct, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg = `2024` - `2019`) %>%
  arrange(pct, desc(chg))

# For precincts with biggest increases, show top PD drivers
worst_pcts <- pct_net %>% filter(chg > 0) %>% head(6) %>% pull(pct)

for (p in worst_pcts) {
  cat(sprintf("\n  Precinct %d (net %+d):\n", p,
              pct_net$chg[pct_net$pct == p]))
  pct_pd_drivers %>%
    filter(pct == p, chg != 0) %>%
    head(8) %>%
    transmute(crime_label, pd_desc,
              `2019`, `2024`, chg = sprintf("%+d", chg)) %>%
    print(width = Inf)
}

# Heatmap: precinct × crime type change
pct_type_chg <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2019, 2024)) %>%
  count(year, pct, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg = `2024` - `2019`,
         pct_chg = if_else(`2019` > 10, round(chg / `2019` * 100), NA_real_))

p10_6 <- ggplot(pct_type_chg %>% filter(!is.na(pct_chg)),
                aes(crime_label, factor(pct), fill = pct_chg)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%+.0f%%", pct_chg)), size = 2.8) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-60, 60), oob = squish) +
  labs(
    title = "Bronx: % Change by Precinct × Crime Type (2019 → 2024)",
    subtitle = "Red = increase; Blue = decrease · Cells <10 in 2019 suppressed",
    x = NULL, y = "Precinct", fill = "% Chg",
    caption = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
print(p10_6)
ggsave(file.path(OUTPUT_DIR, "10_6_pct_type_heatmap.png"),
       p10_6, width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# (7) SHOOTINGS — BRONX vs BOROUGHS, vs 2019
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(7) SHOOTING SITUATION\n")
cat(strrep("=", 70), "\n")

# Annual by borough
shoot_boro <- shootings_all %>%
  filter(!is.na(year), year >= 2006) %>%
  count(year, boro, name = "n")

shoot_snap <- shoot_boro %>%
  filter(year %in% c(2006, 2011, 2019, 2020, 2021, 2022, 2023, 2024)) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0)

cat("\nShootings by borough at key years:\n")
print(shoot_snap, width = Inf)

# % change vs 2019
shoot_v19 <- shoot_boro %>%
  filter(year %in% c(2019, 2024)) %>%
  pivot_wider(names_from = year, values_from = n) %>%
  mutate(
    chg = `2024` - `2019`,
    pct_chg = round(chg / `2019` * 100, 1)
  ) %>%
  arrange(pct_chg)

cat("\nShootings 2024 vs 2019 by borough:\n")
print(shoot_v19, width = Inf)

p10_7 <- ggplot(shoot_boro, aes(year, n, color = boro)) +
  geom_line(linewidth = 1) +
  geom_point(
    data = shoot_boro %>% filter(year %in% c(2019, 2020, 2024)),
    size = 2.5
  ) +
  scale_x_continuous(breaks = seq(2006, 2026, 2)) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title = "Shooting Incidents by Borough, 2006–Present",
    subtitle = "COVID spike clearly visible; recovery trajectories vary",
    x = NULL, y = "Shooting Incidents", color = NULL,
    caption = "Source: NYPD Shooting Incident Data"
  )
print(p10_7)
ggsave(file.path(OUTPUT_DIR, "10_7_shootings_boro.png"),
       p10_7, width = 12, height = 7, dpi = 300, bg = "white")

# Bronx vs 2019 indexed
shoot_idx <- shoot_boro %>%
  group_by(boro) %>%
  filter(any(year == 2019 & n > 0)) %>%
  mutate(index = n / n[year == 2019][1] * 100) %>%
  ungroup() %>%
  filter(year >= 2017)

p10_7b <- ggplot(shoot_idx, aes(year, index, color = boro)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  annotate("text", x = 2017.2, y = 103, label = "2019 level",
           color = "grey50", size = 3, hjust = 0) +
  scale_x_continuous(breaks = 2017:2025) +
  scale_color_manual(values = boro_colors) +
  labs(
    title = "Shootings Indexed to 2019 = 100 (Post-2017)",
    subtitle = "How far above/below pre-COVID baseline is each borough?",
    x = NULL, y = "Index (2019 = 100)", color = NULL,
    caption = "Source: NYPD Shooting Data"
  )
print(p10_7b)
ggsave(file.path(OUTPUT_DIR, "10_7b_shootings_v2019.png"),
       p10_7b, width = 11, height = 6, dpi = 300, bg = "white")

cat("\n", strrep("=", 70), "\n")
cat("(8) SEASONALITY — SHOOTINGS, ALL 7 MAJORS, BY CRIME TYPE\n")
cat(strrep("=", 70), "\n")

# ── Helper: compute seasonal index from monthly counts ───────────────────────
compute_seasonal <- function(df, date_col = "date", years = 2006:2024) {
  df %>%
    filter(year(!!sym(date_col)) %in% years) %>%
    mutate(
      month_num = month(!!sym(date_col)),
      month_lbl = month(!!sym(date_col), label = TRUE, abbr = TRUE),
      yr = year(!!sym(date_col))
    ) %>%
    count(yr, month_num, month_lbl, name = "n") %>%
    group_by(month_num, month_lbl) %>%
    summarise(mean_n = mean(n), sd_n = sd(n), .groups = "drop") %>%
    mutate(
      grand_avg = mean(mean_n),
      index = round(mean_n / grand_avg * 100, 1)
    )
}

# ── 8A. SHOOTING SEASONALITY ────────────────────────────────────────────────

shoot_season <- bronx_shootings %>%
  filter(!is.na(date)) %>%
  compute_seasonal(date_col = "date", years = 2006:2024)

cat("\nBronx Shooting Seasonal Index:\n")
shoot_season %>% select(month_lbl, mean_n, index) %>% print()

peak_s <- shoot_season %>% slice_max(index, n = 1)
trough_s <- shoot_season %>% slice_min(index, n = 1)
cat(sprintf("  Peak: %s (%.1f) | Trough: %s (%.1f) | Ratio: %.2fx\n",
            peak_s$month_lbl, peak_s$index, trough_s$month_lbl, trough_s$index,
            peak_s$mean_n / trough_s$mean_n))

p10_8a <- ggplot(shoot_season, aes(month_lbl, mean_n)) +
  geom_col(aes(fill = index > 100), width = 0.7, show.legend = FALSE) +
  geom_errorbar(aes(ymin = pmax(mean_n - sd_n, 0), ymax = mean_n + sd_n),
                width = 0.2, color = "grey40") +
  geom_hline(yintercept = shoot_season$grand_avg[1], linetype = "dashed", color = "grey50") +
  geom_text(aes(label = sprintf("%.0f", index)), vjust = -0.5, size = 3, fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  labs(
    title = "Bronx Shootings: Monthly Seasonality (2006–2024 avg)",
    subtitle = "Numbers = seasonal index (100 = average month) · Error bars = ±1 SD",
    x = NULL, y = "Mean Monthly Shootings",
    caption = "Source: NYPD Shooting Data"
  )
print(p10_8a)
ggsave(file.path(OUTPUT_DIR, "10_8a_shooting_seasonality.png"),
       p10_8a, width = 11, height = 6, dpi = 300, bg = "white")

# ── 8B. ALL 7 MAJORS COMBINED SEASONALITY ───────────────────────────────────

maj7_season <- bronx_all %>%
  filter(is_seven_major, !is.na(date)) %>%
  compute_seasonal(years = 2006:2024)

cat("\nBronx 7 Majors Combined Seasonal Index:\n")
maj7_season %>% select(month_lbl, mean_n, index) %>% print()

peak_m <- maj7_season %>% slice_max(index, n = 1)
trough_m <- maj7_season %>% slice_min(index, n = 1)
cat(sprintf("  Peak: %s (%.1f) | Trough: %s (%.1f) | Ratio: %.2fx\n",
            peak_m$month_lbl, peak_m$index, trough_m$month_lbl, trough_m$index,
            peak_m$mean_n / trough_m$mean_n))

p10_8b <- ggplot(maj7_season, aes(month_lbl, mean_n)) +
  geom_col(aes(fill = index > 100), width = 0.7, show.legend = FALSE) +
  geom_errorbar(aes(ymin = pmax(mean_n - sd_n, 0), ymax = mean_n + sd_n),
                width = 0.2, color = "grey40") +
  geom_hline(yintercept = maj7_season$grand_avg[1], linetype = "dashed", color = "grey50") +
  geom_text(aes(label = sprintf("%.0f", index)), vjust = -0.5, size = 3, fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  labs(
    title = "Bronx 7 Major Felonies: Monthly Seasonality (2006–2024 avg)",
    subtitle = "Numbers = seasonal index (100 = average month) · Error bars = ±1 SD",
    x = NULL, y = "Mean Monthly Incidents",
    caption = "Source: NYPD Complaint Data"
  )
print(p10_8b)
ggsave(file.path(OUTPUT_DIR, "10_8b_7maj_seasonality.png"),
       p10_8b, width = 11, height = 6, dpi = 300, bg = "white")

# ── 8C. SEASONALITY BY INDIVIDUAL CRIME TYPE ────────────────────────────────

by_type_season <- bronx_all %>%
  filter(is_seven_major, !is.na(date), !is.na(crime_label),
         year(date) %in% 2006:2024) %>%
  mutate(
    month_num = month(date),
    month_lbl = month(date, label = TRUE, abbr = TRUE),
    yr = year(date)
  ) %>%
  count(yr, month_num, month_lbl, crime_label, name = "n") %>%
  group_by(month_num, month_lbl, crime_label) %>%
  summarise(mean_n = mean(n), .groups = "drop") %>%
  group_by(crime_label) %>%
  mutate(
    grand_avg = mean(mean_n),
    index = round(mean_n / grand_avg * 100, 1)
  ) %>%
  ungroup()

# Summary table: peak & trough by type
type_season_summary <- by_type_season %>%
  group_by(crime_label) %>%
  summarise(
    peak_month  = month_lbl[which.max(index)],
    peak_index  = max(index),
    trough_month = month_lbl[which.min(index)],
    trough_index = min(index),
    ratio = round(max(mean_n) / min(mean_n), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(ratio))

cat("\nSeasonality by crime type (peak-to-trough):\n")
print(type_season_summary, width = Inf)

# Faceted bar chart
p10_8c <- ggplot(by_type_season, aes(month_lbl, index, fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50", linewidth = 0.4) +
  facet_wrap(~ crime_label, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = crime_type_colors, guide = "none") +
  labs(
    title = "Bronx: Seasonal Pattern by Crime Type (2006–2024 avg)",
    subtitle = "Index = 100 means average month · Summer peaks vary by crime",
    x = NULL, y = "Seasonal Index",
    caption = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(size = 7))
print(p10_8c)
ggsave(file.path(OUTPUT_DIR, "10_8c_seasonality_by_type.png"),
       p10_8c, width = 13, height = 10, dpi = 300, bg = "white")

# Heatmap version — all types on one chart
p10_8d <- ggplot(by_type_season, aes(month_lbl, crime_label, fill = index)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.0f", index)), size = 3) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 100, limits = c(60, 140), oob = squish) +
  labs(
    title = "Bronx: Seasonal Heatmap by Crime Type",
    subtitle = "Index: 100 = average month · Red = above average, Blue = below",
    x = NULL, y = NULL, fill = "Seasonal\nIndex",
    caption = "Source: NYPD Complaint Data (2006–2024 avg)"
  )
print(p10_8d)
ggsave(file.path(OUTPUT_DIR, "10_8d_seasonality_heatmap.png"),
       p10_8d, width = 12, height = 6, dpi = 300, bg = "white")

cat("\n", strrep("=", 70), "\n")
cat("OVERVIEW COMPLETE\n")
cat(strrep("=", 70), "\n")
