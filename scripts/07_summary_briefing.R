###############################################################################
# 07_summary_briefing.R — Bronx Crime Briefing: Executive Summary
# ───────────────────────────────────────────────────────────────────────────
# Pulls together key findings from all scripts into a printable briefing.
# Run this AFTER running 01–06 to generate the consolidated summary.
###############################################################################

source(here::here("bronx_analysis", "00_load_data.R"))

# =============================================================================
# KEY METRICS
# =============================================================================

cat("\n")
cat(strrep("═", 70), "\n")
cat("  BRONX CRIME BRIEFING — KEY FINDINGS\n")
cat("  Data through:", as.character(max_date_2025), "\n")
cat(strrep("═", 70), "\n\n")

# ── 7 Majors summary ────────────────────────────────────────────────────────

bronx_7maj_totals <- bronx_all %>%
  filter(is_seven_major, year %in% c(2006, 2010, 2014, 2019, 2020, 2022, 2024)) %>%
  count(year, name = "n")

cat("1. SEVEN MAJOR FELONY TOTALS (Bronx)\n")
cat(strrep("-", 50), "\n")
for (i in 1:nrow(bronx_7maj_totals)) {
  cat(sprintf("   %d: %s\n",
              bronx_7maj_totals$year[i],
              format(bronx_7maj_totals$n[i], big.mark = ",")))
}

total_2006 <- bronx_7maj_totals %>% filter(year == 2006) %>% pull(n)
total_2019 <- bronx_7maj_totals %>% filter(year == 2019) %>% pull(n)
total_2024 <- bronx_7maj_totals %>% filter(year == 2024) %>% pull(n)

cat(sprintf("\n   Change 2006→2024: %+.1f%%\n", (total_2024 - total_2006) / total_2006 * 100))
cat(sprintf("   Change 2019→2024: %+.1f%%\n", (total_2024 - total_2019) / total_2019 * 100))

# ── By crime type ────────────────────────────────────────────────────────────

cat("\n2. BY CRIME TYPE (2006 → 2024)\n")
cat(strrep("-", 50), "\n")

by_type <- bronx_all %>%
  filter(is_seven_major, year %in% c(2006, 2019, 2024)) %>%
  count(year, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06 = sprintf("%+.0f%%", (`2024` - `2006`) / `2006` * 100),
    chg_19 = sprintf("%+.0f%%", (`2024` - `2019`) / `2019` * 100)
  )
print(by_type, width = Inf)

# ── Borough context ──────────────────────────────────────────────────────────

cat("\n3. BOROUGH CONTEXT — 7 MAJORS\n")
cat(strrep("-", 50), "\n")

boro_context <- complaints_all %>%
  filter(is_seven_major, year %in% c(2006, 2019, 2024)) %>%
  count(year, boro_nm, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06 = sprintf("%+.0f%%", (`2024` - `2006`) / `2006` * 100),
    chg_19 = sprintf("%+.0f%%", (`2024` - `2019`) / `2019` * 100)
  )
print(boro_context, width = Inf)

# ── Precinct highlights ─────────────────────────────────────────────────────

cat("\n4. PRECINCT HIGHLIGHTS\n")
cat(strrep("-", 50), "\n")

pct_snap <- bronx_all %>%
  filter(is_seven_major, pct %in% BRONX_PCTS, year %in% c(2006, 2019, 2024)) %>%
  count(year, pct, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    pct_chg_06 = (`2024` - `2006`) / `2006` * 100,
    pct_chg_19 = (`2024` - `2019`) / `2019` * 100,
    status = case_when(
      pct_chg_06 >= 0  ~ "ABOVE 2006",
      pct_chg_06 >= -15 ~ "NEAR 2006",
      TRUE              ~ "Below 2006"
    )
  ) %>%
  arrange(desc(pct_chg_06))

cat("\n   Precincts ABOVE 2006 levels:\n")
pct_snap %>% filter(status == "ABOVE 2006") %>%
  mutate(label = sprintf("     Pct %d: %+.0f%% vs 2006 (%+.0f%% vs 2019)", pct, pct_chg_06, pct_chg_19)) %>%
  pull(label) %>%
  walk(cat, "\n")

cat("\n   Precincts NEAR 2006 levels (within 15%):\n")
pct_snap %>% filter(status == "NEAR 2006") %>%
  mutate(label = sprintf("     Pct %d: %+.0f%% vs 2006 (%+.0f%% vs 2019)", pct, pct_chg_06, pct_chg_19)) %>%
  pull(label) %>%
  walk(cat, "\n")

# ── Felony Assault ───────────────────────────────────────────────────────────

cat("\n5. FELONY ASSAULT FOCUS\n")
cat(strrep("-", 50), "\n")

fa_nums <- bronx_all %>%
  filter(ky_cd == 106, year %in% c(2006, 2019, 2024)) %>%
  count(year, name = "n")

cat(sprintf("   2006: %s | 2019: %s | 2024: %s\n",
            format(fa_nums$n[fa_nums$year == 2006], big.mark = ","),
            format(fa_nums$n[fa_nums$year == 2019], big.mark = ","),
            format(fa_nums$n[fa_nums$year == 2024], big.mark = ",")))

fa_06 <- fa_nums$n[fa_nums$year == 2006]
fa_24 <- fa_nums$n[fa_nums$year == 2024]
cat(sprintf("   Change 2006→2024: %+.1f%%\n", (fa_24 - fa_06) / fa_06 * 100))

fa_top_pd <- bronx_all %>%
  filter(ky_cd == 106, year %in% c(2006, 2024)) %>%
  count(year, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(change = `2024` - `2006`) %>%
  arrange(desc(change))

cat("\n   Top FA drivers (PD desc, 2006→2024 change):\n")
head(fa_top_pd, 5) %>%
  mutate(label = sprintf("     %s: %+d", pd_desc, change)) %>%
  pull(label) %>%
  walk(cat, "\n")

# ── Transit ──────────────────────────────────────────────────────────────────

cat("\n6. TRANSIT CRIME\n")
cat(strrep("-", 50), "\n")

transit_nums <- bronx_all %>%
  filter(is_transit, is_seven_major, year %in% c(2006, 2019, 2024)) %>%
  count(year, name = "n")

if (nrow(transit_nums) > 0) {
  cat(sprintf("   2006: %s | 2019: %s | 2024: %s\n",
              format(transit_nums$n[transit_nums$year == 2006], big.mark = ","),
              format(transit_nums$n[transit_nums$year == 2019], big.mark = ","),
              format(transit_nums$n[transit_nums$year == 2024], big.mark = ",")))
  
  t06 <- transit_nums$n[transit_nums$year == 2006]
  t24 <- transit_nums$n[transit_nums$year == 2024]
  cat(sprintf("   Change 2006→2024: %+.1f%%\n", (t24 - t06) / t06 * 100))
}

# ── Shootings ────────────────────────────────────────────────────────────────

cat("\n7. SHOOTING SITUATION\n")
cat(strrep("-", 50), "\n")

shoot_nums <- bronx_shootings %>%
  filter(year %in% c(2006, 2011, 2019, 2020, 2024)) %>%
  count(year, name = "n")

for (i in 1:nrow(shoot_nums)) {
  cat(sprintf("   %d: %s\n", shoot_nums$year[i], format(shoot_nums$n[i], big.mark = ",")))
}

s06 <- shoot_nums$n[shoot_nums$year == 2006]
s19 <- shoot_nums$n[shoot_nums$year == 2019]
s24 <- shoot_nums$n[shoot_nums$year == 2024]
cat(sprintf("\n   Change 2006→2024: %+.1f%%\n", (s24 - s06) / s06 * 100))
cat(sprintf("   Change 2019→2024: %+.1f%%\n", (s24 - s19) / s19 * 100))

# ── Short-term drivers ───────────────────────────────────────────────────────

cat("\n8. SHORT-TERM DRIVERS (2019→2024)\n")
cat(strrep("-", 50), "\n")

shift <- bronx_all %>%
  filter(is_seven_major, year %in% c(2019, 2024)) %>%
  count(year, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    change = `2024` - `2019`,
    pct_change = change / `2019` * 100
  ) %>%
  arrange(desc(abs(change)))

cat("   Absolute change by type:\n")
shift %>%
  mutate(label = sprintf("     %s: %+d (%+.1f%%)", crime_label, change, pct_change)) %>%
  pull(label) %>%
  walk(cat, "\n")

total_shift <- sum(shift$change)
cat(sprintf("\n   Net 7-major change: %+d\n", total_shift))

cat("\n")
cat(strrep("═", 70), "\n")
cat("  END OF BRIEFING\n")
cat(strrep("═", 70), "\n")

# =============================================================================
# WRITE SUMMARY TABLE
# =============================================================================

summary_list <- list(
  bronx_7maj_totals = bronx_7maj_totals,
  by_type = by_type,
  boro_context = boro_context,
  pct_snap = pct_snap,
  shift_share = shift
)

saveRDS(summary_list, file.path(OUTPUT_DIR, "07_summary_data.rds"))
cat("\n✓ Summary data saved.\n")

