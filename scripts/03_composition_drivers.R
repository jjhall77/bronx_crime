###############################################################################
# 03_composition_drivers.R — What's Driving Bronx Crime Changes?
# ───────────────────────────────────────────────────────────────────────────
# PD description composition, what changed most, shift-share decomposition,
# and short-term drivers.
###############################################################################

source(here::here("bronx_analysis", "00_load_data.R"))

# =============================================================================
# 3A. COMPOSITION OF 7 MAJORS OVER TIME (stacked area / stacked bar)
# =============================================================================

bronx_comp <- bronx_all %>%
  filter(is_seven_major) %>%
  build_annual(crime_label)

# ── Stacked area ─────────────────────────────────────────────────────────────

p3a <- ggplot(bronx_comp, aes(year, n, fill = crime_label)) +
  geom_area(alpha = 0.85) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Composition of Seven Major Felonies, 2006–2025",
    subtitle = "Stacked area — total height shows volume; colors show mix",
    x = NULL, y = "Reported Incidents", fill = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p3a
ggsave(file.path(OUTPUT_DIR, "03a_composition_stacked.png"),
       p3a, width = 12, height = 7, dpi = 300, bg = "white")

# ── Proportional (shares) ───────────────────────────────────────────────────

bronx_shares <- bronx_comp %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p3a2 <- ggplot(bronx_shares, aes(year, share, fill = crime_label)) +
  geom_area(alpha = 0.85) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Crime Mix Shares, 2006–2025",
    subtitle = "Proportional composition — which slices are growing or shrinking?",
    x = NULL, y = "Share of 7 Majors", fill = NULL,
    caption  = "Source: NYPD Complaint Data | 2025 annualized"
  )
p3a2
ggsave(file.path(OUTPUT_DIR, "03a2_composition_shares.png"),
       p3a2, width = 12, height = 7, dpi = 300, bg = "white")

# =============================================================================
# 3B. PD_DESC BREAKDOWN — TOP OFFENSES WITHIN EACH KY_CD
# =============================================================================

# For each 7-major crime type, what PD descriptions dominate and how has
# that changed from the baseline (2006) to current (2024 full year)?

pd_comp <- bronx_all %>%
  filter(is_seven_major, year %in% c(2006, 2014, 2019, 2024)) %>%
  count(year, crime_label, pd_desc, name = "n") %>%
  group_by(year, crime_label) %>%
  mutate(
    share = n / sum(n),
    rank  = rank(-n, ties.method = "first")
  ) %>%
  ungroup()

# Top PD descriptions per crime type (top 5 overall across all years)
top_pds <- pd_comp %>%
  group_by(crime_label, pd_desc) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  group_by(crime_label) %>%
  slice_max(total, n = 6) %>%
  ungroup()

pd_comp_top <- pd_comp %>%
  semi_join(top_pds, by = c("crime_label", "pd_desc"))

p3b <- ggplot(pd_comp_top, aes(factor(year), share,
                                fill = reorder(pd_desc, -n))) +
  geom_col(position = "dodge", width = 0.8) +
  facet_wrap(~ crime_label, scales = "free", ncol = 2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title    = "Bronx: PD Description Composition Within Each Major Felony",
    subtitle = "Top offense subcategories at 2006, 2014, 2019, 2024",
    x = NULL, y = "Share Within Crime Type", fill = "PD Description",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 7),
    axis.text.x = element_text(size = 9)
  ) +
  guides(fill = guide_legend(ncol = 2))
p3b
ggsave(file.path(OUTPUT_DIR, "03b_pd_desc_composition.png"),
       p3b, width = 14, height = 14, dpi = 300, bg = "white")

# =============================================================================
# 3C. BIGGEST MOVERS — WHICH PD_DESC CHANGED MOST?
# =============================================================================

# Compare 2019 to 2024 (short-term) and 2006 to 2024 (long-term)

pd_change <- bronx_all %>%
  filter(is_seven_major, year %in% c(2006, 2019, 2024)) %>%
  count(year, crime_label, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_long  = `2024` - `2006`,
    chg_short = `2024` - `2019`,
    pct_chg_short = if_else(`2019` > 0, chg_short / `2019` * 100, NA_real_)
  )

# Top 15 increases short-term
top_increases_short <- pd_change %>%
  arrange(desc(chg_short)) %>%
  head(15)

p3c <- ggplot(top_increases_short,
              aes(reorder(str_wrap(paste0(crime_label, ": ", pd_desc), 40), chg_short),
                  chg_short, fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+d", chg_short)),
            hjust = -0.1, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Largest Increases by PD Description (2019 - 2024)",
    subtitle = "Which specific offense subcategories are driving increases?",
    x = NULL, y = "Change in Annual Count", fill = NULL,
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.y = element_text(size = 8))
p3c
ggsave(file.path(OUTPUT_DIR, "03c_biggest_movers_short.png"),
       p3c, width = 12, height = 8, dpi = 300, bg = "white")

# Top 15 increases long-term
top_increases_long <- pd_change %>%
  arrange(desc(chg_long)) %>%
  head(15)

p3c2 <- ggplot(top_increases_long,
               aes(reorder(str_wrap(paste0(crime_label, ": ", pd_desc), 40), chg_long),
                   chg_long, fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+d", chg_long)),
            hjust = -0.1, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors) +
  labs(
    title    = "Bronx: Largest Increases by PD Description (2006 - 2024)",
    subtitle = "Long-term offense shifts — what's structurally different?",
    x = NULL, y = "Change in Annual Count", fill = NULL,
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.y = element_text(size = 8))
p3c2
ggsave(file.path(OUTPUT_DIR, "03c2_biggest_movers_long.png"),
       p3c2, width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# 3D. SHIFT-SHARE DECOMPOSITION: 2019 - 2024
# =============================================================================
# How much of total Bronx 7-major change is from each crime type?

shift_share <- bronx_all %>%
  filter(is_seven_major, year %in% c(2019, 2024)) %>%
  count(year, crime_label, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    change     = `2024` - `2019`,
    total_chg  = sum(change),
    contrib    = change / total_chg
  ) %>%
  arrange(desc(abs(change)))

cat("\n══════════════════════════════════════════════════════════════════\n")
cat("SHIFT-SHARE: BRONX 7 MAJORS 2019 - 2024\n")
cat("══════════════════════════════════════════════════════════════════\n\n")
print(shift_share, width = Inf)

p3d <- ggplot(shift_share, aes(reorder(crime_label, change), change,
                                fill = crime_label)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+.0f\n(%+.0f%%)", change,
                                 change / `2019` * 100)),
            hjust = if_else(shift_share$change >= 0, -0.1, 1.1),
            size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = crime_type_colors, guide = "none") +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Bronx: What's Driving the Change? (2019 - 2024)",
    subtitle = "Absolute change in each major felony category",
    x = NULL, y = "Change in Annual Count",
    caption  = "Source: NYPD Complaint Data"
  )

p3d
ggsave(file.path(OUTPUT_DIR, "03d_shift_share.png"),
       p3d, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# 3E. SHORT-TERM MONTHLY TRENDS (last 3 years)
# =============================================================================

bronx_monthly <- bronx_all %>%
  filter(is_seven_major, date >= as.Date("2022-01-01")) %>%
  mutate(month = floor_date(date, "month")) %>%
  count(month, crime_label, name = "n")

p3e <- ggplot(bronx_monthly, aes(month, n, color = crime_label)) +
  geom_line(linewidth = 0.8) +
  geom_smooth(se = FALSE, linewidth = 0.5, linetype = "dashed", method = "loess",
              span = 0.3) +
  facet_wrap(~ crime_label, scales = "free_y", ncol = 2) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = crime_type_colors, guide = "none") +
  labs(
    title    = "Bronx: Monthly Trends by Crime Type (2022–Present)",
    subtitle = "Solid = actual; dashed = LOESS smoother · Short-term direction",
    x = NULL, y = "Monthly Count",
    caption  = "Source: NYPD Complaint Data"
  )
p3e
ggsave(file.path(OUTPUT_DIR, "03e_monthly_recent.png"),
       p3e, width = 13, height = 10, dpi = 300, bg = "white")

# =============================================================================
# 3F. YEAR-OVER-YEAR CHANGE HEATMAP
# =============================================================================

yoy_change <- bronx_all %>%
  filter(is_seven_major, !is.na(year), year >= 2006, year <= 2024) %>%
  count(year, crime_label, name = "n") %>%
  arrange(crime_label, year) %>%
  group_by(crime_label) %>%
  mutate(
    yoy_pct = (n - lag(n)) / lag(n) * 100
  ) %>%
  ungroup() %>%
  filter(!is.na(yoy_pct))

p3f <- ggplot(yoy_change, aes(year, crime_label, fill = yoy_pct)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%+.0f%%", yoy_pct)), size = 2.5) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                        midpoint = 0, limits = c(-40, 40),
                        oob = squish,
                        labels = function(x) paste0(x, "%")) +
  scale_x_continuous(breaks = seq(2007, 2024, 1), expand = c(0, 0)) +
  labs(
    title    = "Bronx: Year-over-Year % Change by Crime Type",
    subtitle = "Red = increase, Blue = decrease — the COVID spike and aftermath clearly visible",
    x = NULL, y = NULL, fill = "YoY %\nChange",
    caption  = "Source: NYPD Complaint Data"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
p3f
ggsave(file.path(OUTPUT_DIR, "03f_yoy_heatmap.png"),
       p3f, width = 16, height = 6, dpi = 300, bg = "white")

write_csv(shift_share, file.path(OUTPUT_DIR, "03d_shift_share.csv"))
write_csv(pd_change, file.path(OUTPUT_DIR, "03c_pd_desc_changes.csv"))

cat("\n✓ Script 03 complete.\n")
