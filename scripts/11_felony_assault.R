###############################################################################
# 11_felony_assault.R — Felony Assault Analysis (Citywide + Bronx)
# ───────────────────────────────────────────────────────────────────────────
# Assumes 00_load_data.R already sourced.
# Covers: seasonality, long-term trend, short-term trend, current picture
# by PD code and premise, and borough comparison.
###############################################################################

FA_KY <- 106

fa_city <- complaints_all %>% filter(ky_cd == FA_KY)
fa_bronx <- bronx_all %>% filter(ky_cd == FA_KY)

cat("Citywide FA records:", format(nrow(fa_city), big.mark = ","), "\n")
cat("Bronx FA records:", format(nrow(fa_bronx), big.mark = ","), "\n")

# =============================================================================
# (1) IS FELONY ASSAULT SEASONAL?
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(1) SEASONALITY\n")
cat(strrep("=", 70), "\n")

# Monthly pattern averaged across full years (2006–2025)
fa_seasonal <- fa_city %>%
  filter(!is.na(date), year >= 2006, year <= 2025) %>%
  mutate(month = month(date, label = TRUE, abbr = TRUE)) %>%
  count(year, month, name = "n") %>%
  group_by(month) %>%
  summarise(
    mean_n = mean(n),
    sd_n   = sd(n),
    min_n  = min(n),
    max_n  = max(n),
    .groups = "drop"
  )

cat("\nCitywide FA monthly averages (2006–2025):\n")
print(fa_seasonal)

# Seasonal index (month avg / grand avg)
grand_avg <- mean(fa_seasonal$mean_n)
fa_seasonal <- fa_seasonal %>%
  mutate(seasonal_index = round(mean_n / grand_avg * 100, 1))

cat("\nSeasonal index (100 = average month):\n")
fa_seasonal %>% select(month, seasonal_index) %>% print()

peak <- fa_seasonal %>% slice_max(seasonal_index, n = 1)
trough <- fa_seasonal %>% slice_min(seasonal_index, n = 1)
cat(sprintf("\n  Peak: %s (index %.1f) | Trough: %s (index %.1f)\n",
            peak$month, peak$seasonal_index, trough$month, trough$seasonal_index))
cat(sprintf("  Peak-to-trough ratio: %.2f\n", peak$mean_n / trough$mean_n))

p11_1 <- ggplot(fa_seasonal, aes(month, mean_n)) +
  geom_col(aes(fill = seasonal_index > 100), width = 0.7, show.legend = FALSE) +
  geom_errorbar(aes(ymin = mean_n - sd_n, ymax = mean_n + sd_n),
                width = 0.2, color = "grey40") +
  geom_hline(yintercept = grand_avg, linetype = "dashed", color = "grey50") +
  geom_text(aes(label = sprintf("%.0f", seasonal_index)),
            vjust = -0.5, size = 3, fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#E63946", "FALSE" = "#457B9D")) +
  annotate("text", x = 1.5, y = grand_avg + 30, label = "avg",
           color = "grey50", size = 3) +
  labs(
    title = "Felony Assault: Monthly Seasonality (Citywide, 2006–2025)",
    subtitle = "Numbers = seasonal index (100 = average) · Error bars = ±1 SD",
    x = NULL, y = "Mean Monthly Incidents",
    caption = "Source: NYPD Complaint Data"
  )
print(p11_1)
ggsave(file.path(OUTPUT_DIR, "11_1_fa_seasonality.png"),
       p11_1, width = 11, height = 6, dpi = 300, bg = "white")

# Monthly time series showing seasonal rhythm
fa_monthly_ts <- fa_city %>%
  filter(!is.na(date), year >= 2018, year <= 2025) %>%
  mutate(month_dt = floor_date(date, "month")) %>%
  count(month_dt, name = "n")

p11_1b <- ggplot(fa_monthly_ts, aes(month_dt, n)) +
  geom_line(color = "grey40", linewidth = 0.5) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE,
              color = "#E63946", linewidth = 1) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Felony Assault: Monthly Time Series (Citywide, 2018–2025)",
    subtitle = "Grey = actual, Red = LOESS smoother · Summer peaks clearly visible",
    x = NULL, y = "Monthly Incidents",
    caption = "Source: NYPD Complaint Data"
  )
print(p11_1b)
ggsave(file.path(OUTPUT_DIR, "11_1b_fa_monthly_ts.png"),
       p11_1b, width = 12, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (2) LONG-TERM TREND (since 2006)
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(2) LONG-TERM TREND\n")
cat(strrep("=", 70), "\n")

fa_annual_city <- fa_city %>% build_annual() %>%
  mutate(is_annualized = if_else(year == 2025, FALSE, is_annualized),
         n = if_else(year == 2025, as.numeric(n_raw), n))
fa_annual_bronx <- fa_bronx %>% build_annual() %>%
  mutate(is_annualized = if_else(year == 2025, FALSE, is_annualized),
         n = if_else(year == 2025, as.numeric(n_raw), n))

cat("\nCitywide FA annual:\n")
fa_annual_city %>% filter(year %in% c(2006, 2010, 2014, 2019, 2020, 2022, 2025)) %>% print()

cat("\nBronx FA annual:\n")
fa_annual_bronx %>% filter(year %in% c(2006, 2010, 2014, 2019, 2020, 2022, 2025)) %>% print()

# Citywide + Bronx overlay
fa_combined <- bind_rows(
  fa_annual_city %>% mutate(geo = "Citywide"),
  fa_annual_bronx %>% mutate(geo = "Bronx")
)

p11_2 <- ggplot(fa_combined, aes(year, n, color = geo)) +
  geom_line(linewidth = 1.1) +
  geom_point(
    data = fa_combined %>% filter(year %in% SNAPSHOT_YEARS),
    size = 2.5
  ) +
  geom_text(
    data = fa_combined %>% filter(year %in% SNAPSHOT_YEARS),
    aes(label = comma(n)), vjust = -1.3, size = 3, fontface = "bold",
    show.legend = FALSE
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = c("Citywide" = "grey40", "Bronx" = "#E63946")) +
  labs(
    title = "Felony Assault: Long-Term Trend, 2006–2025",
    subtitle = "Citywide vs Bronx",
    x = NULL, y = "Incidents", color = NULL,
    caption = "Source: NYPD Complaint Data"
  )
print(p11_2)
ggsave(file.path(OUTPUT_DIR, "11_2_fa_long_term.png"),
       p11_2, width = 12, height = 7, dpi = 300, bg = "white")

city_06 <- fa_annual_city$n[fa_annual_city$year == 2006]
city_25 <- fa_annual_city$n[fa_annual_city$year == 2025]
bx_06 <- fa_annual_bronx$n[fa_annual_bronx$year == 2006]
bx_25 <- fa_annual_bronx$n[fa_annual_bronx$year == 2025]

cat(sprintf("\n  Citywide 2006→2025: %+.1f%%\n", (city_25 - city_06)/city_06*100))
cat(sprintf("  Bronx 2006→2025:    %+.1f%%\n", (bx_25 - bx_06)/bx_06*100))

# =============================================================================
# (3) SHORT-TERM TREND (since 2019)
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(3) SHORT-TERM TREND (2019–present)\n")
cat(strrep("=", 70), "\n")

fa_short <- fa_combined %>% filter(year >= 2019)

cat("\nFA since 2019:\n")
fa_short %>%
  select(geo, year, n) %>%
  pivot_wider(names_from = geo, values_from = n) %>%
  print()

p11_3 <- ggplot(fa_short, aes(year, n, color = geo)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_text(aes(label = comma(n)), vjust = -1.3, size = 3.5, fontface = "bold",
            show.legend = FALSE) +
  scale_x_continuous(breaks = 2019:2025) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = c("Citywide" = "grey40", "Bronx" = "#E63946")) +
  labs(
    title = "Felony Assault: Short-Term Trajectory (2019–2025)",
    subtitle = "Post-COVID recovery / persistence",
    x = NULL, y = "Incidents", color = NULL,
    caption = "Source: NYPD Complaint Data"
  )
print(p11_3)
ggsave(file.path(OUTPUT_DIR, "11_3_fa_short_term.png"),
       p11_3, width = 11, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (4) CURRENT PICTURE — BY PD CODE AND PREMISE
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(4) CURRENT PICTURE — PD CODE & PREMISE\n")
cat(strrep("=", 70), "\n")

# ── PD code breakdown (2025 full year, citywide) ────────────────────────────

fa_pd_current <- fa_city %>%
  filter(year == 2025) %>%
  count(pd_desc, name = "n_2025") %>%
  arrange(desc(n_2025)) %>%
  mutate(
    share = round(n_2025 / sum(n_2025) * 100, 1),
    cum_share = cumsum(share)
  )

cat("\nFA by PD description (2025, citywide):\n")
print(fa_pd_current, n = 15, width = Inf)

# Change from 2019
fa_pd_shift <- fa_city %>%
  filter(year %in% c(2019, 2025)) %>%
  count(year, pd_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg = `2025` - `2019`,
    pct_chg = if_else(`2019` > 0, round(chg / `2019` * 100, 1), NA_real_)
  ) %>%
  arrange(desc(chg))

cat("\nFA PD description changes (2019→2025, citywide, top 10 increases):\n")
print(head(fa_pd_shift, 10), width = Inf)

# Bar chart: top PD codes current
top_pds <- head(fa_pd_current, 8)

p11_4a <- ggplot(top_pds, aes(reorder(str_wrap(pd_desc, 30), n_2025), n_2025)) +
  geom_col(fill = "#F77F00", width = 0.7) +
  geom_text(aes(label = sprintf("%s (%s%%)", comma(n_2025), share)),
            hjust = -0.05, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_x_discrete() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(
    title = "Felony Assault: Top PD Descriptions (Citywide, 2025)",
    x = NULL, y = "Incidents",
    caption = "Source: NYPD Complaint Data"
  )
print(p11_4a)
ggsave(file.path(OUTPUT_DIR, "11_4a_fa_pd_codes.png"),
       p11_4a, width = 12, height = 6, dpi = 300, bg = "white")

# ── Premise breakdown ────────────────────────────────────────────────────────

fa_prem <- fa_city %>%
  filter(year == 2025) %>%
  mutate(prem_typ_desc = str_to_upper(coalesce(prem_typ_desc, "UNKNOWN"))) %>%
  count(prem_typ_desc, name = "n_2025") %>%
  arrange(desc(n_2025)) %>%
  mutate(
    share = round(n_2025 / sum(n_2025) * 100, 1),
    cum_share = cumsum(share)
  )

cat("\nFA by premise type (2025, citywide):\n")
print(head(fa_prem, 12), width = Inf)

# Premise change
fa_prem_shift <- fa_city %>%
  filter(year %in% c(2019, 2025)) %>%
  mutate(prem_typ_desc = str_to_upper(coalesce(prem_typ_desc, "UNKNOWN"))) %>%
  count(year, prem_typ_desc, name = "n") %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(chg = `2025` - `2019`) %>%
  arrange(desc(chg))

cat("\nPremise changes (2019→2025, top increases):\n")
print(head(fa_prem_shift, 10), width = Inf)

top_prems <- head(fa_prem, 8)

p11_4b <- ggplot(top_prems, aes(reorder(str_wrap(prem_typ_desc, 25), n_2025), n_2025)) +
  geom_col(fill = "#457B9D", width = 0.7) +
  geom_text(aes(label = sprintf("%s (%s%%)", comma(n_2025), share)),
            hjust = -0.05, size = 3.2, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(
    title = "Felony Assault: Top Premise Types (Citywide, 2025)",
    x = NULL, y = "Incidents",
    caption = "Source: NYPD Complaint Data"
  )
print(p11_4b)
ggsave(file.path(OUTPUT_DIR, "11_4b_fa_premises.png"),
       p11_4b, width = 12, height = 6, dpi = 300, bg = "white")

# =============================================================================
# (5) BOROUGH COMPARISON
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("(5) BOROUGH COMPARISON\n")
cat(strrep("=", 70), "\n")

fa_boro <- fa_city %>% build_annual(boro_nm) %>%
  mutate(is_annualized = if_else(year == 2025, FALSE, is_annualized),
         n = if_else(year == 2025, as.numeric(n_raw), n))

# Snapshot table
fa_boro_snap <- fa_boro %>%
  filter(year %in% c(2006, 2014, 2019, 2025)) %>%
  select(boro_nm, year, n) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    chg_06_25 = `2025` - `2006`,
    pct_06    = round(chg_06_25 / `2006` * 100, 1),
    chg_19_25 = `2025` - `2019`,
    pct_19    = round(chg_19_25 / `2019` * 100, 1)
  )

cat("\nFA by borough (snapshot):\n")
print(fa_boro_snap, width = Inf)

p11_5 <- ggplot(fa_boro, aes(year, n, color = boro_nm)) +
  geom_line(linewidth = 1) +
  geom_point(
    data = fa_boro %>% filter(year %in% c(2006, 2019, 2025)),
    size = 2.5
  ) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = boro_colors) +
  labs(
    title = "Felony Assault by Borough, 2006–2025",
    x = NULL, y = "Incidents", color = NULL,
    caption = "Source: NYPD Complaint Data"
  )
print(p11_5)
ggsave(file.path(OUTPUT_DIR, "11_5_fa_by_boro.png"),
       p11_5, width = 12, height = 7, dpi = 300, bg = "white")

# Indexed to 2006
fa_boro_idx <- fa_boro %>%
  group_by(boro_nm) %>%
  filter(any(year == 2006 & n > 0)) %>%
  mutate(index = n / n[year == 2006][1] * 100) %>%
  ungroup()

p11_5b <- ggplot(fa_boro_idx, aes(year, index, color = boro_nm)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_color_manual(values = boro_colors) +
  labs(
    title = "Felony Assault Indexed to 2006 = 100, by Borough",
    subtitle = "Which borough's FA problem grew most relative to baseline?",
    x = NULL, y = "Index (2006 = 100)", color = NULL,
    caption = "Source: NYPD Complaint Data"
  )
print(p11_5b)
ggsave(file.path(OUTPUT_DIR, "11_5b_fa_boro_indexed.png"),
       p11_5b, width = 12, height = 7, dpi = 300, bg = "white")

# Borough shares
fa_boro_share <- fa_boro %>%
  group_by(year) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p11_5c <- ggplot(fa_boro_share, aes(year, share, fill = boro_nm)) +
  geom_area(alpha = 0.85) +
  scale_x_continuous(breaks = SNAPSHOT_YEARS) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = boro_colors) +
  labs(
    title = "Felony Assault: Borough Share Over Time",
    subtitle = "Proportional stacked area — which boroughs are gaining share?",
    x = NULL, y = "Share", fill = NULL,
    caption = "Source: NYPD Complaint Data"
  )
print(p11_5c)
ggsave(file.path(OUTPUT_DIR, "11_5c_fa_boro_shares.png"),
       p11_5c, width = 12, height = 7, dpi = 300, bg = "white")

cat("\n", strrep("=", 70), "\n")
cat("FELONY ASSAULT ANALYSIS COMPLETE\n")
cat(strrep("=", 70), "\n")