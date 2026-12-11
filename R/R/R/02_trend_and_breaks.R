# ==============================================================================
# 02_trend_and_breaks.R
# Purpose: Aggregate & country-level trends, CAGR calculations, structural breaks
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

# Annual Aggregate Trends
annual_trends <- df %>%
  group_by(year) %>%
  summarise(
    mean_re_share = mean(renewable_energy_share, na.rm = TRUE),
    sd_re_share   = sd(renewable_energy_share, na.rm = TRUE),
    mean_gdp_pc   = mean(gdp_per_capita, na.rm = TRUE),
    mean_co2      = mean(co2_emissions, na.rm = TRUE),
    .groups = "drop"
  )

# Plot: Dual Trajectory of Renewable Share
p_trend <- ggplot(annual_trends, aes(x = year, y = mean_re_share)) +
  geom_ribbon(aes(ymin = mean_re_share - sd_re_share, ymax = mean_re_share + sd_re_share),
              fill = "#2b8cbe", alpha = 0.2) +
  geom_line(color = "#08519c", linewidth = 1.2) +
  geom_point(color = "#08519c", size = 2.5) +
  geom_vline(xintercept = c(2008, 2015, 2020), linetype = "dashed", color = "firebrick", alpha = 0.7) +
  annotate("text", x = c(2008.2, 2015.2, 2020.2), y = max(annual_trends$mean_re_share),
           label = c("2008 Crisis", "Paris Agreement", "COVID-19"), angle = 90, hjust = 1, size = 3, color = "firebrick") +
  labs(
    title = "Evolution of Renewable Energy Share Across Sample (2000–2023)",
    subtitle = "Cross-country mean with +/- 1 SD ribbon and major structural shocks",
    x = "Year", y = "Renewable Energy Share (%)"
  )

save_fig(p_trend, "02_aggregate_re_trend.png")

# Country-level Compound Annual Growth Rate (CAGR)
n_years <- max(df$year) - min(df$year)
cagr_tbl <- df %>%
  group_by(country) %>%
  summarise(
    re_start = first(renewable_energy_share),
    re_end   = last(renewable_energy_share),
    re_cagr  = ((re_end / pmax(re_start, 0.01))^(1 / n_years) - 1) * 100,
    gdp_start = first(gdp_per_capita),
    gdp_end   = last(gdp_per_capita),
    gdp_cagr  = ((gdp_end / gdp_start)^(1 / n_years) - 1) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(re_cagr))

# Structural Break Test (Bai-Perron / F-stats on aggregate series)
ts_re <- ts(annual_trends$mean_re_share, start = min(df$year))
fs_test <- Fstats(ts_re ~ 1)
bp_test <- breakpoints(ts_re ~ 1)
break_years <- annual_trends$year[bp_test$breakpoints]

save_tbl(list(
  "Annual_Trends" = annual_trends,
  "Country_CAGR" = cagr_tbl,
  "Structural_Breaks" = data.frame(Break_Years = paste(break_years, collapse = ", "))
), "02_trends_and_breaks.xlsx")

message("[INFO] 02_trend_and_breaks.R completed.")
