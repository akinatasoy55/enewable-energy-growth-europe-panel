# ==============================================================================
# 09_h5_time_varying_events.R
# Purpose: Hypothesis 5 - Rolling-window panel regressions & shock event studies
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

# 1. 8-Year Rolling Window Fixed-Effects Regressions
years <- sort(unique(df$year))
win_size <- 8

rolling_res <- map_dfr(1:(length(years) - win_size + 1), function(i) {
  sub_yrs <- years[i:(i + win_size - 1)]
  sub_df  <- df %>% filter(year %in% sub_yrs)
  mod <- plm(ln_gdp_pc ~ renewable_energy_share + capital_formation + labor_force + trade_openness,
             data = pdata.frame(sub_df, index = c("country", "year")), model = "within")
  ct <- coeftest(mod, vcov = vcovHC(mod, type = "HC1"))
  data.frame(
    Window = paste0(min(sub_yrs), "-", max(sub_yrs)),
    End_Year = max(sub_yrs),
    Coef = ct["renewable_energy_share", "Estimate"],
    SE   = ct["renewable_energy_share", "Std. Error"],
    P_Val = ct["renewable_energy_share", "Pr(>|t|)"]
  )
})

p_roll <- ggplot(rolling_res, aes(x = End_Year, y = Coef)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_ribbon(aes(ymin = Coef - 1.96 * SE, ymax = Coef + 1.96 * SE), fill = "#1b9e77", alpha = 0.2) +
  geom_line(color = "#1b9e77", linewidth = 1.1) +
  geom_point(color = "#1b9e77", size = 2.5) +
  labs(
    title = "Time-Varying Growth Elasticity of Renewable Energy (H5)",
    subtitle = "8-year rolling window Fixed Effects estimates with 95% confidence bands",
    x = "Window End Year", y = "Renewable Share Coefficient"
  )

save_fig(p_roll, "09_h5_rolling_coefficients.png")

# 2. Regime-Shift Event Study (Pre-2008, 2008–2014, Post-2015 Paris, Post-2020 COVID)
df_events <- df %>%
  mutate(
    regime = case_when(
      year < 2008 ~ "1_Pre_Crisis_2000_2007",
      year >= 2008 & year < 2015 ~ "2_Post_GFC_2008_2014",
      year >= 2015 & year < 2020 ~ "3_Post_Paris_2015_2019",
      year >= 2020 ~ "4_Post_COVID_2020_2023"
    )
  )

m_event <- plm(ln_gdp_pc ~ renewable_energy_share * regime + capital_formation + labor_force + trade_openness,
               data = pdata.frame(df_events, index = c("country", "year")), model = "within")
event_ct <- coeftest(m_event, vcov = vcovSCC(m_event, type = "HC1", maxlag = 2))

save_tbl(list(
  "Rolling_Window_8Yr" = rolling_res,
  "Event_Regime_Interactions" = as.data.frame(unclass(event_ct)) %>% rownames_to_column("Term")
), "09_h5_time_varying_events.xlsx")

message("[INFO] 09_h5_time_varying_events.R completed.")
