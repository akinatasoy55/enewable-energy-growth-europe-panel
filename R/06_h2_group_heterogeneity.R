# ==============================================================================
# 06_h2_group_heterogeneity.R
# Purpose: Hypothesis 2 - Subgroup heterogeneity (HDI, R&D/Tech, GDP levels) & Chow tests
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

# Create median-split structural regimes based on country-level averages
country_medians <- df %>%
  group_by(country) %>%
  summarise(
    avg_hdi = mean(hdi, na.rm = TRUE),
    avg_rd  = mean(rd_expenditure, na.rm = TRUE),
    avg_gdp = mean(gdp_per_capita, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    hdi_group  = ifelse(avg_hdi >= median(avg_hdi, na.rm = TRUE), "High_HDI", "Low_Moderate_HDI"),
    tech_group = ifelse(avg_rd >= median(avg_rd, na.rm = TRUE), "High_Tech_RD", "Low_Moderate_RD"),
    inc_group  = ifelse(avg_gdp >= median(avg_gdp, na.rm = TRUE), "High_Income", "Upper_Middle_Income")
  )

df_het <- df %>% left_join(country_medians %>% select(country, hdi_group, tech_group, inc_group), by = "country")
pdata_het <- pdata.frame(df_het, index = c("country", "year"))

fml_base <- ln_gdp_pc ~ renewable_energy_share + capital_formation + labor_force + trade_openness

# Estimate FE models across regimes
run_subgroup_fe <- function(sub_data, label) {
  mod <- plm(fml_base, data = pdata.frame(sub_data, index = c("country", "year")), model = "within")
  ct  <- coeftest(mod, vcov = vcovSCC(mod, type = "HC1", maxlag = 2))
  as.data.frame(unclass(ct)) %>%
    rownames_to_column("Term") %>%
    mutate(Subgroup = label, N_obs = nobs(mod))
}

het_summary <- bind_rows(
  run_subgroup_fe(filter(df_het, hdi_group == "High_HDI"), "High HDI"),
  run_subgroup_fe(filter(df_het, hdi_group == "Low_Moderate_HDI"), "Low/Moderate HDI"),
  run_subgroup_fe(filter(df_het, tech_group == "High_Tech_RD"), "High R&D"),
  run_subgroup_fe(filter(df_het, tech_group == "Low_Moderate_RD"), "Low/Moderate R&D"),
  run_subgroup_fe(filter(df_het, inc_group == "High_Income"), "High Income"),
  run_subgroup_fe(filter(df_het, inc_group == "Upper_Middle_Income"), "Upper-Middle Income")
)

# Poolability / Structural Break test across HDI groups
chow_hdi <- pooltest(fml_base, data = pdata_het, index = c("country", "year"), model = "within")
message(sprintf("[H2 TEST] Panel Poolability across cross-sections p-val: %.4f", chow_hdi$p.value))

# Coefficient comparison plot for Renewable Energy Share
re_het_plot_df <- het_summary %>%
  filter(Term == "renewable_energy_share") %>%
  rename(Estimate = Estimate, SE = `Std. Error`)

p_het <- ggplot(re_het_plot_df, aes(x = reorder(Subgroup, Estimate), y = Estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(ymin = Estimate - 1.96 * SE, ymax = Estimate + 1.96 * SE),
                  color = "#08519c", size = 0.8) +
  coord_flip() +
  labs(
    title = "Heterogeneous Impact of Renewable Energy Share on Growth (H2)",
    subtitle = "Fixed Effects estimates with 95% Driscoll-Kraay confidence intervals across country regimes",
    x = "Country Regime", y = "Estimated Elasticity / Semi-Elasticity"
  )

save_fig(p_het, "06_h2_subgroup_heterogeneity.png")
save_tbl(list("H2_Subgroup_Regressions" = het_summary), "06_h2_group_heterogeneity.xlsx")
message("[INFO] 06_h2_group_heterogeneity.R completed.")
