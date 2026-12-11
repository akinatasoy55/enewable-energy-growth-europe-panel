# ==============================================================================
# 10_h6_geographic_analysis.R
# Purpose: Hypothesis 6 - Regional heterogeneity, resource specialization & efficiency paradox
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

# Classify countries into European sub-regions
df_geo <- df %>%
  mutate(
    region = case_when(
      country %in% c("Norway", "Sweden", "Finland", "Denmark", "Iceland") ~ "Nordic",
      country %in% c("Germany", "France", "Netherlands", "Belgium", "Austria", "Switzerland", "United Kingdom", "Ireland") ~ "Western_Europe",
      country %in% c("Spain", "Italy", "Portugal", "Greece", "Türkiye", "Turkey") ~ "Southern_Med",
      TRUE ~ "Central_Eastern_Europe"
    )
  )

# Regional Summary Statistics
reg_summary <- df_geo %>%
  group_by(region) %>%
  summarise(
    Countries = n_distinct(country),
    Mean_RE_Share = mean(renewable_energy_share, na.rm = TRUE),
    Mean_Diversity = mean(energy_diversity, na.rm = TRUE),
    Mean_GDP_PC = mean(gdp_per_capita, na.rm = TRUE),
    .groups = "drop"
  )

# Regional Fixed Effects Regressions
reg_models <- map_dfr(unique(df_geo$region), function(r) {
  sub_d <- df_geo %>% filter(region == r)
  mod <- plm(ln_gdp_pc ~ renewable_energy_share + energy_diversity + capital_formation + labor_force + trade_openness,
             data = pdata.frame(sub_d, index = c("country", "year")), model = "within")
  ct <- coeftest(mod, vcov = vcovHC(mod, type = "HC1"))
  as.data.frame(unclass(ct)) %>%
    rownames_to_column("Term") %>%
    mutate(Region = r)
})

# Potential vs. Efficiency Scatter Plot (RE Share vs GDP per Capita by Region)
country_geo_avg <- df_geo %>%
  group_by(country, region) %>%
  summarise(
    Mean_RE = mean(renewable_energy_share, na.rm = TRUE),
    Mean_GDP = mean(gdp_per_capita, na.rm = TRUE),
    .groups = "drop"
  )

p_geo <- ggplot(country_geo_avg, aes(x = Mean_RE, y = Mean_GDP, color = region, label = country)) +
  geom_point(size = 3.5, alpha = 0.85) +
  geom_text_repel(size = 3, max.overlaps = 20) +
  scale_y_continuous(labels = scales::dollar_format()) +
  scale_color_brewer(palette = "Dark2") +
  labs(
    title = "The Potential–Efficiency Paradox Across European Sub-Regions (H6)",
    subtitle = "Average Renewable Energy Share (%) vs. GDP per Capita (2000–2023)",
    x = "Mean Renewable Energy Share (%)", y = "Mean GDP per Capita", color = "Sub-Region"
  )

save_fig(p_geo, "10_h6_regional_potential_efficiency.png", width = 11, height = 7)
save_tbl(list(
  "Regional_Summary" = reg_summary,
  "Regional_FE_Models" = reg_models
), "10_h6_geographic_analysis.xlsx")

message("[INFO] 10_h6_geographic_analysis.R completed.")
