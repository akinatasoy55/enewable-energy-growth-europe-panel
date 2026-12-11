# ==============================================================================
# 01_data_prep_and_eda.R
# Purpose: Data ingestion, missing/outlier audit, descriptive stats, panel balance
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))

# Locate dataset safely
data_candidates <- c(
  here("data", "processed", "panel_data_renewable_energy.xlsx"),
  here("data", "processed", "panel_data_renewable_energy-1.xlsx")
)
data_path <- data_candidates[file.exists(data_candidates)][1]
if (is.na(data_path)) stop("[ERROR] Dataset not found in data/processed/")

raw_df <- read_excel(data_path) %>% clean_names()

# Standardize core variables & create derived metrics
df <- raw_df %>%
  mutate(
    country = as.factor(country),
    year = as.integer(year),
    ln_gdp_pc = log(gdp_per_capita),
    # Safe Shannon diversity index (avoids 0/0 NaN when total_renewable_energy == 0)
    p_hydro = ifelse(total_renewable_energy > 0, hydro_energy / total_renewable_energy, 0),
    p_wind  = ifelse(total_renewable_energy > 0, wind_energy / total_renewable_energy, 0),
    p_solar = ifelse(total_renewable_energy > 0, solar_energy / total_renewable_energy, 0),
    p_bio   = ifelse(total_renewable_energy > 0, bioenergy / total_renewable_energy, 0),
    energy_diversity = -(
      ifelse(p_hydro > 0, p_hydro * log(p_hydro), 0) +
      ifelse(p_wind > 0,  p_wind * log(p_wind), 0) +
      ifelse(p_solar > 0, p_solar * log(p_solar), 0) +
      ifelse(p_bio > 0,   p_bio * log(p_bio), 0)
    )
  ) %>%
  arrange(country, year)

# Panel Balance Check
pdata <- pdata.frame(df, index = c("country", "year"))
pdim_info <- pdim(pdata)
message(sprintf("[INFO] Panel Dimensions: N = %d countries, T = %d years, Balanced = %s",
                pdim_info$nT$n, pdim_info$nT$T, pdim_info$balanced))

# Descriptive Statistics Table
num_vars <- df %>% select(where(is.numeric), -year, -starts_with("p_"))
desc_stats <- psych::describe(num_vars) %>%
  as.data.frame() %>%
  rownames_to_column("Variable") %>%
  select(Variable, n, mean, sd, median, min, max, skew, kurtosis)

save_tbl(list("Descriptive_Stats" = desc_stats), "01_descriptive_statistics.xlsx")

# Save clean processed RDS for fast downstream loading
saveRDS(df, here("data", "processed", "clean_panel.rds"))
message("[INFO] 01_data_prep_and_eda.R completed.")
