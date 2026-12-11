# ==============================================================================
# 04_correlation_dynamics.R
# Purpose: Bivariate, partial, and lagged correlation structures
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

cor_vars <- df %>%
  select(ln_gdp_pc, renewable_energy_share, capital_formation, labor_force,
         trade_openness, hdi, rd_expenditure, energy_diversity) %>%
  na.omit()

cor_mat <- cor(cor_vars, method = "pearson")
p_mat   <- cor.mtest(cor_vars, conf.level = 0.95)$p

# Save high-res correlation plot
png(here("output", "figures", "04_correlation_matrix.png"), width = 2400, height = 2200, res = 300)
corrplot(cor_mat, method = "color", type = "upper", order = "hclust",
         p.mat = p_mat, sig.level = 0.05, insig = "blank",
         addCoef.col = "black", number.cex = 0.75, tl.col = "black", tl.srt = 45,
         title = "Pearson Correlation Matrix (p < 0.05 shown)", mar = c(0,0,2,0))
dev.off()
message("[SAVED FIGURE] 04_correlation_matrix.png")

# Lagged correlations (t-1, t-2, t-3) between RE Share and GDP per capita
lag_cor <- df %>%
  group_by(country) %>%
  mutate(
    re_lag1 = lag(renewable_energy_share, 1),
    re_lag2 = lag(renewable_energy_share, 2),
    re_lag3 = lag(renewable_energy_share, 3)
  ) %>%
  ungroup() %>%
  summarise(
    r_lag0 = cor(ln_gdp_pc, renewable_energy_share, use = "complete.obs"),
    r_lag1 = cor(ln_gdp_pc, re_lag1, use = "complete.obs"),
    r_lag2 = cor(ln_gdp_pc, re_lag2, use = "complete.obs"),
    r_lag3 = cor(ln_gdp_pc, re_lag3, use = "complete.obs")
  )

save_tbl(list(
  "Pearson_Matrix" = as.data.frame(cor_mat) %>% rownames_to_column("Variable"),
  "Lagged_Correlations" = lag_cor
), "04_correlation_analysis.xlsx")

message("[INFO] 04_correlation_dynamics.R completed.")
