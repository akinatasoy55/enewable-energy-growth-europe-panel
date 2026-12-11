# ==============================================================================
# 07_h3_threshold_models.R
# Purpose: Hypothesis 3 - Non-linearities & Hansen-style grid-search threshold model
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))
pdata <- pdata.frame(df, index = c("country", "year"))

# 1. Quadratic Non-Linearity Test (Inverted-U / U-Shape check)
m_quad <- plm(ln_gdp_pc ~ renewable_energy_share + I(renewable_energy_share^2) +
                capital_formation + labor_force + trade_openness,
              data = pdata, model = "within")
quad_ct <- coeftest(m_quad, vcov = vcovSCC(m_quad, type = "HC1", maxlag = 2))

# 2. Fixed-Effects Grid Search for Single Threshold (Trimming 15% tails)
q_grid <- quantile(df$renewable_energy_share, probs = seq(0.15, 0.85, by = 0.01), na.rm = TRUE)
ssr_results <- map_dfr(q_grid, function(gamma) {
  df_tmp <- df %>%
    mutate(
      re_low  = ifelse(renewable_energy_share <= gamma, renewable_energy_share, 0),
      re_high = ifelse(renewable_energy_share > gamma, renewable_energy_share, 0)
    )
  mod <- plm(ln_gdp_pc ~ re_low + re_high + capital_formation + labor_force + trade_openness,
             data = pdata.frame(df_tmp, index = c("country", "year")), model = "within")
  data.frame(Threshold = gamma, SSR = sum(residuals(mod)^2))
})

optimal_gamma <- ssr_results$Threshold[which.min(ssr_results$SSR)]
message(sprintf("[H3 RESULT] Optimal Renewable Energy Share Threshold: %.2f%%", optimal_gamma))

# Estimate final regime-dependent FE model at optimal threshold
df_thresh <- df %>%
  mutate(
    re_below_thresh = ifelse(renewable_energy_share <= optimal_gamma, renewable_energy_share, 0),
    re_above_thresh = ifelse(renewable_energy_share > optimal_gamma, renewable_energy_share, 0)
  )

m_thresh <- plm(ln_gdp_pc ~ re_below_thresh + re_above_thresh +
                  capital_formation + labor_force + trade_openness,
                data = pdata.frame(df_thresh, index = c("country", "year")), model = "within")
thresh_ct <- coeftest(m_thresh, vcov = vcovSCC(m_thresh, type = "HC1", maxlag = 2))

# Plot SSR Profile across Threshold Candidates
p_ssr <- ggplot(ssr_results, aes(x = Threshold, y = SSR)) +
  geom_line(color = "#2b8cbe", linewidth = 1) +
  geom_vline(xintercept = optimal_gamma, linetype = "dashed", color = "firebrick", linewidth = 0.9) +
  annotate("text", x = optimal_gamma + 1, y = max(ssr_results$SSR),
           label = sprintf("Optimal Threshold = %.2f%%", optimal_gamma), color = "firebrick", hjust = 0) +
  labs(
    title = "Fixed-Effects Threshold Grid Search Profile (H3)",
    subtitle = "Sum of Squared Residuals (SSR) across candidate renewable share cutoffs (15%–85% quantiles)",
    x = "Renewable Energy Share Threshold (%)", y = "Sum of Squared Residuals (SSR)"
  )

save_fig(p_ssr, "07_h3_threshold_ssr_profile.png")
save_tbl(list(
  "Quadratic_FE" = as.data.frame(unclass(quad_ct)) %>% rownames_to_column("Term"),
  "Threshold_FE" = as.data.frame(unclass(thresh_ct)) %>% rownames_to_column("Term"),
  "SSR_Grid" = ssr_results
), "07_h3_threshold_models.xlsx")

message("[INFO] 07_h3_threshold_models.R completed.")
