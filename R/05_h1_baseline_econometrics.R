# ==============================================================================
# 05_h1_baseline_econometrics.R
# Purpose: Hypothesis 1 - Baseline panel regressions (Pooled, FE, RE, TWFE, DK-SE, GMM)
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))
pdata <- pdata.frame(df, index = c("country", "year"))

# Core econometric specification
fml_base <- ln_gdp_pc ~ renewable_energy_share + capital_formation + labor_force + trade_openness

# 1. Pooled OLS, Fixed Effects (FE), Random Effects (RE), Two-Way FE
m_pooled <- plm(fml_base, data = pdata, model = "pooling")
m_fe     <- plm(fml_base, data = pdata, model = "within", effect = "individual")
m_re     <- plm(fml_base, data = pdata, model = "random")
m_twfe   <- plm(fml_base, data = pdata, model = "within", effect = "twoways")

# Specification Tests (F-test for FE, Hausman Test for FE vs RE)
f_test_fe   <- pFtest(m_fe, m_pooled)
hausman_res <- tryCatch(phtest(m_fe, m_re), error = function(e) NULL)

message(sprintf("[H1 TEST] Poolability F-test p-val: %.4f", f_test_fe$p.value))
if (!is.null(hausman_res)) message(sprintf("[H1 TEST] Hausman Test p-val: %.4f", hausman_res$p.value))

# Robust Driscoll-Kraay Standard Errors (Controls for Cross-Sectional Dependence & Serial Corr)
dk_fe   <- run_panel_diagnostics(m_fe, pdata, "One-Way Fixed Effects")
dk_twfe <- run_panel_diagnostics(m_twfe, pdata, "Two-Way Fixed Effects")

# Dynamic Panel System GMM (Arellano-Bond / Blundell-Bond)
m_gmm <- tryCatch(
  pgmm(ln_gdp_pc ~ lag(ln_gdp_pc, 1) + renewable_energy_share + capital_formation +
         labor_force + trade_openness | lag(ln_gdp_pc, 2:4),
       data = pdata, effect = "twoways", model = "twosteps", transformation = "ld"),
  error = function(e) {
    warning("[H1 WARNING] System GMM convergence issue: ", e$message)
    return(NULL)
  }
)

# Export summary results to Excel
extract_tidy <- function(ct_obj, model_label) {
  as.data.frame(unclass(ct_obj)) %>%
    rownames_to_column("Term") %>%
    mutate(Model = model_label)
}

h1_results <- bind_rows(
  extract_tidy(coeftest(m_pooled), "Pooled_OLS"),
  extract_tidy(dk_fe, "FE_Driscoll_Kraay"),
  extract_tidy(dk_twfe, "TWFE_Driscoll_Kraay")
)

if (!is.null(m_gmm)) {
  gmm_sum <- summary(m_gmm)$coefficients %>%
    as.data.frame() %>%
    rownames_to_column("Term") %>%
    mutate(Model = "System_GMM")
  h1_results <- bind_rows(h1_results, gmm_sum)
}

save_tbl(list("H1_Baseline_Models" = h1_results), "05_h1_baseline_econometrics.xlsx")
message("[INFO] 05_h1_baseline_econometrics.R completed.")
