# ==============================================================================
# 08_h4_interaction_mediation.R
# Purpose: Hypothesis 4 - Moderating interactions (RE x HDI, RE x R&D) & Mediation
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))
pdata <- pdata.frame(df, index = c("country", "year"))

# Center variables to reduce multicollinearity in interaction terms
df_int <- df %>%
  mutate(
    re_c  = scale(renewable_energy_share, scale = FALSE)[,1],
    hdi_c = scale(hdi, scale = FALSE)[,1],
    rd_c  = scale(rd_expenditure, scale = FALSE)[,1]
  )
pdata_int <- pdata.frame(df_int, index = c("country", "year"))

# Interaction Models (Fixed Effects)
m_int_hdi <- plm(ln_gdp_pc ~ re_c * hdi_c + capital_formation + labor_force + trade_openness,
                 data = pdata_int, model = "within")
m_int_rd  <- plm(ln_gdp_pc ~ re_c * rd_c + capital_formation + labor_force + trade_openness,
                 data = pdata_int, model = "within")

ct_int_hdi <- coeftest(m_int_hdi, vcov = vcovSCC(m_int_hdi, type = "HC1", maxlag = 2))
ct_int_rd  <- coeftest(m_int_rd,  vcov = vcovSCC(m_int_rd,  type = "HC1", maxlag = 2))

# Panel Fixed-Effects Baron-Kenny & Sobel Mediation Test (RE -> R&D -> GDP)
step1_total  <- plm(ln_gdp_pc ~ renewable_energy_share + capital_formation + labor_force + trade_openness,
                    data = pdata, model = "within")
step2_path_a <- plm(rd_expenditure ~ renewable_energy_share + capital_formation + labor_force + trade_openness,
                    data = pdata, model = "within")
step3_direct <- plm(ln_gdp_pc ~ renewable_energy_share + rd_expenditure + capital_formation + labor_force + trade_openness,
                    data = pdata, model = "within")

a_coef <- coef(step2_path_a)["renewable_energy_share"]
a_se   <- sqrt(vcovSCC(step2_path_a, type = "HC1")["renewable_energy_share", "renewable_energy_share"])
b_coef <- coef(step3_direct)["rd_expenditure"]
b_se   <- sqrt(vcovSCC(step3_direct, type = "HC1")["rd_expenditure", "rd_expenditure"])

indirect_effect <- a_coef * b_coef
sobel_se        <- sqrt(b_coef^2 * a_se^2 + a_coef^2 * b_se^2)
sobel_z         <- indirect_effect / sobel_se
sobel_p         <- 2 * (1 - pnorm(abs(sobel_z)))

med_summary <- data.frame(
  Path_A_RE_to_RD = a_coef,
  Path_B_RD_to_GDP = b_coef,
  Indirect_Effect = indirect_effect,
  Sobel_SE = sobel_se,
  Sobel_Z = sobel_z,
  Sobel_P_Value = sobel_p
)

save_tbl(list(
  "Interaction_HDI" = as.data.frame(unclass(ct_int_hdi)) %>% rownames_to_column("Term"),
  "Interaction_RD"  = as.data.frame(unclass(ct_int_rd)) %>% rownames_to_column("Term"),
  "Mediation_Sobel" = med_summary
), "08_h4_interaction_mediation.xlsx")

message("[INFO] 08_h4_interaction_mediation.R completed.")
