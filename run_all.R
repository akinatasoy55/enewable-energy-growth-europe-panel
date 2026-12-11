# ==============================================================================
# MASTER REPLICATION SCRIPT
# Project: The Impact of Renewable Energy on Economic Growth (2000-2023)
# Author: Dr. Ahmet Akın Atasoy
# ==============================================================================

message("[START] Initiating full econometric replication pipeline...")

scripts <- c(
  "R/00_setup_and_functions.R",
  "R/01_data_prep_and_eda.R",
  "R/02_trend_and_breaks.R",
  "R/03_heterogeneity_clusters.R",
  "R/04_correlation_dynamics.R",
  "R/05_h1_baseline_econometrics.R",
  "R/06_h2_group_heterogeneity.R",
  "R/07_h3_threshold_models.R",
  "R/08_h4_interaction_mediation.R",
  "R/09_h5_time_varying_events.R",
  "R/10_h6_geographic_analysis.R"
)

for (s in scripts) {
  if (file.exists(s)) {
    message(sprintf("\n[RUNNING] %s", s))
    source(s, encoding = "UTF-8")
  } else {
    warning(sprintf("[SKIPPED] File not found: %s", s))
  }
}

message("\n[DONE] All available scripts executed successfully. Check /output for results.")
