# ==============================================================================
# 00_setup_and_functions.R
# Purpose: Package management, directory setup, global theme, and helper functions
# ==============================================================================

if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  # Data Manipulation & I/O
  tidyverse, readxl, writexl, here, janitor, scales,
  # Panel & Econometrics
  plm, lmtest, sandwich, car, strucchange, pgmm, systemfit,
  # Statistics, Clustering & PCA
  moments, psych, corrplot, ppcor, cluster, factoextra,
  # Visualization
  ggplot2, gridExtra, viridis, RColorBrewer, pheatmap, ggrepel
)

options(scipen = 999, digits = 4)
set.seed(42)

# Create standard output directories automatically
dir.create(here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)

# Standardized Academic Plot Theme
theme_academic <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 2, hjust = 0),
      plot.subtitle = element_text(color = "grey30", size = base_size - 1, margin = margin(b = 10)),
      plot.caption = element_text(color = "grey50", size = base_size - 2, hjust = 1),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      strip.text = element_text(face = "bold")
    )
}
theme_set(theme_academic())

# Helper function to save plots cleanly at 300 DPI
save_fig <- function(plot_obj, filename, width = 10, height = 6) {
  filepath <- here("output", "figures", filename)
  ggsave(filepath, plot = plot_obj, width = width, height = height, dpi = 300, bg = "white")
  message(sprintf("[SAVED FIGURE] %s", filename))
}

# Helper function to export tables to Excel
save_tbl <- function(df_list, filename) {
  filepath <- here("output", "tables", filename)
  write_xlsx(df_list, path = filepath)
  message(sprintf("[SAVED TABLE] %s", filename))
}

# Robust Econometric Diagnostic & Driscoll-Kraay SE Wrapper
run_panel_diagnostics <- function(model, pdata, model_name = "Model") {
  cat(sprintf("\n--- Diagnostics: %s ---\n", model_name))
  
  bp <- tryCatch(bptest(model), error = function(e) NULL)
  if (!is.null(bp)) cat(sprintf("Breusch-Pagan Heteroskedasticity p-val: %.4f\n", bp$p.value))
  
  bg <- tryCatch(pbgtest(model), error = function(e) NULL)
  if (!is.null(bg)) cat(sprintf("Breusch-Godfrey Serial Corr p-val: %.4f\n", bg$p.value))
  
  cd <- tryCatch(pcdtest(model, test = "cd"), error = function(e) NULL)
  if (!is.null(cd)) cat(sprintf("Pesaran CD Cross-Sectional Dep p-val: %.4f\n", cd$p.value))
  
  dk_vcov <- tryCatch(vcovSCC(model, type = "HC1", maxlag = 2), error = function(e) NULL)
  if (!is.null(dk_vcov)) {
    return(coeftest(model, vcov = dk_vcov))
  } else {
    return(coeftest(model, vcov = vcovHC(model, type = "HC1")))
  }
}

message("[INFO] 00_setup_and_functions.R loaded successfully.")
