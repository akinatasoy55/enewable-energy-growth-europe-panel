# renewable-energy-growth-europe-panel
# The Impact of Renewable Energy on Economic Growth in Selected European Countries and Türkiye (2000–2023)

[![R](https://img.shields.io/badge/R-%3E%3D%204.3.0-blue.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-green.svg)](https://opensource.org/licenses/MIT)
[![Status](https://img.shields.io/badge/Replication-Complete-success.svg)]()

## Overview
This repository contains the complete econometric replication package for the doctoral dissertation **"The Impact of Renewable Energy on Economic Growth in Selected European Countries and Türkiye (2000–2023)"** (*Ondokuz Mayıs University, Institute of Social Sciences, 2026*).

The study investigates the dynamic, non-linear, and heterogeneous macroeconomic effects of renewable energy transition across a balanced panel of **24 selected European countries and Türkiye** ($N = 25$, $T = 24$, 600 country-year observations). Missing historical observations in the macro-panel were systematically imputed using **Long Short-Term Memory (LSTM)** deep learning architecture prior to econometric estimation.

---

## Econometric Architecture & Hypotheses (H1–H6)

The analytical pipeline is structured into modular R scripts testing six core empirical hypotheses:

| Hypothesis | Empirical Focus | Econometric Methodology | Script |
| :--- | :--- | :--- | :--- |
| **H1 (Baseline Effect)** | Aggregate growth elasticity of renewable energy share | Pooled OLS, One-Way & Two-Way Fixed Effects (FE), Random Effects (RE), Driscoll-Kraay Robust SE, System GMM | `R/05_h1_baseline_econometrics.R` |
| **H2 (Subgroup Heterogeneity)** | Structural divergence across development, R&D, and income regimes | Median-Split Regime Regressions (HDI, R&D Expenditure, GDP per Capita) & Panel Poolability (Chow) Tests | `R/06_h2_group_heterogeneity.R` |
| **H3 (Threshold & Non-Linearity)** | Critical renewable share cutoffs and diminishing/accelerating returns | Quadratic FE Specifications & Hansen-Style Grid Search Threshold Regression (15%–85% Trimming) | `R/07_h3_threshold_models.R` |
| **H4 (Interaction & Mediation)** | Absorptive capacity and innovation transmission channels | Mean-Centered Moderation Terms ($\text{RE} \times \text{HDI}$, $\text{RE} \times \text{R\&D}$) & Panel Baron-Kenny / Sobel Mediation | `R/08_h4_interaction_mediation.R` |
| **H5 (Time-Varying Dynamics)** | Structural stability across global macroeconomic and policy shocks | 8-Year Rolling-Window FE Regressions & Regime Event Study (2008 GFC, 2015 Paris Agreement, 2020 COVID-19) | `R/09_h5_time_varying_events.R` |
| **H6 (Geographic Specialization)** | Sub-regional dynamics and the *Potential–Efficiency Paradox* | Regional FE Regressions (Nordic, Western, Southern/Med, CEE) & Shannon Energy Diversity Index | `R/10_h6_geographic_analysis.R` |

---

## Repository Structure

```text
renewable-energy-growth-europe-panel/
├── README.md                         # Project documentation and methodology overview
├── CITATION.cff                      # Standardized academic citation metadata
├── LICENSE                           # MIT Open-Source License
├── .gitignore                        # R environment and temporary file exclusions
├── run_all.R                         # Master script to execute the full pipeline end-to-end
│
├── data/
│   └── processed/
│       └── panel_data_renewable_energy.xlsx  # LSTM-imputed balanced panel dataset (2000–2023)
│
├── R/
│   ├── 00_setup_and_functions.R      # Package management, academic theme, diagnostic & export helpers
│   ├── 01_data_prep_and_eda.R        # Data ingestion, Shannon diversity index, panel balance check
│   ├── 02_trend_and_breaks.R         # Aggregate trajectories, CAGR calculations, Bai-Perron structural breaks
│   ├── 03_heterogeneity_clusters.R   # Cross-country dispersion, PCA dimensionality reduction, K-means clustering
│   ├── 04_correlation_dynamics.R     # Bivariate, partial, and lagged correlation matrices
│   ├── 05_h1_baseline_econometrics.R # H1: Static & dynamic panel estimations with Driscoll-Kraay SE
│   ├── 06_h2_group_heterogeneity.R   # H2: HDI, R&D, and income subgroup regressions
│   ├── 07_h3_threshold_models.R      # H3: Non-linear quadratic and grid-search threshold models
│   ├── 08_h4_interaction_mediation.R # H4: Moderating interactions and Sobel mediation analysis
│   ├── 09_h5_time_varying_events.R   # H5: Rolling-window estimates and shock regime interactions
│   └── 10_h6_geographic_analysis.R   # H6: European sub-regional regressions and potential-efficiency mapping
│
└── output/                           # Auto-generated upon execution
    ├── figures/                      # High-resolution (300 DPI) publication-ready plots
    └── tables/                       # Multi-sheet Excel workbooks of regression & test outputs
