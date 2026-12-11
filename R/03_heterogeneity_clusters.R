# ==============================================================================
# 03_heterogeneity_clusters.R
# Purpose: Cross-country dispersion, sigma-convergence, PCA, and K-means clustering
# ==============================================================================

if (!exists("theme_academic")) source(here::here("R", "00_setup_and_functions.R"))
df <- readRDS(here("data", "processed", "clean_panel.rds"))

# Country-level summary features for clustering
country_profiles <- df %>%
  group_by(country) %>%
  summarise(
    mean_re_share   = mean(renewable_energy_share, na.rm = TRUE),
    mean_gdp_pc     = mean(gdp_per_capita, na.rm = TRUE),
    mean_hdi        = mean(hdi, na.rm = TRUE),
    mean_rd         = mean(rd_expenditure, na.rm = TRUE),
    mean_diversity  = mean(energy_diversity, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  column_to_rownames("country")

scaled_profiles <- scale(country_profiles)

# PCA Analysis
pca_res <- prcomp(scaled_profiles, center = FALSE, scale. = FALSE)

# K-Means Clustering (k = 3)
set.seed(42)
km_res <- kmeans(scaled_profiles, centers = 3, nstart = 50)
country_profiles$Cluster <- as.factor(km_res$cluster)

# Visualize PCA Biplot with Clusters
p_pca <- fviz_pca_biplot(
  pca_res,
  habillage = country_profiles$Cluster,
  addEllipses = TRUE,
  ellipse.level = 0.75,
  repel = TRUE,
  palette = c("#1b9e77", "#d95f02", "#7570b3"),
  title = "PCA & K-Means Country Typology (2000–2023 Averages)"
) + theme_academic()

save_fig(p_pca, "03_pca_country_clusters.png", width = 11, height = 7)

# Save cluster assignments back to main dataset
cluster_map <- country_profiles %>%
  rownames_to_column("country") %>%
  select(country, Cluster)

df <- df %>% left_join(cluster_map, by = "country")
saveRDS(df, here("data", "processed", "clean_panel.rds"))
save_tbl(list("Country_Clusters" = country_profiles %>% rownames_to_column("Country")), "03_country_clusters.xlsx")

message("[INFO] 03_heterogeneity_clusters.R completed.")
