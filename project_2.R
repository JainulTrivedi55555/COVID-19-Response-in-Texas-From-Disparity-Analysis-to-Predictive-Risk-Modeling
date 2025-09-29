# Load required libraries
library("tidyverse")
library("ggplot2")
library("ggrepel")
library("ggcorrplot")
library("DT")
library(dplyr)
library("skimr")

### 1. Data Understanding
### 1.1 Load the Datasets

# Load census data
census_data <- read.csv("C:\\Users\\darsh\\Desktop\\COVID-19\\COVID-19_cases_plus_census.csv")

# Load TX COVID-19 cases
TX_cases_data <- read.csv("C:\\Users\\darsh\\Desktop\\COVID-19\\COVID-19_cases_TX.csv")

# Load mobility report
Mobility_data <- read.csv("C:\\Users\\darsh\\Desktop\\COVID-19\\Global_Mobility_Report.csv")

### 1.2 Inspect the Structure of Each Dataset

str(census_data)
glimpse(census_data)

str(TX_cases_data)
glimpse(TX_cases_data)

str(Mobility_data)
glimpse(Mobility_data)

### 1.3 Summary Statistics

### A. Census Dataset summary

skim_summary1 <- skim(census_data)
print(skim_summary1)

numerical_vars1 <- census_data %>% select_if(is.numeric)
summary(numerical_vars1)

categorical_vars1 <- census_data %>% select_if(is.character) %>% names()

for (var in categorical_vars1) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(census_data[[var]], useNA = "ifany") %>% as.data.frame() %>%
    as_tibble() %>% rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}

### B. COVID-19 TX Dataset summary

skim_summary2 <- skim(TX_cases_data)
print(skim_summary2)

numerical_vars2 <- TX_cases_data %>% select_if(is.numeric)
summary(numerical_vars2)

categorical_vars2 <- TX_cases_data %>% select_if(is.character) %>% names()

for (var in categorical_vars2) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(TX_cases_data[[var]], useNA = "ifany") %>% as.data.frame() %>%
    as_tibble() %>% rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}

### C. Mobility Report Dataset summary

skim_summary3 <- skim(Mobility_data)
print(skim_summary3)

numerical_vars3 <- Mobility_data %>% select_if(is.numeric)
summary(numerical_vars3)

categorical_vars3 <- Mobility_data %>% select_if(is.character) %>% names()

for (var in categorical_vars3) {
  cat("\nFrequency Table for", var, ":\n")
  freq_table <- table(Mobility_data[[var]], useNA = "ifany") %>% as.data.frame() %>%
    as_tibble() %>% rename(Category = Var1, Frequency = Freq)
  print(freq_table)
  cat("\n")
}


----------------------------------------------------------------------------------------------------------


### 2. Data Quality
### 2.1 Missing Values

create_missing_values_table <- function(data, dataset_name) {
  missing_values <- colSums(is.na(data))
  missing_table <- tibble(Feature = names(missing_values), MissingValues = missing_values)
  datatable(missing_table, caption = paste("Missing Values -", dataset_name), options = list(pageLength = 10))
}

handle_missing_values <- function(data, threshold = 0.5) {
  missing_percent <- colMeans(is.na(data))
  cols_to_remove <- names(missing_percent[missing_percent > threshold])
  if (length(cols_to_remove) > 0) {
    cat("Removing columns with more than", threshold * 100, "% missing values:\n")
    print(cols_to_remove)
    data <- data %>% select(-all_of(cols_to_remove))
  } else {
    cat("No columns exceed the missingness threshold.\n")
  }
  return(data)
}

missing_summary <- function(dataset) {
  tibble(Column = names(dataset), MissingValues = colSums(is.na(dataset)))
}

create_missing_values_table(census_data, "Census Dataset")
create_missing_values_table(TX_cases_data, "TX Cases Dataset")
create_missing_values_table(Mobility_data, "Mobility Dataset")

dataset1_clean <- handle_missing_values(census_data, 0.5)
missing_summary(dataset1_clean)

dataset2_clean <- handle_missing_values(TX_cases_data, 0.5)
missing_summary(dataset2_clean)

dataset3_clean <- handle_missing_values(Mobility_data, 0.5)
missing_summary(dataset3_clean)

### 2.2 Remove Duplicate Data

remove_duplicates <- function(data) {
  initial_rows <- nrow(data)
  data_clean <- data %>% distinct()
  final_rows <- nrow(data_clean)
  cat("Removed", initial_rows - final_rows, "duplicate rows.\n")
  return(data_clean)
}

create_duplicate_values_table <- function(data, dataset_name) {
  duplicate_counts <- sapply(data, function(col) sum(duplicated(col)))
  duplicate_table <- tibble(Feature = names(duplicate_counts), DuplicateValues = duplicate_counts)
  datatable(duplicate_table, caption = paste("Duplicate Values -", dataset_name), options = list(pageLength = 10))
}

dataset1_clean <- remove_duplicates(dataset1_clean)
create_duplicate_values_table(dataset1_clean, "Census Dataset (Cleaned)")

dataset2_clean <- remove_duplicates(dataset2_clean)
create_duplicate_values_table(dataset2_clean, "TX Cases Dataset (Cleaned)")

dataset3_clean <- remove_duplicates(dataset3_clean)
create_duplicate_values_table(dataset3_clean, "Mobility Dataset (Cleaned)")

### 2.3 Handling Outliers

cap_outliers <- function(x, lower_p = 0.01, upper_p = 0.99) {
  if (is.numeric(x)) {
    q <- quantile(x, probs = c(lower_p, upper_p), na.rm = TRUE)
    x <- ifelse(x < q[1], q[1], ifelse(x > q[2], q[2], x))
  }
  return(x)
}

count_outliers <- function(x, lower_p = 0.01, upper_p = 0.99) {
  if (is.numeric(x)) {
    q <- quantile(x, probs = c(lower_p, upper_p), na.rm = TRUE)
    sum(x < q[1] | x > q[2], na.rm = TRUE)
  } else NA
}

create_outlier_counts_table <- function(data, dataset_name) {
  outlier_counts <- sapply(data, count_outliers)
  outlier_table <- tibble(Feature = names(outlier_counts), Outliers = outlier_counts)
  print(datatable(outlier_table, caption = paste("Outlier Counts -", dataset_name), options = list(pageLength = 10)))
}

datasets <- list(dataset1_clean, dataset2_clean, dataset3_clean)
dataset_names <- c("Census Dataset", "TX Cases Dataset", "Mobility Dataset")

for (i in seq_along(datasets)) {
  cat("Capping outliers in", dataset_names[i], "...\n")
  numerical_cols <- datasets[[i]] %>% select(where(is.numeric)) %>% names()
  datasets[[i]] <- datasets[[i]] %>% mutate(across(all_of(numerical_cols), ~ cap_outliers(.x)))
  cat("Outliers capped for", dataset_names[i], "\n\n")
  create_outlier_counts_table(datasets[[i]], dataset_names[i])
}

dataset1 <- datasets[[1]]
dataset2 <- datasets[[2]]
dataset3 <- datasets[[3]]

### 2.4 Calculate Statistics for Each numeric variables in Dataset

calculate_statistics <- function(data, dataset_name) {
  numeric_data <- data %>% select(where(is.numeric))
  if (ncol(numeric_data) == 0) {
    cat("No numeric columns found in", dataset_name, "\n")
    return(NULL)
  }
  
  stats_list <- lapply(names(numeric_data), function(var) {
    mean_val <- mean(numeric_data[[var]], na.rm = TRUE)
    median_val <- median(numeric_data[[var]], na.rm = TRUE)
    variance_val <- var(numeric_data[[var]], na.rm = TRUE)
    range_val <- range(numeric_data[[var]], na.rm = TRUE)
    mode_val <- as.numeric(names(sort(table(numeric_data[[var]]), decreasing = TRUE)[1]))
    c(Mean = mean_val, Median = median_val, Variance = variance_val, 
      Range = paste(range_val, collapse = " to "), Mode = mode_val)
  })
  
  stats_df <- as.data.frame(do.call(rbind, stats_list), stringsAsFactors = FALSE)
  stats_df <- cbind(Variable = names(numeric_data), stats_df)
  cat("\nStatistics for", dataset_name, "\n")
  print(stats_df)
  
  for (var in names(numeric_data)) {
    cat("\nVariable:", var, "\n")
    cat("Mean:", mean(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Median:", median(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Variance:", var(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Range:", range(numeric_data[[var]], na.rm = TRUE), "\n")
    cat("Mode:", as.numeric(names(sort(table(numeric_data[[var]]), decreasing = TRUE)[1])), "\n")
    if (var == "total_population") {
      cat("Insight: High variance may suggest mix of urban and rural areas.\n")
    } else if (var == "median_income") {
      cat("Insight: May reveal economic disparities.\n")
    }
  }
}

calculate_statistics(dataset1, "Dataset 1 (Census Dataset)")
calculate_statistics(dataset2, "Dataset 2 (TX Cases Dataset)")
calculate_statistics(dataset3, "Dataset 3 (Mobility Dataset)")

### 2.5 Feature Selection

library(caret)
library(corrplot)
library(dplyr)

remove_low_variance <- function(data, threshold = 0.01) {
  nzv <- nearZeroVar(data, saveMetrics = TRUE)
  features_to_keep <- rownames(nzv[nzv$nzv == FALSE, ])
  data <- data %>% select(all_of(features_to_keep))
  cat("Features kept after variance thresholding:", features_to_keep, "\n")
  return(data)
}

dataset1_var_filtered <- remove_low_variance(dataset1)
dataset2_var_filtered <- remove_low_variance(dataset2)
dataset3_var_filtered <- remove_low_variance(dataset3)

remove_high_correlation <- function(data, threshold = 0.9) {
  numeric_data <- data %>% select(where(is.numeric))
  corr_matrix <- cor(numeric_data, use = "complete.obs")
  corrplot(corr_matrix, method = "circle", type = "upper", tl.cex = 0.8, tl.col = "black")
  high_corr <- findCorrelation(corr_matrix, cutoff = threshold)
  features_to_remove <- colnames(numeric_data)[high_corr]
  data <- data %>% select(-all_of(features_to_remove))
  cat("Removed highly correlated features:", features_to_remove, "\n")
  return(data)
}

dataset1_corr_filtered <- remove_high_correlation(dataset1_var_filtered)
dataset2_corr_filtered <- remove_high_correlation(dataset2_var_filtered)
dataset3_corr_filtered <- remove_high_correlation(dataset3_var_filtered)

select_features <- function(data, dataset_number) {
  if (dataset_number == 1) {
    selected_features <- c("median_income", "black_pop", "amerindian_pop", "other_race_pop", 
                           "commuters_by_public_transportation", "income_per_capita", "vacant_housing_units", 
                           "percent_income_spent_on_rent", "million_dollar_housing_units", 
                           "two_parents_not_in_labor_force_families_with_young_children", 
                           "gini_index", "renter_occupied_housing_units_paying_cash_median_gross_rent")
  } else if (dataset_number == 2) {
    selected_features <- c("county_fips_code", "county_name", "deaths")
  } else if (dataset_number == 3) {
    selected_features <- c("country_region", "sub_region_1", "workplaces_percent_change_from_baseline", 
                           "residential_percent_change_from_baseline")
  } else {
    selected_features <- c()
  }
  data <- data %>% select(all_of(selected_features))
  cat("Selected features for clustering in Dataset", dataset_number, ":", selected_features, "\n")
  return(data)
}

dataset1_final <- select_features(dataset1_corr_filtered, 1)
dataset2_final <- select_features(dataset2_corr_filtered, 2)
dataset3_final <- select_features(dataset3_corr_filtered, 3)

### 2.6 Scaling the Data

scale_data <- function(data) {
  scaled_data <- data %>% mutate(across(where(is.numeric), scale))
  cat("Data has been scaled.\n")
  return(scaled_data)
}

data1 <- scale_data(dataset1_final)
data2 <- scale_data(dataset2_final)
data3 <- scale_data(dataset3_final)


----------------------------------------------------------------------------------------------------------


## 3. Modeling
### 3.1. K-Means Clustering (Method 1)

TX_county <- dataset1_var_filtered %>% filter(state == "TX")
dim(TX_county)

TX_county_scaled <- TX_county %>%
  select(median_income, median_age, poverty, commuters_by_public_transportation) %>%
  scale() %>% as_tibble()

summary(TX_county_scaled)

wcss <- sapply(1:10, function(k) kmeans(TX_county_scaled, centers = k, nstart = 10)$tot.withinss)
plot(1:10, wcss, type = "b", pch = 19, frame = FALSE, xlab = "Number of clusters K", ylab = "Total Within Sum of Squares")
abline(v = 3, col = "red", lty = 2)

km <- kmeans(TX_county_scaled, centers = 3, nstart = 10)
km

ggplot(pivot_longer(as_tibble(km$centers, rownames = "cluster"), cols = colnames(km$centers)),
       aes(y = name, x = value, fill = cluster)) +
  geom_bar(stat = "identity") +
  facet_grid(cols = vars(cluster)) +
  labs(y = "feature", x = "z-scores", title = "Cluster Profiles") +
  guides(fill = "none")

counties_polygon <- as_tibble(map_data("county"))
counties_polygon_TX <- counties_polygon %>% dplyr::filter(region == "texas") %>% rename(c(county = subregion))

TX_county <- TX_county %>% mutate(county = county_name %>% str_to_lower() %>% str_replace('\\s+county\\s*$', ''))

TX_county_clust <- TX_county %>% add_column(cluster = factor(km$cluster))
counties_polygon_TX_clust <- right_join(counties_polygon_TX, TX_county_clust, join_by(county))

ggplot(counties_polygon_TX_clust, aes(long, lat)) +
  geom_polygon(aes(group = group, fill = cluster)) +
  coord_quickmap() +
  labs(title = "Texas Map with clustered counties")

counties_polygon_TX_clust <- right_join(counties_polygon_TX, TX_county_clust, by = join_by(county))

library(tigris)
library(dplyr)
library(sf)
library(stringr)

options(tigris_use_cache = TRUE)

shapefile_path <- "C:\\Users\\darsh\\Downloads\\cb_2022_us_county_20m\\cb_2022_us_county_20m.dbf"
all_counties <- st_read(shapefile_path)
texas_counties <- all_counties[all_counties$STATEFP == "48", ]

texas_counties_area <- texas_counties %>%
  mutate(area_km2 = st_area(geometry) / 1e6)

texas_counties_area <- texas_counties_area %>%
  mutate(NAME = str_to_lower(NAME))

TX_county_d <- texas_counties_area %>%
  left_join(TX_county, by = c("NAME" = "county")) %>%
  mutate(pop_density = total_pop / area_km2)

library(cluster)

silhouette_scores <- silhouette(km$cluster, dist(TX_county_scaled))
plot(silhouette_scores, main = "Silhouette Plot for K-Means Clusters")

TX_county_d <- TX_county_d %>%
  mutate(pop_density = as.numeric(str_replace(pop_density, "\\s*\\[.*\\]", "")))

TX_county_d_numeric <- TX_county_d %>%
  st_drop_geometry() %>%
  select(pop_density, bachelors_degree, median_age, commuters_by_public_transportation)

TX_county_d_scaled <- TX_county_d_numeric %>%
  scale() %>%
  as_tibble()

summary(TX_county_d_scaled)

km2 <- kmeans(TX_county_d_scaled, centers = 4, nstart = 10)
km2

TX_county_clust2 <- TX_county %>% add_column(cluster = factor(km2$cluster))
counties_polygon_TX_clust2 <- right_join(counties_polygon_TX, TX_county_clust2, join_by(county))

ggplot(counties_polygon_TX_clust2, aes(long, lat)) +
  geom_polygon(aes(group = group, fill = cluster)) +
  coord_quickmap() +
  labs(title = "Texas Map with clustered counties")

### 3.3 Agglomerative Hierarchical Clustering

d1 <- dist(TX_county_d_scaled %>% select(pop_density, median_age))
hc1 <- hclust(d1, method = "complete")
plot(hc1, main = "Dendrogram for Two Features")

library(factoextra)
fviz_cluster(list(data = TX_county_d_scaled, cluster = cutree(hc1, k = 4)), geom = "point")

library(dbscan)

TX_county_scaled_DB <- TX_county %>% select(commuters_by_public_transportation, poverty) %>% scale()

kNNdistplot(TX_county_scaled_DB, minPts = 4)
abline(h = .2, col = "red")

db <- dbscan(TX_county_scaled_DB, eps = .3, minPts = 4)
fviz_cluster(db, TX_county_scaled_DB, geom = "point")

### 3.5 t-SNE (t-Distributed Stochastic Neighbor Embedding) for Cluster Visualization

library(Rtsne)

tsne_result <- Rtsne(TX_county_scaled, dims = 2)

tsne_df <- as_tibble(tsne_result$Y) %>%
  mutate(cluster = factor(km$cluster))

ggplot(tsne_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point() +
  labs(title = "t-SNE Visualization of Clusters")

### 3.6 Self-Organizing Map (SOM) Clustering for Texas County Data

library(kohonen)

TX_county_som_data <- as.data.frame(TX_county_scaled) %>%
  mutate(across(everything(), as.numeric))

som_model <- som(
  X = as.matrix(TX_county_som_data),
  grid = somgrid(xdim = 5, ydim = 5, topo = "hexagonal")
)

plot(som_model, main = "Self-Organizing Map (SOM)")
plot(som_model, type = "count", main = "Data Distribution in SOM Grid")

library(tidyr)
cluster_centers <- as.data.frame(km$centers)
cluster_centers$cluster <- factor(1:nrow(cluster_centers))

cluster_centers_long <- pivot_longer(cluster_centers, -cluster, names_to = "feature", values_to = "value")

ggplot(cluster_centers_long, aes(x = feature, y = value, fill = cluster)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~ cluster) +
  labs(title = "Cluster Profiles by Feature", y = "Z-Score", x = "Feature") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

pca <- prcomp(TX_county_scaled, center = TRUE, scale. = TRUE)
pca_df <- data.frame(pca$x[, 1:2], cluster = factor(km$cluster))

ggplot(pca_df, aes(PC1, PC2, color = cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(title = "PCA of Clusters", x = "Principal Component 1", y = "Principal Component 2")

ggplot(counties_polygon_TX_clust, aes(long, lat)) +
  geom_polygon(aes(group = group, fill = cluster), color = "white") +
  coord_quickmap() +
  labs(title = "Geographic Distribution of Clusters in Texas") +
  theme_void()

hc <- hclust(dist(TX_county_scaled), method = "ward.D2")
plot(hc, main = "Dendrogram for Hierarchical Clustering")
rect.hclust(hc, k = 3, border = "red")


----------------------------------------------------------------------------------------------------------


## 4. Comparison of Cluster Solutions
### 4.1 a) Cluster Profiling (Descriptive Statistics of Clusters)

TX_county_clust <- TX_county %>%
  mutate(kmeans_cluster = km$cluster, hclust_cluster = cutree(hc1, k = 4))

TX_county_clust %>%
  group_by(kmeans_cluster) %>%
  summarise(
    median_income = mean(median_income),
    median_age = mean(median_age),
    poverty = mean(poverty),
    commuters_by_public_transportation = mean(commuters_by_public_transportation)
  )

TX_county_clust %>%
  group_by(hclust_cluster) %>%
  summarise(
    median_income = mean(median_income),
    median_age = mean(median_age),
    poverty = mean(poverty),
    commuters_by_public_transportation = mean(commuters_by_public_transportation)
  )

### 4.1 b) Visualizing the Cluster Centers

ggplot(TX_county_clust, aes(x = factor(kmeans_cluster), y = median_income)) +
  geom_boxplot() +
  labs(title = "K-Means Clustering: Median Income by Cluster", x = "Cluster", y = "Median Income")

ggplot(TX_county_clust, aes(x = factor(hclust_cluster), y = median_age)) +
  geom_boxplot() +
  labs(title = "Hierarchical Clustering: Median Age by Cluster", x = "Cluster", y = "Median Age")

### 4.2 Visualizing Cluster Quality
### a) Cluster Visualization using PCA / t-SNE / UMAP

library(Rtsne)
set.seed(123)
tsne_result <- Rtsne(TX_county_scaled)

tsne_df <- data.frame(tsne_result$Y)
colnames(tsne_df) <- c("V1", "V2")
tsne_df$cluster <- factor(km$cluster)

ggplot(tsne_df, aes(x = V1, y = V2, color = cluster)) +
  geom_point() +
  labs(title = "t-SNE Visualization of K-Means Clusters", x = "t-SNE Dimension 1", y = "t-SNE Dimension 2")

### b) Silhouette Plot

library(cluster)

silhouette_kmeans <- silhouette(km$cluster, dist(TX_county_scaled))
plot(silhouette_kmeans, main = "Silhouette Plot for K-Means Clustering")

silhouette_hclust <- silhouette(cutree(hc1, k = 4), dist(TX_county_scaled))
plot(silhouette_hclust, main = "Silhouette Plot for Hierarchical Clustering")

### 4.3 Clustering Quality (Cohesion and Separation)
### a) Cohesion (Within-Cluster Sum of Squared Distances)

within_ss_kmeans <- sum(km$tot.withinss)
print(paste("Within-cluster sum of squared distances (K-Means):", within_ss_kmeans))

d <- dist(TX_county_scaled)
hc2 <- hclust(d, method = "complete")
cutree_hc2 <- cutree(hc2, k = 4)
within_ss_hc <- sum(sapply(unique(cutree_hc2), function(cluster) {
  cluster_points <- TX_county_scaled[cutree_hc2 == cluster, ]
  sum(dist(cluster_points)^2)
}))
print(paste("Within-cluster sum of squared distances (Hierarchical):", within_ss_hc))

### b) Separation (Between-Cluster Sum of Squared Distances)

between_ss_kmeans <- sum(km$betweenss)
print(paste("Between-cluster sum of squared distances (K-Means):", between_ss_kmeans))

separation_hc <- sum(sapply(unique(cutree_hc2), function(cluster) {
  cluster_centroid <- colMeans(TX_county_scaled[cutree_hc2 == cluster, ])
  sum(dist(rbind(cluster_centroid, TX_county_scaled))^2)
}))
print(paste("Between-cluster sum of squared distances (Hierarchical):", separation_hc))

----------------------------------------------------------------------------------------------------------

## 5. Supervised Evaluation

library(dplyr)
library(fpc)
library(mclust)

table(TX_county$poverty_level_category)

km <- kmeans(TX_county_scaled, centers = 3, nstart = 10)
km_clusters <- km$cluster

hc1 <- hclust(dist(TX_county_scaled), method = "complete")
hc_clusters <- cutree(hc1, k = 3)

ARI_km <- adjustedRandIndex(km_clusters, TX_county$poverty_level_category)
ARI_hc <- adjustedRandIndex(hc_clusters, TX_county$poverty_level_category)

print(paste("Adjusted Rand Index (K-Means vs Poverty Level Category):", ARI_km))
print(paste("Adjusted Rand Index (Hierarchical vs Poverty Level Category):", ARI_hc))

library(cluster)
library(factoextra)
library(caret)

num_clusters <- c(3, 4, 5, 6, 7)

kmeans_results <- list()
hierarchical_results <- list()

for (k in num_clusters) {
  kmeans_model <- kmeans(TX_county_scaled, centers = k, nstart = 25)
  kmeans_results[[as.character(k)]] <- kmeans_model
  
  hc_model <- hclust(dist(TX_county_scaled), method = "ward.D2")
  hc_cut <- cutree(hc_model, k = k)
  hierarchical_results[[as.character(k)]] <- hc_cut
}

k <- 4

kmeans_ari <- adjustedRandIndex(kmeans_results[[as.character(k)]]$cluster, TX_county$poverty_level_category)
cat("K-Means ARI for k =", k, ": ", kmeans_ari, "\n")

hc_ari <- adjustedRandIndex(hierarchical_results[[as.character(k)]], TX_county$poverty_level_category)
cat("Hierarchical ARI for k =", k, ": ", hc_ari, "\n")

silhouette_kmeans <- silhouette(kmeans_results[[as.character(k)]]$cluster, dist(TX_county_scaled))
cat("Silhouette Score for K-Means (k =", k, "): ", mean(silhouette_kmeans[, 3]), "\n")

silhouette_hc <- silhouette(hierarchical_results[[as.character(k)]], dist(TX_county_scaled))
cat("Silhouette Score for Hierarchical (k =", k, "): ", mean(silhouette_hc[, 3]), "\n")

## 5. Exceptional Work
### 5.1 K-Means Clustering with Evaluation Using Adjusted Rand Index (ARI)

library(cluster)
library(factoextra)
library(caret)

if ("poverty_level_category" %in% colnames(TX_county)) {
  selected_data <- TX_county[, c(5, 6, 8, 11, 22)]
  selected_data <- na.omit(selected_data)
  
  kmeans_results <- kmeans(selected_data, centers = 4)
  
  print("K-means Clustering Centers:")
  print(kmeans_results$centers)
  
  if (length(kmeans_results$cluster) == length(TX_county$poverty_level_category)) {
    ari_kmeans <- adjustedRandIndex(kmeans_results$cluster, TX_county$poverty_level_category)
    print(paste("Adjusted Rand Index (ARI) for K-Means: ", ari_kmeans))
  } else {
    print("Error: Cluster labels and poverty_level_category do not have the same length.")
  }
} else {
  print("Error: 'poverty_level_category' column not found in the dataset.")
}
