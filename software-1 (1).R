# CUSTOMER SEGMENTATION USING RFM AND K-MEANS CLUSTERING
## SETUP AND LIBRARY LOADING
### Load required libraries
library(tidyverse)    # Data manipulation and visualization
library(lubridate)    # Date-time processing
library(ggplot2)      # Visualization
library(cluster)      # Clustering algorithms
library(factoextra)   # Cluster visualization
library(readr)        # CSV import
### DATA LOADING
customers <- read_csv("olist_customers_dataset.csv")
orders <- read_csv("olist_orders_dataset.csv")
order_items <- read_csv("olist_order_item_dataset.csv")
payments <- read_csv("olist_order_payment_dataset.csv")

### Check data structure
cat("Datasets loaded successfully\n")
cat("Customers:", nrow(customers), "rows\n")
cat("Orders:", nrow(orders), "rows\n")
cat("Order Items:", nrow(order_items), "rows\n")
cat("Payments:", nrow(payments), "rows\n")


### DATA CLEANING AND PRE-PROCESSING
# Filter only delivered orders
orders_delivered <- orders %>%
  filter(order_status == "delivered")
cat("\nDelivered orders:", nrow(orders_delivered), "\n")

### Convert timestamps to proper date format
orders_delivered <- orders_delivered %>%
  mutate(
    order_purchase_timestamp = dmy_hm(order_purchase_timestamp),
    order_approved_at = dmy_hm(order_approved_at),
    order_delivered_customer_date = dmy_hm(order_delivered_customer_date)
  )

## Merge datasets
### Merge orders with order items
order_with_items <- orders_delivered %>%
  inner_join(order_items, by = "order_id")

### Merge with payments
order_with_payments <- order_with_items %>%
  left_join(payments, by = "order_id")

### Merge with customers
final_data <- order_with_payments %>%
  inner_join(customers, by = "customer_id")
cat("Merged dataset:", nrow(final_data), "rows\n")

## Create monetary value
### Calculate total monetary value per order item
final_data <- final_data %>%
  mutate(
    monetary_value = case_when(
      !is.na(payment_value) ~ payment_value,
      TRUE ~ price + freight_value
    )
  )

### Remove missing values
final_data <- final_data %>%
  filter(
    !is.na(customer_id),
    !is.na(order_purchase_timestamp),
    !is.na(monetary_value)
  )
cat("After removing NAs:", nrow(final_data), "rows\n")

## RFM CALCULATION
### Define reference date (max date + 1 day)
reference_date <- max(final_data$order_purchase_timestamp, na.rm = TRUE) + days(1)
cat("\nReference date for Recency:", as.character(reference_date), "\n")


### Calculate RFM metrics per customer
rfm_data <- final_data %>%
  group_by(customer_unique_id) %>%
  summarise(
    Recency = as.numeric(difftime(reference_date, max(order_purchase_timestamp), units = "days")),
    Frequency = n_distinct(order_id),
    Monetary = sum(monetary_value, na.rm = TRUE)
  ) %>%
  ungroup()
cat("\nRFM Data calculated for", nrow(rfm_data), "customers\n")


### Display summary statistics
cat("\n--- RFM Summary Statistics ---\n")
print(summary(rfm_data))

###  Remove outliers (top 1% of Recency and Monetary)
recency_threshold <- quantile(rfm_data$Recency, 0.99, na.rm = TRUE)
monetary_threshold <- quantile(rfm_data$Monetary, 0.99, na.rm = TRUE)
rfm_cleaned <- rfm_data %>%
  filter(
    Recency <= recency_threshold,
    Monetary <= monetary_threshold
  )
cat("\nAfter outlier removal:", nrow(rfm_cleaned), "customers\n")
cat("Removed:", nrow(rfm_data) - nrow(rfm_cleaned), "outliers\n")

### DATA STANDARDIZATION (SCALING)
### Standardize RFM values (z-score normalization)
rfm_scaled <- rfm_cleaned %>%
  mutate(
    Recency_scaled = scale(Recency)[,1],
    Frequency_scaled = scale(Frequency)[,1],
    Monetary_scaled = scale(Monetary)[,1]
  )

### Create matrix for clustering
rfm_matrix <- rfm_scaled %>%
  select(Recency_scaled, Frequency_scaled, Monetary_scaled) %>%
  as.matrix()
cat("\nData standardized successfully\n")

### K-MEANS CLUSTERING (k=4)
#### Set seed for reproducibility
set.seed(123)
### Apply K-Means with k=4
kmeans_model <- kmeans(rfm_matrix, centers = 4, nstart = 25, iter.max = 100)
### Add cluster labels to data
rfm_clustered <- rfm_scaled %>%
  mutate(Cluster = as.factor(kmeans_model$cluster))
cat("\n--- K-Means Clustering Results ---\n")
cat("Number of clusters:", length(unique(kmeans_model$cluster)), "\n")
cat("Cluster sizes:\n")
print(table(kmeans_model$cluster))

### CLUSTER EVALUATION METRICS
#### Calculate Silhouette Score
# For large datasets, calculate metrics on a sample to avoid memory issues
set.seed(123)
sample_size <- min(5000, nrow(rfm_matrix))  # Sample max 5000 customers
sample_indices <- sample(1:nrow(rfm_matrix), sample_size)
# Sample the data
rfm_matrix_sample <- rfm_matrix[sample_indices, ]
cluster_sample <- kmeans_model$cluster[sample_indices]
# Calculate Silhouette Score on sample
silhouette_score <- silhouette(cluster_sample, dist(rfm_matrix_sample))
avg_silhouette <- mean(silhouette_score[, 3])
cat("\n--- Clustering Performance Metrics ---\n")
cat("Evaluated on sample size:", sample_size, "\n")
cat("Average Silhouette Score:", round(avg_silhouette, 4), "\n")
cat("Total within-cluster sum of squares:", round(kmeans_model$tot.withinss, 2), "\n")
cat("Between-cluster sum of squares:", round(kmeans_model$betweenss, 2), "\n")
cat("Ratio (BSS/TSS):", round(kmeans_model$betweenss / kmeans_model$totss, 4), "\n")


### RFM DISTRIBUTIONS (BEFORE CLUSTERING)
### Histogram: Recency Distribution
p1 <- ggplot(rfm_cleaned, aes(x = Recency)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Recency",
    x = "Recency (Days since last purchase)",
    y = "Number of Customers"
  ) +
  theme_minimal()
print(p1)

### Histogram: Frequency Distribution
p2 <- ggplot(rfm_cleaned, aes(x = Frequency)) +
  geom_histogram(bins = 30, fill = "coral", color = "white") +
  labs(
    title = "Distribution of Frequency",
    x = "Frequency (Number of Orders)",
    y = "Number of Customers"
  ) +
  theme_minimal()
print(p2)

### Histogram: Monetary Distribution
p3 <- ggplot(rfm_cleaned, aes(x = Monetary)) +
  geom_histogram(bins = 50, fill = "darkgreen", color = "white") +
  labs(
    title = "Distribution of Monetary Value",
    x = "Monetary (Total Spending)",
    y = "Number of Customers"
  ) +
  theme_minimal()
print(p3)


### CLUSTER VISUALIZATIONS
#### Visualization: Recency vs Monetary scatter plot by cluster
p4 <- ggplot(rfm_clustered, aes(x = Recency, y = Monetary, color = Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "Customer Segments: Recency vs Monetary Value",
    x = "Recency (Days)",
    y = "Monetary Value (R$)",
    color = "Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")
print(p4)


#### Visualization Frequency vs Monetary scatter plot
p5 <- ggplot(rfm_clustered, aes(x = Frequency, y = Monetary, color = Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "Customer Segments: Frequency vs Monetary Value",
    x = "Frequency (Number of Orders)",
    y = "Monetary Value (R$)",
    color = "Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")
print(p5)

#### Visualization Cluster size bar chart
cluster_sizes <- rfm_clustered %>%
  count(Cluster)
p6 <- ggplot(cluster_sizes, aes(x = Cluster, y = n, fill = Cluster)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n), vjust = -0.5) +
  labs(
    title = "Number of Customers per Cluster",
    x = "Cluster",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")
print(p6)

### Visualization 4: Average Monetary value per cluster
cluster_monetary <- rfm_clustered %>%
  group_by(Cluster) %>%
  summarise(Avg_Monetary = mean(Monetary))
p7 <- ggplot(cluster_monetary, aes(x = Cluster, y = Avg_Monetary, fill = Cluster)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0("R$", round(Avg_Monetary, 2))), vjust = -0.5) +
  labs(
    title = "Average Monetary Value per Cluster",
    x = "Cluster",
    y = "Average Monetary Value (R$)"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")
print(p7)


### Visualization Histogram of Recency by Cluster
p8 <- ggplot(rfm_clustered, aes(x = Recency, fill = Cluster)) +
  geom_histogram(bins = 30, alpha = 0.7, position = "identity") +
  facet_wrap(~Cluster, scales = "free_y") +
  labs(
    title = "Recency Distribution by Cluster",
    x = "Recency (Days)",
    y = "Count"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")
print(p8)

### Visualization Boxplots for RFM metrics by cluster
rfm_long <- rfm_clustered %>%
  select(Cluster, Recency, Frequency, Monetary) %>%
  pivot_longer(cols = c(Recency, Frequency, Monetary),
               names_to = "Metric",
               values_to = "Value")
p9 <- ggplot(rfm_long, aes(x = Cluster, y = Value, fill = Cluster)) +
  geom_boxplot() +
  facet_wrap(~Metric, scales = "free_y") +
  labs(
    title = "RFM Metrics by Cluster",
    x = "Cluster",
    y = "Value"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")
print(p9)


#### CLUSTER INTERPRETATION AND PROFILING
#### Calculate cluster profiles
cluster_profiles <- rfm_clustered %>%
  group_by(Cluster) %>%
  summarise(
    Count = n(),
    Avg_Recency = mean(Recency),
    Avg_Frequency = mean(Frequency),
    Avg_Monetary = mean(Monetary),
    Median_Recency = median(Recency),
    Median_Frequency = median(Frequency),
    Median_Monetary = median(Monetary)
  ) %>%
  arrange(Cluster)
cat("\n--- Cluster Profiles ---\n")
print(cluster_profiles)

#### Assign business labels based on RFM characteristics
cluster_labels <- cluster_profiles %>%
  mutate(
    Segment_Name = case_when(
      Avg_Recency < median(Avg_Recency) &
        Avg_Frequency > median(Avg_Frequency) &
        Avg_Monetary > median(Avg_Monetary) ~ "Champions",
      Avg_Recency < median(Avg_Recency) & 
        Avg_Frequency > median(Avg_Frequency) ~ "Loyal Customers",
      
      Avg_Recency > median(Avg_Recency) & 
        Avg_Monetary > median(Avg_Monetary) ~ "High-Value At-Risk",
      
      TRUE ~ "Needs Activation"
    )
  )
cat("\n--- Business Segment Labels ---\n")
print(cluster_labels %>% select(Cluster, Segment_Name, Count, Avg_Recency, Avg_Frequency, Avg_Monetary))


# HIERARCHICAL CLUSTERING
cat("\n=== HIERARCHICAL CLUSTERING ===\n")

# For hierarchical clustering, use a sample due to computational constraints
set.seed(123)
hc_sample_size <- min(10000, nrow(rfm_matrix))
hc_sample_indices <- sample(1:nrow(rfm_matrix), hc_sample_size)
rfm_matrix_hc <- rfm_matrix[hc_sample_indices, ]
# Calculate distance matrix
dist_matrix <- dist(rfm_matrix_hc, method = "euclidean")
# Perform hierarchical clustering using Ward's method
hc_model <- hclust(dist_matrix, method = "ward.D2")
cat("Hierarchical clustering completed on", hc_sample_size, "customers\n")

# Cut dendrogram into 4 clusters
hc_clusters <- cutree(hc_model, k = 4)

# CREATE THE SAMPLE DATAFRAME WITH CLUSTER ASSIGNMENTS (ADD THIS LINE)
rfm_hc_sample <- rfm_scaled[hc_sample_indices, ] %>%
  mutate(HC_Cluster = as.factor(hc_clusters))

# Dendrogram visualization
plot(hc_model, labels = FALSE, hang = -1, main = "Dendrogram - Hierarchical Clustering")
rect.hclust(hc_model, k = 4, border = 2:5)


# Cluster distribution
cat("\nHierarchical Cluster sizes:\n")
print(table(hc_clusters))

# Evaluate hierarchical clustering on sample
hc_silhouette <- silhouette(hc_clusters, dist_matrix)
hc_avg_sil <- mean(hc_silhouette[, 3])

cat("Hierarchical Clustering Silhouette Score:", round(hc_avg_sil, 4), "\n")


# Visualize hierarchical clusters
p_hc1 <- ggplot(rfm_hc_sample, aes(x = Recency, y = Monetary, color = HC_Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "Hierarchical Clustering: Recency vs Monetary",
    subtitle = paste("Ward's Method | Sample:", hc_sample_size, "customers"),
    x = "Recency (Days)",
    y = "Monetary Value (R$)",
    color = "HC Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")
print(p_hc1)

# Frequency vs Monetary
p_hc2 <- ggplot(rfm_hc_sample, aes(x = Frequency, y = Monetary, color = HC_Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "Hierarchical Clustering: Frequency vs Monetary",
    subtitle = paste("Ward's Method | Sample:", hc_sample_size, "customers"),
    x = "Frequency (Orders)",
    y = "Monetary Value (R$)",
    color = "HC Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")
print(p_hc2)


# Cluster profiles for hierarchical clustering
hc_profiles <- rfm_hc_sample %>%
  group_by(HC_Cluster) %>%
  summarise(
    Count = n(),
    Avg_Recency = mean(Recency),
    Avg_Frequency = mean(Frequency),
    Avg_Monetary = mean(Monetary),
    Median_Recency = median(Recency),
    Median_Frequency = median(Frequency),
    Median_Monetary = median(Monetary)
  ) %>%
  arrange(HC_Cluster)
cat("\n--- Hierarchical Clustering Profiles ---\n")
print(hc_profiles)


# Bar chart: Cluster sizes
hc_sizes <- data.frame(table(hc_clusters))
names(hc_sizes) <- c("Cluster", "Count")

p_hc3 <- ggplot(hc_sizes, aes(x = Cluster, y = Count, fill = Cluster)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Count), vjust = -0.5) +
  labs(
    title = "Hierarchical Clustering: Customer Distribution",
    x = "Cluster",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

print(p_hc3)


# Average Monetary by cluster
p_hc4 <- ggplot(hc_profiles, aes(x = HC_Cluster, y = Avg_Monetary, fill = HC_Cluster)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0("R$", round(Avg_Monetary, 2))), vjust = -0.5) +
  labs(
    title = "Hierarchical Clustering: Average Monetary Value",
    x = "Cluster",
    y = "Average Monetary (R$)"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

print(p_hc4)




# Summary comparison with cluster details
cat("\n--- Hierarchical Cluster Summary ---\n")
for(i in 1:4) {
  cat(paste0("\nCluster ", i, ":\n"))
  cat("  Size:", hc_profiles$Count[i], "customers\n")
  cat("  Avg Recency:", round(hc_profiles$Avg_Recency[i], 1), "days\n")
  cat("  Avg Frequency:", round(hc_profiles$Avg_Frequency[i], 2), "orders\n")
  cat("  Avg Monetary: R$", round(hc_profiles$Avg_Monetary[i], 2), "\n")
}



# DBSCAN CLUSTERING
cat("\n=== DBSCAN CLUSTERING ===\n")

# Install dbscan package if needed
if(!require(dbscan)) {
  install.packages("dbscan")
  library(dbscan)
}

# For DBSCAN, use a reasonable sample size
set.seed(123)
dbscan_sample_size <- min(10000, nrow(rfm_matrix))  # Increased to 10k
dbscan_sample_indices <- sample(1:nrow(rfm_matrix), dbscan_sample_size)
rfm_matrix_dbscan <- rfm_matrix[dbscan_sample_indices, ]

cat("DBSCAN will be applied on sample of", dbscan_sample_size, "customers\n")

# Find optimal eps using k-distance plot (k = minPts - 1, typically 4)
kNNdistplot(rfm_matrix_dbscan, k = 4)
abline(h = 0.5, lty = 2, col = "red")
title("k-NN Distance Plot for eps Selection")
cat("Suggested eps value from elbow: ~0.5 (adjust based on plot)\n")

# Apply DBSCAN on SAMPLE (not full dataset)
# Parameters: eps = distance threshold, minPts = minimum points in neighborhood
dbscan_model <- dbscan(rfm_matrix_dbscan, eps = 0.5, minPts = 5)

cat("\nDBSCAN Clustering Results (on sample):\n")
cat("Number of clusters:", max(dbscan_model$cluster), "\n")
cat("Number of noise points:", sum(dbscan_model$cluster == 0), "\n")

# Cluster distribution
cat("\nDBSCAN Cluster sizes:\n")
print(table(dbscan_model$cluster))

# Calculate proportions
cat("\nDBSCAN Cluster proportions:\n")
print(round(prop.table(table(dbscan_model$cluster)) * 100, 2))

# Add DBSCAN clusters to sampled data
rfm_dbscan <- rfm_scaled[dbscan_sample_indices, ] %>%
  mutate(DBSCAN_Cluster = as.factor(dbscan_model$cluster))

# Visualize DBSCAN results - Recency vs Monetary
p_dbscan1 <- ggplot(rfm_dbscan, aes(x = Recency, y = Monetary, color = DBSCAN_Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "DBSCAN Clustering: Recency vs Monetary",
    subtitle = paste0("Sample: ", dbscan_sample_size, " | Clusters: ", max(dbscan_model$cluster), 
                      " | Noise: ", sum(dbscan_model$cluster == 0)),
    x = "Recency (Days)",
    y = "Monetary Value (R$)",
    color = "DBSCAN Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")

print(p_dbscan1)

# Frequency vs Monetary
p_dbscan2 <- ggplot(rfm_dbscan, aes(x = Frequency, y = Monetary, color = DBSCAN_Cluster)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "DBSCAN Clustering: Frequency vs Monetary",
    subtitle = paste0("Sample: ", dbscan_sample_size, " customers"),
    x = "Frequency (Orders)",
    y = "Monetary Value (R$)",
    color = "DBSCAN Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")

print(p_dbscan2)

# Cluster profiles (excluding noise points cluster 0)
dbscan_profiles <- rfm_dbscan %>%
  filter(DBSCAN_Cluster != 0) %>%
  group_by(DBSCAN_Cluster) %>%
  summarise(
    Count = n(),
    Avg_Recency = mean(Recency),
    Avg_Frequency = mean(Frequency),
    Avg_Monetary = mean(Monetary),
    Median_Recency = median(Recency),
    Median_Frequency = median(Frequency),
    Median_Monetary = median(Monetary)
  ) %>%
  arrange(DBSCAN_Cluster)

cat("\n--- DBSCAN Clustering Profiles (excluding noise) ---\n")
print(dbscan_profiles)

# Noise points profile
noise_profile <- rfm_dbscan %>%
  filter(DBSCAN_Cluster == 0) %>%
  summarise(
    Count = n(),
    Avg_Recency = mean(Recency),
    Avg_Frequency = mean(Frequency),
    Avg_Monetary = mean(Monetary)
  )

cat("\n--- Noise Points Profile ---\n")
print(noise_profile)

# Bar chart: Cluster sizes
dbscan_sizes <- data.frame(table(dbscan_model$cluster))
names(dbscan_sizes) <- c("Cluster", "Count")

p_dbscan3 <- ggplot(dbscan_sizes, aes(x = Cluster, y = Count, fill = Cluster)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Count), vjust = -0.5) +
  labs(
    title = "DBSCAN: Customer Distribution by Cluster",
    subtitle = "Cluster 0 = Noise/Outliers",
    x = "Cluster",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")

print(p_dbscan3)

# DBSCAN Silhouette Score (excluding noise points)
if(sum(dbscan_model$cluster > 0) > 1 && length(unique(dbscan_model$cluster[dbscan_model$cluster > 0])) > 1) {
  
  # Get only non-noise points
  non_noise_indices <- which(dbscan_model$cluster > 0)
  rfm_dbscan_clean <- rfm_matrix_dbscan[non_noise_indices, ]
  dbscan_cluster_clean <- dbscan_model$cluster[non_noise_indices]
  
  # Calculate silhouette on a smaller sample if still too large
  if(length(non_noise_indices) > 5000) {
    sil_sample_idx <- sample(1:length(non_noise_indices), 5000)
    rfm_dbscan_clean <- rfm_dbscan_clean[sil_sample_idx, ]
    dbscan_cluster_clean <- dbscan_cluster_clean[sil_sample_idx]
  }
  
  dbscan_silhouette <- silhouette(dbscan_cluster_clean, dist(rfm_dbscan_clean))
  dbscan_avg_sil <- mean(dbscan_silhouette[, 3])
  
  cat("\n--- DBSCAN Evaluation ---\n")
  cat("Average Silhouette Score (excl. noise):", round(dbscan_avg_sil, 4), "\n")
  
  # Silhouette plot
  fviz_silhouette(dbscan_silhouette) +
    labs(title = "Silhouette Plot - DBSCAN (excluding noise)") +
    theme_minimal()
  
} else {
  cat("\nDBSCAN produced too few clusters for silhouette evaluation.\n")
  dbscan_avg_sil <- NA
}

# Summary
cat("\n--- DBSCAN Cluster Summary ---\n")
if(nrow(dbscan_profiles) > 0) {
  for(i in 1:nrow(dbscan_profiles)) {
    cat(paste0("\nCluster ", dbscan_profiles$DBSCAN_Cluster[i], ":\n"))
    cat("  Size:", dbscan_profiles$Count[i], "customers\n")
    cat("  Avg Recency:", round(dbscan_profiles$Avg_Recency[i], 1), "days\n")
    cat("  Avg Frequency:", round(dbscan_profiles$Avg_Frequency[i], 2), "orders\n")
    cat("  Avg Monetary: R$", round(dbscan_profiles$Avg_Monetary[i], 2), "\n")
  }
}

cat("\nNoise Points (Cluster 0):", noise_profile$Count, "customers\n")

# ================================================================================
# SECTION 7B: COMPARISON OF ALL THREE ALGORITHMS
# ================================================================================

cat("\n=== ALGORITHM COMPARISON ===\n")

# Create comparison table
comparison_results <- data.frame(
  Algorithm = c("K-Means", "Hierarchical", "DBSCAN"),
  Num_Clusters = c(
    length(unique(kmeans_model$cluster)),
    length(unique(hc_clusters)),
    max(dbscan_model$cluster)
  ),
  Silhouette_Score = c(
    round(avg_silhouette, 4),
    round(hc_avg_sil, 4),
    ifelse(exists("dbscan_avg_sil"), round(dbscan_avg_sil, 4), NA)
  ),
  Noise_Points = c(0, 0, sum(dbscan_model$cluster == 0)),
  Sample_Size = c(sample_size, hc_sample_size, dbscan_sample_size)
)

cat("\n--- Clustering Algorithm Comparison ---\n")
print(comparison_results)

# Visualization: Silhouette Score Comparison
p_comparison <- ggplot(comparison_results %>% filter(!is.na(Silhouette_Score)), 
                       aes(x = Algorithm, y = Silhouette_Score, fill = Algorithm)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Silhouette_Score), vjust = -0.5) +
  labs(
    title = "Silhouette Score Comparison Across Algorithms",
    subtitle = "Higher score indicates better-defined clusters",
    x = "Clustering Algorithm",
    y = "Silhouette Score"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  ylim(0, max(comparison_results$Silhouette_Score, na.rm = TRUE) * 1.2)

print(p_comparison)


# ================================================================================
# SECTION 7C: ALGORITHM SELECTION JUSTIFICATION
# ================================================================================

cat("\n=== FINAL ALGORITHM SELECTION ===\n")
cat("Based on the comparison metrics:\n\n")

best_algorithm <- comparison_results %>%
  filter(!is.na(Silhouette_Score)) %>%
  arrange(desc(Silhouette_Score)) %>%
  slice(1)

cat("SELECTED ALGORITHM:", best_algorithm$Algorithm, "\n")
cat("Reasons:\n")
cat("1. Highest Silhouette Score:", best_algorithm$Silhouette_Score, "\n")
cat("2. Produces", best_algorithm$Num_Clusters, "interpretable business segments\n")
cat("3. No noise points (unlike DBSCAN)\n")
cat("4. Computationally efficient for large datasets\n")
cat("5. Well-suited for RFM segmentation tasks\n\n")
