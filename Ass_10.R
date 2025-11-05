# Load required libraries
library(dplyr)
library(ggplot2)
library(cluster)
library(factoextra)

# Load dataset
df <- read.csv("C:/Users/marya/OneDrive/Desktop/amazon.csv", stringsAsFactors = FALSE)

# Data cleaning and transformation
df <- df %>%
  mutate(
    discounted_price = as.numeric(gsub("[₹,]", "", discounted_price)),
    actual_price = as.numeric(gsub("[₹,]", "", actual_price)),
    rating = as.numeric(gsub("[^0-9.]", "", rating)),
    rating_count = as.numeric(gsub("[^0-9]", "", rating_count))
  )

# Handle missing values
df$rating[is.na(df$rating)] <- mean(df$rating, na.rm = TRUE)
df$rating_count[is.na(df$rating_count)] <- mean(df$rating_count, na.rm = TRUE)

# Log transformation
df <- df %>%
  mutate(
    log_discounted = log(discounted_price + 1),
    log_actual = log(actual_price + 1),
    log_rating_count = log(rating_count + 1)
  )

# Select features for clustering
cluster_data <- df %>%
  select(log_discounted, log_actual, log_rating_count)

# Standardize the data
cluster_scaled <- scale(cluster_data)

# Determine the optimal number of clusters using Elbow method
fviz_nbclust(cluster_scaled, kmeans, method = "wss") +
  ggtitle("Elbow Method for Optimal K")

# K-Means Clustering
set.seed(123)
kmeans_model <- kmeans(cluster_scaled, centers = 3, nstart = 25)
df$kmeans_cluster <- as.factor(kmeans_model$cluster)

# Visualize K-Means Clusters
fviz_cluster(
  kmeans_model,
  data = cluster_scaled,
  geom = "point",
  ellipse.type = "norm",
  palette = "jco",
  ggtheme = theme_minimal()
)

# Hierarchical Clustering
d <- dist(cluster_scaled, method = "euclidean")
hclust_model <- hclust(d, method = "ward.D2")

# Plot Dendrogram
plot(
  hclust_model,
  labels = FALSE,
  hang = -1,
  main = "Hierarchical Clustering Dendrogram"
)

# Cut tree into 3 clusters
df$hclust_cluster <- as.factor(cutree(hclust_model, k = 3))

# Visualize Hierarchical Clusters
fviz_cluster(
  list(data = cluster_scaled, cluster = df$hclust_cluster),
  geom = "point",
  ellipse.type = "norm",
  palette = "jco",
  ggtheme = theme_minimal()
)

# Compare Cluster Means - KMeans
aggregate(
  df[, c("discounted_price", "actual_price", "rating", "rating_count")],
  by = list(KMeans = df$kmeans_cluster),
  FUN = mean
)

# Compare Cluster Means - Hierarchical
aggregate(
  df[, c("discounted_price", "actual_price", "rating", "rating_count")],
  by = list(Hierarchical = df$hclust_cluster),
  FUN = mean
)
