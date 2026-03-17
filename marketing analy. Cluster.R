df <- ecommerce_customer_data_first_7000
library(dplyr)

customer_df <- df %>%
  group_by(Customer.ID) %>%
  summarise(
    TotalAmount = sum(Total.Purchase.Amount, na.rm = TRUE),
    AvgAmount = mean(Total.Purchase.Amount, na.rm = TRUE),
    NumPurchases = n(),
    AvgReturns = mean(Returns, na.rm = TRUE),
    Age = first(Age),
    Gender = first(Gender)
  ) %>%
  mutate(
    Gender = ifelse(Gender == "Male", 0, 1),
    AvgReturns = ifelse(is.na(AvgReturns), 0, AvgReturns)
  )
# Select features for clustering
features <- customer_df %>%
  select(TotalAmount, AvgAmount, NumPurchases, AvgReturns, Age, Gender)
# Normalize the selected features
scaled_features <- scale(features)
# Use the elbow method to find optimal number of clusters
library(factoextra)

fviz_nbclust(scaled_features, kmeans, method = "wss") +
  labs(title = "Elbow Method to Determine Optimal k")
# Run k-means clustering with k = 4
set.seed(42)  # for reproducibility
kmeans_result <- kmeans(scaled_features, centers = 4, nstart = 25)

# Add cluster assignments to the original customer data
customer_df$Cluster <- as.factor(kmeans_result$cluster)
# Visualize the clusters in 2D using PCA
fviz_cluster(kmeans_result, data = scaled_features,
             palette = "jco", ggtheme = theme_minimal(),
             main = "Customer Segments (PCA View)")
# Summarize average values per cluster
cluster_summary <- customer_df %>%
  group_by(Cluster) %>%
  summarise(
    AvgSpend = mean(TotalAmount),
    AvgPurchase = mean(AvgAmount),
    PurchaseFreq = mean(NumPurchases),
    AvgReturnRate = mean(AvgReturns),
    AvgAge = mean(Age),
    Count = n()
  )
print(cluster_summary)




