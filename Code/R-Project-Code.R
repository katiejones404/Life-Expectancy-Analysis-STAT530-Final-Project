#BLANK SCRIPT
library(dplyr)

# Read the CSV file
# Remove all rows with any missing (NA or empty) values
data <- read.csv("../Data/LifeExpectancy_PCA.csv", stringsAsFactors = FALSE)
clean_data <- data %>%
  filter(if_all(everything(), ~ . != "" & !is.na(.))) %>%
  filter(Year == 2014)
cat("Rows:", nrow(pca_vars), "Cols:", ncol(pca_vars), "\n")

head(clean_data)
# (Optional) Save the cleaned data to a new CSV file
#write.csv(clean_data, "./Life_Expectancy_PCA_clean.csv", row.names = FALSE)

pca_vars <- clean_data %>% select(where(is.numeric)) %>% select(-Year)
head(pca_vars)

cat("Rows:", nrow(pca_vars), "Cols:", ncol(pca_vars), "\n")



groups <- factor(clean_data$Status)           
n_groups <- nlevels(groups)
cols <- rainbow(n_groups)

# Principal Components Analysis of the Life Expectancy Disease data:

expectancy.pc <- princomp(pca_vars, cor=T)

# Showing the coefficients of the components:

summary(expectancy.pc,loadings=T)

# Showing the eigenvalues of the correlation matrix:

(expectancy.pc$sdev)^2

# A scree plot:

plot(1:(length(expectancy.pc$sdev)),  (expectancy.pc$sdev)^2, type='b', 
     main="Scree Plot", xlab="Number of Components", ylab="Eigenvalue Size")

# Look for the elbow


# Plotting the PC scores for the sample data in the space of the first two principal components:

prop_var <- (expectancy.pc$sdev^2) / sum(expectancy.pc$sdev^2)
x11(width = 10, height = 8)
plot(expectancy.pc$scores[,1], expectancy.pc$scores[,2],
     xlab = paste0("PC1 (", round(100*prop_var[1],1), "%)"),
     ylab = paste0("PC2 (", round(100*prop_var[2],1), "%)"),
     main = "PC1 vs PC2 of Countries in 2014, colored by Status (Developing vs Developed)",
     pch = 19,
     col = cols[as.numeric(groups)],
     cex = 1)
#Label with country. Optional, makes graph so cluttered
text(expectancy.pc$scores[,1], expectancy.pc$scores[,2], labels=clean_data$Country, cex=0.4, lwd=2)

#GG Plot for PCA
library(ggplot2)
library(ggrepel)
#Cluttered, but readable
#PCA Outliers (India in the top left corner) not in graph due to ylim. 
plot_df <- cbind(expectancy.pc$scores, clean_data %>% select(Country, Status))
x11(width = 10, height = 8)
ggplot(plot_df, aes(x = expectancy.pc$scores[,1], y = expectancy.pc$scores[,2], color = Status)) +
  geom_point(size = 2) + ylim(-3, 4.5) +
  geom_text_repel(aes(label = Country), size = 2, max.overlaps = 105) +
  theme_minimal(base_size = 14) +  # makes plot text larger
  labs(title = "PCA: PC1 vs PC2 (2014)",
       x = paste0("PC1 (", round(100*prop_var[1],1), "%)"),
       y = paste0("PC2 (", round(100*prop_var[2],1), "%)"))


par(pty="s")
plot(expectancy.pc$scores[,1], expectancy.pc$scores[,2], 
     xlab="PC 1", ylab="PC 2", type ='p', lwd=2)

# The biplot can add information about the variables to the plot of the first two PC scores:

biplot(expectancy.pc)


india_pc2 <- expectancy.pc$scores[which(clean_data$Country == "India"), 2]
india_pc2


# Load libraries
library(ggplot2)
library(dplyr)

# Read in your dataset
data <- read.csv("../Data/LifeExpectancy_PCA.csv", stringsAsFactors = FALSE)

# Basic cleaning
data$Year <- as.numeric(data$Year)
data$Life.expectancy <- as.numeric(data$Life.expectancy)

# Global average life expectancy per year
global_life <- data %>%
  group_by(Year) %>%
  summarise(mean_life = mean(Life.expectancy, na.rm = TRUE))

global_life
x11(width =10, height=10)
# Simple line plot
ggplot(global_life, aes(x = Year, y = mean_life)) +
  geom_line(color = "#2c7fb8", size = 1.2) +
  geom_point(color = "#2c7fb8", size = 2) +
  labs(title = "Global Life Expectancy Over Time",
       x = "Year",
       y = "Average Life Expectancy (Years)") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5))



data <- read.csv("../Data/Life Expectancy Data.csv", stringsAsFactors = FALSE)
clean_data <- data %>%
  filter(if_all(everything(), ~ . != "" & !is.na(.))) 
cat("Rows:", nrow(pca_vars), "Cols:", ncol(pca_vars), "\n")
# Load libraries
library(dplyr)
library(ggplot2)

# Select numeric variables for clustering
cluster_data <- data %>%
  select(Life.expectancy, Hepatitis.B, Measles,
         BMI, Polio, HIV.AIDS, GDP, Income.composition.of.resources, Schooling) %>%
  na.omit()

# Scale the data
scaled_data <- scale(cluster_data)

# Run k-means clustering (2 groups for comparison with Developed/Developing)
set.seed(123)
k2 <- kmeans(scaled_data, centers = 2, nstart = 25)

# Add cluster assignment to data
cluster_data$Cluster <- as.factor(k2$cluster)
x11(width = 10, height = 8)

# Plot clusters by top two principal components
pca <- prcomp(scaled_data)
pca_df <- data.frame(pca$x[, 1:2], Cluster = cluster_data$Cluster)

ggplot(pca_df, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(size = 2) +
  labs(title = "K-Means Clusters of Countries by Health and Development Indicators",
       x = "Principal Component 1", y = "Principal Component 2") +
  theme_minimal(base_size = 14)

# Load libraries
library(dplyr)
library(ggplot2)

# Read and prepare data
data <- read.csv("../Data/Life Expectancy Data.csv", stringsAsFactors = FALSE)

# Select numeric variables for clustering
cluster_data <- data %>%
  select(Life.expectancy, Hepatitis.B, Measles,
         BMI, Polio, HIV.AIDS, GDP, Income.composition.of.resources, Schooling) %>%
  na.omit()

# Get the complete cases indices to align with Status
complete_cases_idx <- complete.cases(data %>%
                                       select(Life.expectancy, Hepatitis.B, Measles,
                                              BMI, Polio, HIV.AIDS, GDP, Income.composition.of.resources, Schooling))

# Extract Status for complete cases only
actual_status <- data$Status[complete_cases_idx]

# Scale the data
scaled_data <- scale(cluster_data)

#HIERARCHICAL CLUSTERING

# Calculate distance matrix
dist_matrix <- dist(scaled_data, method = "euclidean")

# Perform hierarchical clustering using Ward's method
hc <- hclust(dist_matrix, method = "ward.D2")

# Create dendrogram
x11(width = 12, height = 8)
plot(hc, main = "Hierarchical Clustering Dendrogram", 
     xlab = "Countries", ylab = "Height", 
     cex = 0.3, hang = -1)
rect.hclust(hc, k = 2, border = "red")

# Cut tree to get 2 clusters
clusters_hc <- cutree(hc, k = 2)

# Add cluster assignment to data
cluster_data$Cluster_HC <- as.factor(clusters_hc)
cluster_data$Actual_Status <- actual_status
sum(clusters_hc == 1)
sum(clusters_hc == 2)

# CONFUSION MATRIX & MISCLASSIFICATION RATE

#Create confusion matrix
cat("\n====== HIERARCHICAL CLUSTERING RESULTS ======\n\n")
cat("Raw Confusion Matrix:\n")
print(table(Cluster = clusters_hc, Status = actual_status))

# Option 1: Cluster 1 = Developed, Cluster 2 = Developing
confusion1 <- table(
  Predicted = ifelse(clusters_hc == 1, "Developed", "Developing"),
  Actual = actual_status
)
misclass_rate1 <- 1 - sum(diag(confusion1)) / sum(confusion1)

# Option 2: Cluster 1 = Developing, Cluster 2 = Developed
confusion2 <- table(
  Predicted = ifelse(clusters_hc == 2, "Developed", "Developing"),
  Actual = actual_status
)
misclass_rate2 <- 1 - sum(diag(confusion2)) / sum(confusion2)

# Choose the alignment with lower misclassification rate
cat("\n")
if(misclass_rate1 < misclass_rate2) {
  cat("Best alignment: Cluster 1 = Developed, Cluster 2 = Developing\n\n")
  cat("Confusion Matrix:\n")
  print(confusion1)
  cat("\nMisclassification Rate:", round(misclass_rate1 * 100, 2), "%\n")
  cat("Accuracy:", round((1 - misclass_rate1) * 100, 2), "%\n")
  best_clusters <- ifelse(clusters_hc == 1, "Developed", "Developing")
} else {
  cat("Best alignment: Cluster 1 = Developing, Cluster 2 = Developed\n\n")
  cat("Confusion Matrix:\n")
  print(confusion2)
  cat("\nMisclassification Rate:", round(misclass_rate2 * 100, 2), "%\n")
  cat("Accuracy:", round((1 - misclass_rate2) * 100, 2), "%\n")
  best_clusters <- ifelse(clusters_hc == 2, "Developed", "Developing")
}

# PCA Plot with Hierarchical Clusters

pca <- prcomp(scaled_data)
prop_var <- (pca$sdev^2) / sum(pca$sdev^2)
pca_df <- data.frame(
  PC1 = pca$x[, 1], 
  PC2 = pca$x[, 2], 
  Cluster = cluster_data$Cluster_HC,
  Status = actual_status
)

x11(width = 12, height = 6)
par(mfrow = c(1, 2))

# Plot by cluster
plot(pca_df$PC1, pca_df$PC2, 
     col = rainbow(2)[as.numeric(pca_df$Cluster)],
     pch = 19, cex = 1.5,
     xlab = paste0("PC1 (", round(100*prop_var[1], 1), "%)"),
     ylab = paste0("PC2 (", round(100*prop_var[2], 1), "%)"),
     main = "Hierarchical Clustering Results")
legend("topright", legend = c("Cluster 1", "Cluster 2"), 
       col = rainbow(2), pch = 19)

# Plot by actual status
plot(pca_df$PC1, pca_df$PC2, 
     col = ifelse(pca_df$Status == "Developed", "blue", "red"),
     pch = 19, cex = 1.5,
     xlab = paste0("PC1 (", round(100*prop_var[1], 1), "%)"),
     ylab = paste0("PC2 (", round(100*prop_var[2], 1), "%)"),
     main = "Actual Status")
legend("topright", legend = c("Developed", "Developing"), 
       col = c("blue", "red"), pch = 19)

# Compare with k-mean
cat("\n===== COMPARISON WITH K-MEANS =====\n")
set.seed(123)
k2 <- kmeans(scaled_data, centers = 2, nstart = 50)

confusion_km1 <- table(
  Predicted = ifelse(k2$cluster == 1, "Developed", "Developing"),
  Actual = actual_status
)
misclass_km1 <- 1 - sum(diag(confusion_km1)) / sum(confusion_km1)

confusion_km2 <- table(
  Predicted = ifelse(k2$cluster == 2, "Developed", "Developing"),
  Actual = actual_status
)
misclass_km2 <- 1 - sum(diag(confusion_km2)) / sum(confusion_km2)

best_km_misclass <- min(misclass_km1, misclass_km2)
cat("K-Means Misclassification Rate:", round(best_km_misclass * 100, 2), "%\n")
cat("Hierarchical Misclassification Rate:", round(min(misclass_rate1, misclass_rate2) * 100, 2), "%\n")

