#BLANK SCRIPT
library(dplyr)

# Read the CSV file
# Remove all rows with any missing (NA or empty) values
data <- read.csv("../Data/LifeExpectancy_PCA.csv", stringsAsFactors = FALSE)
clean_data <- data %>%
  filter(if_all(everything(), ~ . != "" & !is.na(.))) %>%
  filter(Year == 2014)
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

