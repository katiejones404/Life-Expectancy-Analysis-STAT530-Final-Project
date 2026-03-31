# Load libraries
library(dplyr)
library(ggplot2)
library(reshape2)
library(RColorBrewer)
library(corrplot)

ls
# Read in your dataset
data <- read.csv("../Data/Life Expectancy Data.csv", stringsAsFactors = FALSE)

# Remove unwanted columns
omit_vars <- c("Country", "Year", "percentage.expenditure", 
               "thinness..1.19.years", "thinness.5.9.years")

data_clean <- data %>%
  select(-one_of(omit_vars))

# Keep only numeric columns
num_data <- data_clean %>% select(where(is.numeric))
head(num_data)
# Compute correlation matrix
corr_matrix <- cor(num_data, use = "complete.obs")

# Option 1: Beautiful base correlation plot
x11(width=10, height =8)
corrplot(corr_matrix, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45, 
         col = colorRampPalette(brewer.pal(8, "RdYlBu"))(200),
         title = "Correlation Matrix of Life Expectancy Dataset",
         mar = c(0,0,1,0))

# Option 2: ggplot version (alternative style)
melted_corr <- melt(corr_matrix)
ggplot(melted_corr, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1,1), space = "Lab",
                       name = "Correlation") +
  theme_minimal(base_size = 16) +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid = element_blank()) +
  ggtitle("Correlation Matrix of Life Expectancy Dataset")

