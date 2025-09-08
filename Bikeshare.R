library(tidyverse)
library(tidymodels)
library(vroom)
library(ggplot2)
library(dplyr)
library(datasets)
library(DataExplorer)
library(GGally)
library(patchwork)
datasets <- vroom("C:\\Users\\Aaron\\OneDrive\\Documents\\Stat 348\\Bikeshare\\train.csv")

DataExplorer::plot_intro(datasets)
DataExplorer::plot_correlation(datasets)
DataExplorer::plot_bar(datasets)
GGally::ggpairs(datasets)
library(corrr)   # for easy correlation tables
library(reshape2)

# Select only numeric variables
numeric_data <- datasets %>% dplyr::select(where(is.numeric))

# Compute correlation matrix
cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs")

# Melt to long format for ggplot
cor_df <- melt(cor_matrix)

# 1. Bar plot of weather
p1 <- ggplot(datasets, aes(x = weather, y = count)) +
  geom_col(fill = "steelblue") +
  labs(title = "Bike Rentals by Weather")

# 2. Boxplot of season vs count
p2 <- ggplot(datasets, aes(x = season, y = count, fill = season)) +
  geom_boxplot() +
  labs(title = "Distribution of Rentals by Season") +
  theme(legend.position = "none")

p3 <- ggplot(cor_df, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "red", high = "blue", mid = "white",
                       midpoint = 0, limit = c(-1,1), space = "Lab",
                       name="Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1)) +
  labs(title = "Correlation Matrix")

# 4. Scatterplot of temp vs count
p4 <- ggplot(datasets, aes(x = temp, y = count)) +
  geom_point(alpha = 0.3, color = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Temperature vs Rentals")


(p1 | p2) / (p3 | p4)
