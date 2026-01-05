
# Load necessary libraries
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(GGally)
library(corrplot)
# Load the dataset
merged_data <- read.csv("~/phase_1/merged_data.csv")
print("Dataset loaded successfully.")

# View the structure of the dataset
str(merged_data)
# Summary statistics
summary(merged_data)
# Check for missing values
missing_values <- sapply(merged_data, function(x) sum(is.na(x)))
print(missing_values)
# Visualize missing values
library(Amelia)
missmap(merged_data, main = "Missing values map", col = c("red", "purple"), legend = TRUE)
# visualizations, and identification of key insights.

# Univariate analysis
# For numerical variables
num_vars <- merged_data %>% select(where(is.numeric))
num_vars_summary <- summary(num_vars)
print(num_vars_summary)
# Histograms for numerical variables
num_vars %>%
  gather() %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 30, fill = "blue", color = "black") +
  facet_wrap(~ key, scales = "free") +
  theme_minimal() +
  labs(title = "Histograms of Numerical Variables")
# For categorical variables
cat_vars <- merged_data %>% select(where(is.character))
cat_vars_summary <- lapply(cat_vars, table)
print(cat_vars_summary)
# Bar plots for categorical variables
cat_vars %>%
  gather() %>%
  ggplot(aes(value)) +
  geom_bar(fill = "orange", color = "black") +
  facet_wrap(~ key, scales = "free") +
  theme_minimal() +
  labs(title = "Bar Plots of Categorical Variables")


# Bivariate analysis
# Correlation matrix for numerical variables
cor_matrix <- cor(num_vars, use = "complete.obs")
corrplot(cor_matrix, method = "circle", type = "upper", tl.col = "black", tl.srt = 45)
# Scatter plots for numerical variables
ggpairs(num_vars)
# Box plots for numerical vs categorical variables
for(cat_var in names(cat_vars)) {
     for(num_var in names(num_vars)) {
         
             p <- ggplot(merged_data, aes_string(x = cat_var, y = num_var)) +
                  geom_boxplot(fill = "lightblue") +
                  theme_minimal() +
                labs(title = paste("Box Plot of", num_var, "by", cat_var))
       
      print(p)  # <-- print the plot correctly
      }
}

