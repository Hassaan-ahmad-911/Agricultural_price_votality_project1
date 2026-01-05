# ===============================
# Load Libraries
# ===============================
library(dplyr)
library(ggplot2)
library(tidyr)
library(reshape2)

# ===============================
# 1. Load Data
# ===============================
merged_with_full_regions <- read.csv("C:/Users/SL/Downloads/merged_with_full_regions.csv")

# ===============================
# 2. Preview
# ===============================
head(merged_with_full_regions)
str(merged_with_full_regions)

# ===============================
# 3. Basic EDA
# ===============================

# Missing values
colSums(is.na(merged_with_full_regions))

# Summary statistics
summary(merged_with_full_regions)

# Unique value counts
sapply(merged_with_full_regions, function(x) length(unique(x)))

# ===============================
# 4. Region-wise Summary
# ===============================

region_summary <- merged_with_full_regions %>%
  group_by(region) %>%
  summarise(
    count = n(),
    avg_yield = mean(yield, na.rm = TRUE),
    min_yield = min(yield, na.rm = TRUE),
    max_yield = max(yield, na.rm = TRUE),
    avg_price = mean(price, na.rm = TRUE),
    min_price = min(price, na.rm = TRUE),
    max_price = max(price, na.rm = TRUE)
  )

print(region_summary)

# ===============================
# 5. Region & Item Summary
# ===============================

region_item_summary <- merged_with_full_regions %>%
  group_by(region, item) %>%
  summarise(
    avg_yield = mean(yield, na.rm = TRUE),
    avg_price = mean(price, na.rm = TRUE)
  )

print(region_item_summary)

# ===============================
# 6. Visualizations
# ===============================

theme_set(theme_minimal())

# ---- Yield by Region ----
ggplot(
  merged_with_full_regions %>%
    group_by(region) %>%
    summarise(mean_yield = mean(yield)),
  aes(x = reorder(region, mean_yield), y = mean_yield)
) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Average Yield by Region", x = "Region", y = "Yield")

# ---- Price by Region ----
ggplot(
  merged_with_full_regions %>%
    group_by(region) %>%
    summarise(mean_price = mean(price)),
  aes(x = reorder(region, mean_price), y = mean_price)
) +
  geom_bar(stat = "identity", fill = "darkorange") +
  coord_flip() +
  labs(title = "Average Price by Region", x = "Region", y = "Price")

# ---- Yield by Region & Item ----
ggplot(
  merged_with_full_regions %>%
    group_by(region, item) %>%
    summarise(avg_yield = mean(yield)),
  aes(x = region, y = avg_yield, fill = item)
) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average Yield by Region and Item", x = "Region", y = "Yield") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ---- Price by Region & Item ----
ggplot(
  merged_with_full_regions %>%
    group_by(region, item) %>%
    summarise(avg_price = mean(price)),
  aes(x = region, y = avg_price, fill = item)
) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average Price by Region and Item", x = "Region", y = "Price") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ===============================
# 7. Correlation Heatmap
# ===============================

num_df <- merged_with_full_regions %>% select(year, yield, price)
cor_matrix <- cor(num_df, use = "complete.obs")
melted <- melt(cor_matrix)

ggplot(melted, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(label = round(value, 2))) +
  scale_fill_gradient2(low="red", high="purple", mid="white", midpoint=0) +
  labs(title="Correlation Heatmap")

# ===============================
# 8. Time Series Trends
# ===============================

# Yield Trend
ggplot(
  merged_with_full_regions %>%
    group_by(year) %>%
    summarise(avg_yield = mean(yield)),
  aes(year, avg_yield)
) +
  geom_line(color = "dodgerblue", linewidth = 1.2) +
  labs(title = "Yearly Average Yield")

# Price Trend
ggplot(
  merged_with_full_regions %>%
    group_by(year) %>%
    summarise(avg_price = mean(price)),
  aes(year, avg_price)
) +
  geom_line(color = "darkorange", linewidth = 1.2) +
  labs(title = "Yearly Average Price")

# ===============================
# 9. Region-wise Trends Over Time
# ===============================

ggplot(
  merged_with_full_regions %>%
    group_by(year, region) %>%
    summarise(avg_yield = mean(yield)),
  aes(year, avg_yield, color = region)
) +
  geom_line(linewidth = 1.1) +
  labs(title = "Yield Trend by Region Over Years")

ggplot(
  merged_with_full_regions %>%
    group_by(year, region) %>%
    summarise(avg_price = mean(price)),
  aes(year, avg_price, color = region)
) +
  geom_line(linewidth = 1.1) +
  labs(title = "Price Trend by Region Over Years")
