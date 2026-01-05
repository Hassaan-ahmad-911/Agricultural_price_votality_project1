library(readr)
library(dplyr)
library(ggplot2)
yield <- read_csv("yield.csv")
View(yield)
prices <- read_csv("prices.csv")
View(prices)
yield_clean <- yield
colnames(yield_clean) <- tolower(colnames(yield_clean))
View(yield_clean)
yield_clean <- yield_clean %>%
    rename(
      area = area,           # or domain, country, etc.
     item = item,           # or crop, commodity, etc.
      year = year,           # or year, time, etc.
     yield = value          # or yield, value, etc.
     ) %>%
     select(area, item, year, yield)
price_clean <- prices
colnames(price_clean) <- tolower(colnames(price_clean))
View(price_clean)
price_clean <- price_clean %>%
    rename(
      area = area,           # or domain, country, etc.
     item = item,           # or crop, commodity, etc.
      year = year,           # or year, time, etc.
     price = value          # or price, value, etc.
     ) %>%
     select(area, item, year, price)
# Merge datasets
merged_data <- full_join(yield_clean, price_clean, 
                                         by = c("area", "item", "year"))
View(merged_data)
#data cleaning
merged_data <- merged_data %>%
    filter(!is.na(yield) & !is.na(price))
merged_data$price[is.na(merged_data$price)] <- mean(merged_data$price, na.rm = TRUE)
merged_data$yield[is.na(merged_data$yield)] <- mean(merged_data$yield, na.rm = TRUE)
#Detect/remove extreme outliers in price data.
Q1 <- quantile(merged_data$price, 0.25, na.rm = TRUE)
Q3 <- quantile(merged_data$price, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
merged_data <- merged_data[merged_data$price >= lower_bound & merged_data$prices <= upper_bound, ]
#- Adjust prices for inflation.
merged_data$adjusted_prices <- merged_data$price / (1 + (merged_data$year - min(merged_data$year)) * 0.02) # assuming a 2% annual inflation rate
#Reshape into long format for time series.
#library(tidyr)
long_data <- pivot_longer(merged_data, cols = c("yield", "price", "adjusted_prices"), names_to = "variable", values_to = "value")
#Create a volatility index for each commodity.
volatility_index <- long_data %>%
    group_by(variable) %>%
    summarize(volatility = sd(value, na.rm = TRUE) / mean(value, na.rm = TRUE))
print(volatility_index)