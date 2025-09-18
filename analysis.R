
# ===========================
# STEP 1: SETTING UP LIBRARIES AND ENVIRONMENT
# ===========================

install.packages(c("tidyverse", "knitr", "corrplot", "gtsummary"))

library(tidyverse)
library(knitr)
library(corrplot)
library(gtsummary)


# Setting a theme for constant look of our plots
theme_set(theme_minimal(base_size = 14))


# ===========================
# STEP 2: LOADING AND INSPECTING THE DATA
# ===========================

df <- read.csv("/Users/tanmaypandya/Documents/Uni_Stuff/CS_Stuff/R/Learning R/BMW_sales_data.csv")

cat("--- First 6 Rows of the Dataset ---\n")
print(head(df))

cat("\n--- Structure of the Dataset ---\n")
str(df)

cat("\n--- Count of Missing Values per Column ---\n")
colSums(is.na(df))





# ===========================
# STEP 3: DESCRIPTIVE ANALYSIS
# ===========================

cat("\n--- Comprehensive Summary of Key Variables ---\n")

numerical_summary <- df %>%
  select(Price_USD, Mileage_KM, Engine_Size_L, Sales_Volume) %>% # Corrected 'Price' to 'Price_USD'
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Mean = mean(Value),
    Median = median(Value),
    `Std. Deviation` = sd(Value),
    Minimum = min(Value),
    Maximum = max(Value)
  )

cat("\n--- Let's take a quick look at our Key Number ---\n")
numerical_summary %>%
  kable(caption = "Table 1: Key Numerical Insights", format = "pipe", digits = 2) %>%
  print()


cat("\n--- Where in the world are these cars sold? ---\n")
df %>%
  count(Region, name = "Count", sort = TRUE) %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1)) %>%
  kable(caption = "Table 2: Sales Count by Region", format = "pipe") %>%
  print()


cat("\n--- What Kind of fuel do they use? ---\n")
df %>%
  count(Fuel_Type, name = "Count", sort = TRUE) %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1)) %>%
  kable(caption = "Table 3: Breakdown by Fuel Type", format = "pipe") %>%
  print()


# ===========================
# STEP 4: VISUALIZING DATA
# ===========================

# 4.1 What does the range of prices look like?
price_distribution_plot <- ggplot(df, aes(x = Price_USD)) + # Corrected 'bmw_data' to 'df'
  geom_histogram(bins = 50, fill = "#0066A2", color = "white", alpha = 0.9) +
  labs(title = "Most BMWs Are Clustered Around a Central Price Point",
       x = "Price (USD)", y = "Number of Cars") +
  scale_x_continuous(labels = scales::dollar)

print(price_distribution_plot)


# 4.2 Does transmission type affect the price?
price_by_transmission_plot <- ggplot(df, aes(x = Transmission, y = Price_USD, fill = Transmission)) + # Corrected 'bmw_data' to 'df'
  geom_boxplot(alpha = 0.9) +
  labs(title = "Price Comparison: Automatic vs Manual",
       x = "Transmission Type", y = "Price (USD)") +
  scale_y_continuous(labels = scales::dollar) +
  theme(legend.position = "none")

print(price_by_transmission_plot)


# ===========================
# STEP 5: Inferential Statistics
# ===========================

# --- 5.1 Question 1 (T-test) ---
# This part was already correct! It used 'df'.
cat("\n --- Test: Is the price difference between transmission significant? ---\n")
t_test_result <- t.test(Price_USD ~ Transmission, data = df)
print(t_test_result)
cat("Interpretation: Look at the 'p-value'. If it's very small (e.g., less than 0.05), we can confidently say there's a real difference.\n")


# --- 5.2 Question 2 (ANOVA) ---
cat("\n--- ANOVA: Do sales volumes differ by region? ---\n")
anova_result <- aov(Sales_Volume ~ Region, data = df) # Corrected 'bmw_data' to 'df'
print(summary(anova_result))
cat("INTERPRETATION: Look for the 'Pr(>F)' value. A small p-value (< 0.05) means that region does indeed make a significant difference to sales volume.\n")


# --- 5.3 Question 3 (Regression) ---
cat("\n--- Linear Regression: Does engine size predict price? ---\n")
regression_model <- lm(Price_USD ~ Engine_Size_L, data = df) # Corrected 'bmw_data' to 'df'
print(summary(regression_model))
cat("INTERPRETATION: Look at two things: \n")
cat("1. The p-value for 'Engine_Size_L' (under Coefficients): If small, the relationship is significant.\n")
cat("2. 'Multiple R-squared': This tells us how much of the price variation is explained by engine size.\n")


# Let's visualize that regression line
engine_price_plot <- ggplot(df, aes(x = Engine_Size_L, y = Price_USD)) + # Corrected 'bmw_data' to 'df'
  geom_point(alpha = 0.1, color = "#0066A2") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "A Clear Positive Trend: Bigger Engines, Higher Prices",
       x = "Engine Size (Liters)", y = "Price (USD)") +
  scale_y_continuous(labels = scales::dollar)

print(engine_price_plot)
