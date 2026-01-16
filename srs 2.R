##############################################################################
# Simple Random Sampling - Sample 2 - Updated for BMW sales data (2010-2024) (1).csv
##############################################################################

# Load necessary libraries 
library(readr) 
library(survey) 
library(sampler) 
library(dplyr)
library(ggplot2)
library(tidyr)
library(dplyr)

## Read the dataset 
# NOTE: Ensure the file is in your R working directory, or use a correct relative/absolute path.
DATA <- read.csv("BMW sales data (2010-2024) (1).csv", stringsAsFactors = FALSE)


# View the first few rows 
head(DATA)

# Check the structure of the dataset 
str(DATA)

# Summary 
summary(DATA) 

# Check the structure and convert columns
# *** UPDATE: Renamed columns to match new CSV headers ***
DATA <- DATA %>%
  mutate(Model = as.factor(Model),
         Transmission = as.factor(Transmission),
         Fuel_Type = as.factor(Fuel_Type))

# Attach the dataset (optional, lets you call variables directly)
attach(DATA)


# ================= Population Statistics (Means,Totals & Proportion) =================
# *** UPDATE: Renamed variables and removed missing columns (mpg, tax) ***
pop_mean_price          = mean(DATA$Price_USD, na.rm = TRUE) 
pop_mean_mileage        = mean(DATA$Mileage_KM, na.rm = TRUE) 
pop_mean_engineSize     = mean(DATA$Engine_Size_L, na.rm = TRUE)
pop_mean_sales_volume   = mean(DATA$Sales_Volume, na.rm = TRUE) 

pop_total_price         = sum(DATA$Price_USD, na.rm = TRUE) 
pop_total_mileage       = sum(DATA$Mileage_KM, na.rm = TRUE) 
pop_total_engineSize    = sum(DATA$Engine_Size_L, na.rm = TRUE)
pop_total_sales_volume  = sum(DATA$Sales_Volume, na.rm = TRUE) 

cat("Population Mean Price (USD):", pop_mean_price, "\n")
cat("Population Mean Mileage (KM):", pop_mean_mileage, "\n")
cat("Population Mean Engine Size (L):", pop_mean_engineSize, "\n")
cat("Population Mean Sales Volume:", pop_mean_sales_volume, "\n")

cat("\nPopulation Total Price (USD):", pop_total_price, "\n")
cat("Population Total Mileage (KM):", pop_total_mileage, "\n")
cat("Population Total Engine Size (L):", pop_total_engineSize, "\n")
cat("Population Total Sales Volume:", pop_total_sales_volume, "\n")

pop_prop_transmission = table(DATA$Transmission) / nrow(DATA) 
cat("Population Proportion of Transmission:\n")
print(pop_prop_transmission)

pop_prop_region = table(DATA$Region) / nrow(DATA) 
cat("\nPopulation Proportion of Region:\n")
print(pop_prop_region)

pop_prop_fuel_type = table(DATA$Fuel_Type) / nrow(DATA) 
cat("\nPopulation Proportion of Fuel_Type:\n")
print(pop_prop_fuel_type)

pop_prop_sales_classification = table(DATA$Sales_Classification) / nrow(DATA) 
cat("\nPopulation Proportion of Sales_Classification:\n")
print(pop_prop_sales_classification)


# ================= Simple Random Sample 2 (SRS 2) =================
# --- CALCULATE REQUIRED SAMPLE SIZE (n) ---
# N = Population size (number of rows in DATA)
N = nrow(DATA) 

# Z for 95% Confidence (standard choice when not specified)
Z_alpha_div_2 = 1.96

# Desired Margin of Error (e)
e_prop = 0.03

# Conservative Proportion (p) for maximum sample size
p_prop = 0.5

# Step 1: Calculate unadjusted sample size (n0) using the proportion formula:
# n0 = (Z^2 * p(1-p)) / e^2
n0 = (Z_alpha_div_2^2 * p_prop * (1 - p_prop)) / (e_prop^2)

# Step 2: Calculate adjusted sample size (n) for finite population:
# n = n0 / (1 + (n0 / N))
n_adjusted = n0 / (1 + (n0 / N))

# Round up to the nearest whole number to ensure margin of error is met
srs_size = ceiling(n_adjusted) 

cat("\nPopulation Size (N):", N, "\n")
cat("Unadjusted Sample Size (n0):", n0, "\n")
cat("Adjusted Sample Size (n) for e=0.03 and p=0.5 (95% Conf.):", srs_size, "\n")
# --- END SAMPLE SIZE CALCULATION ---


# =================SIMPLE RANDOM SAMPLE SELECTION===================

# *** CHANGE: Set new seed for a different random sample ***
set.seed(456) 
# *** CHANGE: Use srs_2 ***
srs_2 = sample_n(DATA, size = srs_size, replace = FALSE) 
# *** CHANGE: Use srs_2_design ***
srs_2_design = svydesign(id = ~1, data = srs_2, fpc = rep(N, nrow(srs_2))) 
# View(srs_2)


# --- Sample Means (Corrected Variables) ---
# *** CHANGE: Use srs_2_* variables and srs_2_design ***
srs_2_mean_price_usd      = svymean(~Price_USD, srs_2_design) 
srs_2_mean_mileage_km     = svymean(~Mileage_KM, srs_2_design) 
srs_2_mean_sales_volume   = svymean(~Sales_Volume, srs_2_design) 
srs_2_mean_engine_size_l  = svymean(~Engine_Size_L, srs_2_design) 

cat("\nSample 2 Estimated Mean Price (USD):\n")
print(srs_2_mean_price_usd) 
cat("\nSample 2 Estimated Mean Mileage (KM):\n")
print(srs_2_mean_mileage_km) 
cat("\nSample 2 Estimated Mean Sales Volume:\n")
print(srs_2_mean_sales_volume) 
cat("\nSample 2 Estimated Mean Engine Size (L):\n")
print(srs_2_mean_engine_size_l) 

# --- Estimated Totals (Corrected Variables) ---
# *** CHANGE: Use srs_2_* variables and srs_2_design ***
srs_2_total_price_usd      = svytotal(~Price_USD, srs_2_design)
srs_2_total_mileage_km     = svytotal(~Mileage_KM, srs_2_design)
srs_2_total_sales_volume   = svytotal(~Sales_Volume, srs_2_design) 
srs_2_total_engine_size_l  = svytotal(~Engine_Size_L, srs_2_design) 

cat("\nSample 2 Estimated Total Price (USD):\n") 
print(srs_2_total_price_usd) 
cat("\nSample 2 Estimated Total Mileage (KM):\n") 
print(srs_2_total_mileage_km) 
cat("\nSample 2 Estimated Total Sales Volume:\n") 
print(srs_2_total_sales_volume)
cat("\nSample 2 Estimated Total Engine Size (L):\n") 
print(srs_2_total_engine_size_l)

# --- Proportions (Corrected Variables) ---
# *** CHANGE: Use srs_2_design ***
srs_2_prop_transmission = svymean(~factor(Transmission), srs_2_design) 
cat("\nSample 2 Estimated Proportion of Transmission Types:\n") 
print(srs_2_prop_transmission) 

srs_2_prop_fuel_type = svymean(~factor(Fuel_Type), srs_2_design) 
cat("\nSample 2 Estimated Proportion of Fuel Types:\n") 
print(srs_2_prop_fuel_type)

# NEW PROP: Sales Classification
srs_2_prop_sales_classification = svymean(~factor(Sales_Classification), srs_2_design) 
cat("\nSample 2 Estimated Proportion of Sales Classification:\n") 
print(srs_2_prop_sales_classification)


# Save sample 
# *** CHANGE: New output file name ***
write.csv(srs_2, "Sample_SRS_BMW_2.csv", row.names = FALSE)


# ================= Graphs for Sample 2 =================
# NOTE: All graphs now use srs_2 instead of srs_1.

# HISTOGRAMS...............................................................

# Histogram 1: Price
ggplot(srs_2, aes(x = Price_USD)) + 
  geom_histogram(bins = 20, fill = "darkblue", color = "black") + 
  labs(title = "Price Distribution (SRS Sample 2)", x = "Price (USD)", y = "Count")

# Histogram 2: Mileage
ggplot(srs_2, aes(x = Mileage_KM)) + 
  geom_histogram(bins = 20, fill = "darkgreen", color = "black") + 
  labs(title = "Mileage Distribution (SRS Sample 2)", x = "Mileage (KM)", y = "Count")

# Histogram 3: Sales Volume (Replaced MPG)
ggplot(srs_2, aes(x = Sales_Volume)) + 
  geom_histogram(bins = 20, fill = "purple", color = "black") + 
  labs(title = "Sales Volume Distribution (SRS Sample 2)", x = "Sales Volume", y = "Count")

# Histogram 4: Engine Size (Replaced Tax)
ggplot(srs_2, aes(x = Engine_Size_L)) + 
  geom_histogram(bins = 15, fill = "orange", color = "black") + 
  labs(title = "Engine Size Distribution (SRS Sample 2)", x = "Engine Size (L)", y = "Count") 

# COMBINED HISTOGRAMS (All Numerical Variables in one plot using Facets)
# Select only the main numerical columns (Corrected names)
numerical_cols <- srs_2 %>% 
  select(Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L)

# Reshape the data from wide to long format
long_data <- numerical_cols %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")

# Create a faceted histogram
ggplot(long_data, aes(x = value)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  facet_wrap(~ variable, scales = "free") + 
  labs(title = "Distribution of All Numerical Variables (SRS Sample 2)",
       x = "Value", y = "Count") +
  theme_minimal()

# BOXPLOTS...............................................................

# Boxplot A: Price by Transmission (Corrected names)
ggplot(srs_2, aes(x = Transmission, y = Price_USD, fill = Transmission)) +
  geom_boxplot() + 
  labs(title = "Price by Transmission (SRS Sample 2)", 
       x = "Transmission", y = "Price (USD)") +
  theme_minimal()

# Boxplot B: Price by Fuel Type (Corrected names)
ggplot(srs_2, aes(x = Fuel_Type, y = Price_USD, fill = Fuel_Type)) + 
  geom_boxplot() + 
  labs(title = "Price by Fuel Type (SRS Sample 2)", x = "Fuel Type", y = "Price (USD)") +
  theme_minimal()

# Boxplot C: Price by Sales Classification (NEW ANALYSIS, replacing Tax/Transmission)
ggplot(srs_2, aes(x = Sales_Classification, y = Price_USD, fill = Sales_Classification)) + 
  geom_boxplot() + 
  labs(title = "Price by Sales Classification (SRS Sample 2)", x = "Sales Classification", y = "Price (USD)") +
  theme_minimal()

# Boxplot D: Sales Volume by Region (NEW ANALYSIS, replacing Tax/Fuel Type)
ggplot(srs_2, aes(x = Region, y = Sales_Volume, fill = Region)) + 
  geom_boxplot() + 
  labs(title = "Sales Volume by Region (SRS Sample 2)", x = "Region", y = "Sales Volume") +
  theme_minimal()

# COMBINED BOXPLOTS (All Numerical vs. Transmission Type using Facets)
# Select numerical columns and the categorical variable 'Transmission'
long_data_trans <- srs_2 %>%
  select(Transmission, Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L) %>%
  pivot_longer(cols = -Transmission, names_to = "variable", values_to = "value")

# Create a faceted boxplot
ggplot(long_data_trans, aes(x = Transmission, y = value, fill = Transmission)) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free_y") + 
  labs(title = "Numerical Variable Distributions by Transmission Type (SRS Sample 2)",
       x = "Transmission Type", y = "Value") +
  theme_minimal() +
  theme(legend.position = "none")


# SCATTERPLOTS .............................................................
# Scatterplot A: Price vs. Mileage (Corrected names)
ggplot(srs_2, aes(x = Mileage_KM, y = Price_USD)) +
  geom_point(alpha = 0.6) +
  labs(title = "Price vs. Mileage (SRS Sample 2)", x = "Mileage (KM)", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  theme_minimal()

# Scatterplot B: Price vs. Engine Size (Corrected names)
ggplot(srs_2, aes(x = Engine_Size_L, y = Price_USD)) +
  geom_point(alpha = 0.6, color = "darkblue") +
  labs(title = "Price vs. Engine Size (SRS Sample 2)", x = "Engine Size (L)", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

# Scatterplot C: Price vs. Sales Volume (NEW ANALYSIS, replacing Price/Tax)
ggplot(srs_2, aes(x = Sales_Volume, y = Price_USD)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  labs(title = "Price vs. Sales Volume (SRS Sample 2)", x = "Sales Volume", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

# COMBINED SCATTERPLOTS (Correlation Matrix of All Numerical Variables)
# Select key numerical columns (Corrected names)
numerical_data <- srs_2 %>% 
  select(Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L)

# Method 1: Simple Base R 'pairs' plot 
pairs(numerical_data, 
      main = "Scatterplot Matrix of Key Numerical Variables (SRS Sample 2)",
      pch = 19, 
      col = "blue")

# GROUPED BAR CHART (Fuel Type Grouped by Transmission Type)................
# Corrected names
ggplot(srs_2, aes(x = Transmission, fill = Fuel_Type)) +
  geom_bar(position = "dodge") + 
  labs(title = "Fuel Type Counts within each Transmission Type (SRS Sample 2)",
       x = "Transmission Type",
       y = "Count",
       fill = "Fuel Type") +
  theme_minimal()

# NEW ANALYSIS: Grouped Bar Chart - Sales Classification by Region
ggplot(srs_2, aes(x = Region, fill = Sales_Classification)) +
  geom_bar(position = "dodge") + 
  labs(title = "Sales Classification Counts within each Region (SRS Sample 2)",
       x = "Region",
       y = "Count",
       fill = "Sales Classification") +
  theme_minimal()

# ================= Ratio Estimation =================
# Ratio of Price to Mileage (Corrected names)
ratio_2_price_mileage = svyratio(~Price_USD, ~Mileage_KM, srs_2_design) 
cat("\nRatio of Price (USD) to Mileage (KM) (Price_USD/Mileage_KM) - Sample 2:\n")
print(ratio_2_price_mileage) 

# Estimate Total and Mean Price (y-variable) using Mileage (x-variable) as auxiliary info
ratio_2_estimated_total_price = coef(ratio_2_price_mileage) * sum(DATA$Mileage_KM, na.rm = TRUE) 
ratio_2_estimated_mean_price  = ratio_2_estimated_total_price / nrow(DATA) 

cat("\nRatio Estimated Total Price (Price_USD ~ Mileage_KM) - Sample 2:\n")
print(ratio_2_estimated_total_price)
cat("Ratio Estimated Mean Price (Price_USD ~ Mileage_KM) - Sample 2:\n")
print(ratio_2_estimated_mean_price)


# Ratio of Price to Sales Volume (NEW RATIO)
ratio_2_price_sales_volume = svyratio(~Price_USD, ~Sales_Volume, srs_2_design)
cat("\nRatio of Price (USD) to Sales Volume (Price_USD/Sales_Volume) - Sample 2:\n")
print(ratio_2_price_sales_volume) 

# Estimate Total and Mean Price (y-variable) using Sales Volume (x-variable) as auxiliary info
ratio_2_estimated_total_price_sv = coef(ratio_2_price_sales_volume) * sum(DATA$Sales_Volume, na.rm = TRUE)
ratio_2_estimated_mean_price_sv  = ratio_2_estimated_total_price_sv / nrow(DATA) 

cat("Ratio Estimated Total Price (Price_USD ~ Sales_Volume) - Sample 2:\n")
print(ratio_2_estimated_total_price_sv)
cat("Ratio Estimated Mean Price (Price_USD ~ Sales_Volume) - Sample 2:\n")
print(ratio_2_estimated_mean_price_sv)


# ================= Regression Model =================
# Predict Price based on Mileage and Engine Size (Model 1)
lm_model_1_srs2 = lm(Price_USD ~ Mileage_KM + Engine_Size_L, data = srs_2) 
cat("\nRegression Model 1 (Price_USD ~ Mileage_KM + Engine_Size_L) - Sample 2:\n")
print(summary(lm_model_1_srs2)) 

# Estimation based on Model 1
predicted_price_1 = predict(lm_model_1_srs2, newdata = DATA) 
regression_2_estimated_total_price_1 = sum(predicted_price_1, na.rm = TRUE) 
regression_2_estimated_mean_price_1  = mean(predicted_price_1, na.rm = TRUE) 

cat("Regression Estimated Total Price (Model 1) - Sample 2:\n")
print(regression_2_estimated_total_price_1)
cat("Regression Estimated Mean Price (Model 1) - Sample 2:\n")
print(regression_2_estimated_mean_price_1)


# Predict Price based on Sales Volume and Engine Size (Model 2)
lm_model_2_srs2 = lm(Price_USD ~ Sales_Volume + Engine_Size_L, data = srs_2) 
cat("\nRegression Model 2 (Price_USD ~ Sales_Volume + Engine_Size_L) - Sample 2:\n")
print(summary(lm_model_2_srs2)) 

# Estimation based on Model 2
predicted_price_2 = predict(lm_model_2_srs2, newdata = DATA) 
regression_2_estimated_total_price_2 = sum(predicted_price_2, na.rm = TRUE) 
regression_2_estimated_mean_price_2  = mean(predicted_price_2, na.rm = TRUE) 

cat("Regression Estimated Total Price (Model 2) - Sample 2:\n")
print(regression_2_estimated_total_price_2)
cat("Regression Estimated Mean Price (Model 2) - Sample 2:\n")
print(regression_2_estimated_mean_price_2)


# Detach the dataset
if ("DATA" %in% search()) detach(DATA)
# End of R Script

