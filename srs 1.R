##############################################################################
# Simple Random Sampling - Updated for BMW sales data (2010-2024) (1).csv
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
# Use the file path that worked for you, or 'bmw.csv' if it's in your working directory.
DATA <- read.csv("C:/Users/viraj/OneDrive/Desktop/IS 3001/BMW sales data (2010-2024) (1).csv", stringsAsFactors = FALSE)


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


# ================= Simple Random Sample 1(SRS 1) =================
# --- CALCULATE REQUIRED SAMPLE SIZE (n) ---
# N = Population size (number of rows in DATA)
N = nrow(DATA) 

# Z for 95% Confidence (standard choice when not specified)
Z_alpha_div_2 = 1.96

# Desired Margin of Error (e)
e_prop = 0.03

# Conservative Proportion (p) for maximum sample size
p_prop = 0.5

# Step 1: Calculate unadjusted sample size 1 (n0) using the proportion formula:
# n0 = (Z^2 * p(1-p)) / e^2
n0 = (Z_alpha_div_2^2 * p_prop * (1 - p_prop)) / (e_prop^2)

# Step 2: Calculate adjusted sample size 1 (n) for finite population:
# n = n0 / (1 + (n0 / N))
n_adjusted = n0 / (1 + (n0 / N))

# Round up to the nearest whole number to ensure margin of error is met
srs_size = ceiling(n_adjusted) 

cat("\nPopulation Size (N):", N, "\n")
cat("Unadjusted Sample Size 1(n0):", n0, "\n")
cat("Adjusted Sample Size 1 (n) for e=0.03 and p=0.5 (95% Conf.):", srs_size, "\n")
# --- END SAMPLE SIZE CALCULATION ---


# =================SIMPLE RANDOM SAMPLE SELECTION===================

set.seed(123) 
srs_1 = sample_n(DATA, size = srs_size, replace = FALSE) 
srs_1_design = svydesign(id = ~1, data = srs_1, fpc = rep(N, nrow(srs_1))) 
View(srs_1)


# --- Sample Means (Corrected Variables) ---
# Old: price, mileage, mpg, tax, engineSize
# New: Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L
srs_1_mean_price_usd      = svymean(~Price_USD, srs_1_design) 
srs_1_mean_mileage_km     = svymean(~Mileage_KM, srs_1_design) 
srs_1_mean_sales_volume   = svymean(~Sales_Volume, srs_1_design) # Added new key variable
srs_1_mean_engine_size_l  = svymean(~Engine_Size_L, srs_1_design) 

cat("\nSample 1 Estimated Mean Price (USD):\n")
print(srs_1_mean_price_usd) 
cat("\nSample 1 Estimated Mean Mileage (KM):\n")
print(srs_1_mean_mileage_km) 
cat("\nSample 1 Estimated Mean Sales Volume:\n")
print(srs_1_mean_sales_volume) 
cat("\nSample 1 Estimated Mean Engine Size (L):\n")
print(srs_1_mean_engine_size_l) 

# --- Estimated Totals (Corrected Variables) ---
# Old: price, mileage, mpg, tax, engineSize
# New: Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L
srs_1_total_price_usd      = svytotal(~Price_USD, srs_1_design)
srs_1_total_mileage_km     = svytotal(~Mileage_KM, srs_1_design)
srs_1_total_sales_volume   = svytotal(~Sales_Volume, srs_1_design) # Added new key variable
srs_1_total_engine_size_l  = svytotal(~Engine_Size_L, srs_1_design) 

cat("\nSample 1 Estimated Total Price (USD):\n") 
print(srs_1_total_price_usd) 
cat("\nSample 1 Estimated Total Mileage (KM):\n") 
print(srs_1_total_mileage_km) 
cat("\nSample 1 Estimated Total Sales Volume:\n") 
print(srs_1_total_sales_volume)
cat("\nSample 1 Estimated Total Engine Size (L):\n") 
print(srs_1_total_engine_size_l)

# --- Proportions (Corrected Variables) ---
# Old: transmission, fuelType
# New: Transmission, Fuel_Type, Sales_Classification (Added for completeness)
srs_1_prop_transmission = svymean(~factor(Transmission), srs_1_design) 
cat("\nSample 1 Estimated Proportion of Transmission Types:\n") 
print(srs_1_prop_transmission) 

srs_1_prop_fuel_type = svymean(~factor(Fuel_Type), srs_1_design) 
cat("\nSample 1 Estimated Proportion of Fuel Types:\n") 
print(srs_1_prop_fuel_type)

# NEW PROP: Sales Classification
srs_1_prop_sales_classification = svymean(~factor(Sales_Classification), srs_1_design) 
cat("\nSample 1 Estimated Proportion of Sales Classification:\n") 
print(srs_1_prop_sales_classification)


# Save sample 
write.csv(srs_1, "Sample_SRS_BMW.csv", row.names = FALSE)



# ================= Graphs for Sample 1 =================
# HISTOGRAMS...............................................................

# Histogram 1: Price
ggplot(srs_1, aes(x = Price_USD)) + 
  geom_histogram(bins = 20, fill = "darkblue", color = "black") + 
  labs(title = "Price Distribution (SRS Sample 1)", x = "Price (USD)", y = "Count")

# Histogram 2: Mileage
ggplot(srs_1, aes(x = Mileage_KM)) + 
  geom_histogram(bins = 20, fill = "darkgreen", color = "black") + 
  labs(title = "Mileage Distribution (SRS Sample 1)", x = "Mileage (KM)", y = "Count")

# Histogram 3: Sales Volume (Replaced MPG)
ggplot(srs_1, aes(x = Sales_Volume)) + 
  geom_histogram(bins = 20, fill = "purple", color = "black") + 
  labs(title = "Sales Volume Distribution (SRS Sample 1)", x = "Sales Volume", y = "Count")

# Histogram 4: Engine Size (Replaced Tax)
ggplot(srs_1, aes(x = Engine_Size_L)) + 
  geom_histogram(bins = 15, fill = "orange", color = "black") + 
  labs(title = "Engine Size Distribution (SRS Sample 1)", x = "Engine Size (L)", y = "Count") 

# COMBINED HISTOGRAMS (All Numerical Variables in one plot using Facets)
# Select only the main numerical columns (Corrected names)
numerical_cols <- srs_1 %>% 
  select(Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L)

# Reshape the data from wide to long format
long_data <- numerical_cols %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")

# Create a faceted histogram
ggplot(long_data, aes(x = value)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  facet_wrap(~ variable, scales = "free") + 
  labs(title = "Distribution of All Numerical Variables (SRS Sample 1)",
       x = "Value", y = "Count") +
  theme_minimal()

# BOXPLOTS...............................................................

# Boxplot A: Price by Transmission (Corrected names)
ggplot(srs_1, aes(x = Transmission, y = Price_USD, fill = Transmission)) +
  geom_boxplot() + 
  labs(title = "Price by Transmission (SRS Sample 1)", 
       x = "Transmission", y = "Price (USD)") +
  theme_minimal()

# Boxplot B: Price by Fuel Type (Corrected names)
ggplot(srs_1, aes(x = Fuel_Type, y = Price_USD, fill = Fuel_Type)) + 
  geom_boxplot() + 
  labs(title = "Price by Fuel Type (SRS Sample 1)", x = "Fuel Type", y = "Price (USD)") +
  theme_minimal()

# Boxplot C: Price by Sales Classification (NEW ANALYSIS, replacing Tax/Transmission)
ggplot(srs_1, aes(x = Sales_Classification, y = Price_USD, fill = Sales_Classification)) + 
  geom_boxplot() + 
  labs(title = "Price by Sales Classification (SRS Sample 1)", x = "Sales Classification", y = "Price (USD)") +
  theme_minimal()

# Boxplot D: Sales Volume by Region (NEW ANALYSIS, replacing Tax/Fuel Type)
ggplot(srs_1, aes(x = Region, y = Sales_Volume, fill = Region)) + 
  geom_boxplot() + 
  labs(title = "Sales Volume by Region (SRS Sample 1)", x = "Region", y = "Sales Volume") +
  theme_minimal()

# COMBINED BOXPLOTS (All Numerical vs. Transmission Type using Facets)
# Select numerical columns and the categorical variable 'Transmission'
long_data_trans <- srs_1 %>%
  select(Transmission, Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L) %>%
  pivot_longer(cols = -Transmission, names_to = "variable", values_to = "value")

# Create a faceted boxplot
ggplot(long_data_trans, aes(x = Transmission, y = value, fill = Transmission)) +
  geom_boxplot() +
  facet_wrap(~ variable, scales = "free_y") + 
  labs(title = "Numerical Variable Distributions by Transmission Type (SRS Sample 1)",
       x = "Transmission Type", y = "Value") +
  theme_minimal() +
  theme(legend.position = "none")


# SCATTERPLOTS .............................................................
# Scatterplot A: Price vs. Mileage (Corrected names)
ggplot(srs_1, aes(x = Mileage_KM, y = Price_USD)) +
  geom_point(alpha = 0.6) +
  labs(title = "Price vs. Mileage (SRS Sample 1)", x = "Mileage (KM)", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  theme_minimal()

# Scatterplot B: Price vs. Engine Size (Corrected names)
ggplot(srs_1, aes(x = Engine_Size_L, y = Price_USD)) +
  geom_point(alpha = 0.6, color = "darkblue") +
  labs(title = "Price vs. Engine Size (SRS Sample 1)", x = "Engine Size (L)", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

# Scatterplot C: Price vs. Sales Volume (NEW ANALYSIS, replacing Price/Tax)
ggplot(srs_1, aes(x = Sales_Volume, y = Price_USD)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  labs(title = "Price vs. Sales Volume (SRS Sample 1)", x = "Sales Volume", y = "Price (USD)") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

# COMBINED SCATTERPLOTS (Correlation Matrix of All Numerical Variables)
# Select key numerical columns (Corrected names)
numerical_data <- srs_1 %>% 
  select(Price_USD, Mileage_KM, Sales_Volume, Engine_Size_L)

# Method 1: Simple Base R 'pairs' plot 
pairs(numerical_data, 
      main = "Scatterplot Matrix of Key Numerical Variables (SRS Sample 1)",
      pch = 19, 
      col = "blue")

# GROUPED BAR CHART (Fuel Type Grouped by Transmission Type)................
# Corrected names
ggplot(srs_1, aes(x = Transmission, fill = Fuel_Type)) +
  geom_bar(position = "dodge") + 
  labs(title = "Fuel Type Counts within each Transmission Type (SRS Sample 1)",
       x = "Transmission Type",
       y = "Count",
       fill = "Fuel Type") +
  theme_minimal()

# NEW ANALYSIS: Grouped Bar Chart - Sales Classification by Region
ggplot(srs_1, aes(x = Region, fill = Sales_Classification)) +
  geom_bar(position = "dodge") + 
  labs(title = "Sales Classification Counts within each Region (SRS Sample 1)",
       x = "Region",
       y = "Count",
       fill = "Sales Classification") +
  theme_minimal()

# ================= Ratio Estimation =================
# Ratio of Price to Mileage (Corrected names)
# Old: price, mileage
# New: Price_USD, Mileage_KM
ratio_1_price_mileage = svyratio(~Price_USD, ~Mileage_KM, srs_1_design) 
cat("\nRatio of Price (USD) to Mileage (KM) (Price_USD/Mileage_KM):\n")
print(ratio_1_price_mileage) 

# Estimate Total and Mean Price (y-variable) using Mileage (x-variable) as auxiliary info
ratio_1_estimated_total_price = coef(ratio_1_price_mileage) * sum(DATA$Mileage_KM, na.rm = TRUE) 
ratio_1_estimated_mean_price  = ratio_1_estimated_total_price / nrow(DATA) 

cat("\nRatio Estimated Total Price (Price_USD ~ Mileage_KM):\n")
print(ratio_1_estimated_total_price)
cat("Ratio Estimated Mean Price (Price_USD ~ Mileage_KM):\n")
print(ratio_1_estimated_mean_price)


# Ratio of Price to Sales Volume (NEW RATIO, replacing Price/Tax)
# New: Price_USD, Sales_Volume
ratio_1_price_sales_volume = svyratio(~Price_USD, ~Sales_Volume, srs_1_design)
cat("\nRatio of Price (USD) to Sales Volume (Price_USD/Sales_Volume):\n")
print(ratio_1_price_sales_volume) 

# Estimate Total and Mean Price (y-variable) using Sales Volume (x-variable) as auxiliary info
ratio_1_estimated_total_price_sv = coef(ratio_1_price_sales_volume) * sum(DATA$Sales_Volume, na.rm = TRUE)
ratio_1_estimated_mean_price_sv  = ratio_1_estimated_total_price_sv / nrow(DATA) 

cat("Ratio Estimated Total Price (Price_USD ~ Sales_Volume):\n")
print(ratio_1_estimated_total_price_sv)
cat("Ratio Estimated Mean Price (Price_USD ~ Sales_Volume):\n")
print(ratio_1_estimated_mean_price_sv)


# ================= Regression Model =================
# Predict Price based on Mileage and Engine Size (Corrected names, Model 1)
# Old: price ~ mileage + engineSize
# New: Price_USD ~ Mileage_KM + Engine_Size_L
lm_model_1 = lm(Price_USD ~ Mileage_KM + Engine_Size_L, data = srs_1) 
cat("\nRegression Model 1 (Price_USD ~ Mileage_KM + Engine_Size_L):\n")
print(summary(lm_model_1)) 

# Estimation based on Model 1
predicted_price_1 = predict(lm_model_1, newdata = DATA) 
regression_1_estimated_total_price_1 = sum(predicted_price_1, na.rm = TRUE) 
regression_1_estimated_mean_price_1  = mean(predicted_price_1, na.rm = TRUE) 

cat("Regression Estimated Total Price (Model 1):\n")
print(regression_1_estimated_total_price_1)
cat("Regression Estimated Mean Price (Model 1):\n")
print(regression_1_estimated_mean_price_1)


# Predict Price based on Sales Volume and Engine Size (NEW REGRESSION, replacing Tax model)
# New: Price_USD ~ Sales_Volume + Engine_Size_L
lm_model_2 = lm(Price_USD ~ Sales_Volume + Engine_Size_L, data = srs_1) 
cat("\nRegression Model 2 (Price_USD ~ Sales_Volume + Engine_Size_L):\n")
print(summary(lm_model_2)) 

# Estimation based on Model 2
predicted_price_2 = predict(lm_model_2, newdata = DATA) 
regression_1_estimated_total_price_2 = sum(predicted_price_2, na.rm = TRUE) 
regression_1_estimated_mean_price_2  = mean(predicted_price_2, na.rm = TRUE) 

cat("Regression Estimated Total Price (Model 2):\n")
print(regression_1_estimated_total_price_2)
cat("Regression Estimated Mean Price (Model 2):\n")
print(regression_1_estimated_mean_price_2)


# Detach the dataset
if ("DATA" %in% search()) detach(DATA)
# End of R Script

