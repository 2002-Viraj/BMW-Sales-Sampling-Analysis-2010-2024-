##############################################################################
# R Code: CALCULATE & ALLOCATE TOTAL STRATIFIED SAMPLE SIZE (n)
# Target: Mean Price (USD) using NEYMAN ALLOCATION (E=$1000)
# FIX APPLIED: Corrected the logic in the stratified sampling step (Step B).
##############################################################################

# --------------------------------------------------
# Install and Load Libraries
# --------------------------------------------------
# install.packages(c("readr", "dplyr", "tibble", "survey", "ggplot2", "tidyr", "scales")) # Uncomment and run if needed
library(readr)
library(survey)
library(dplyr)
library(ggplot2)
library(tidyr)
library(scales) 
library(tibble) 

# --------------------------------------------------
# 1. Load and Prepare Data (Determines N_h and S_h)
# --------------------------------------------------
# NOTE: The user's specific file path is used.
DATA_RAW <- read.csv("C:/Users/viraj/OneDrive/Desktop/IS 3001/BMW sales data (2010-2024) (1).csv", stringsAsFactors = FALSE)

# Filter data to exclude strata (Models) with few observations (n >= 10)
DATA_FILTERED <- DATA_RAW %>%
  mutate(Model = as.factor(trimws(Model)))
model_counts <- DATA_FILTERED %>%
  count(Model) %>%
  filter(n >= 10) %>%
  pull(Model)
data <- DATA_FILTERED %>%
  filter(Model %in% model_counts)

# Define total population size of the filtered data
N <- nrow(data)

# --------------------------------------------------
# 2. Define Sample Design Parameters
# --------------------------------------------------
Z <- 1.96 # Z for 95% Confidence
E <- 1000 # Desired Margin of Error (USD)
D <- (E^2) / (Z^2) # Precision Term

# --------------------------------------------------
# 3. Calculate Stratum Statistics (Creates 'stratum_summary')
# --------------------------------------------------
stratum_summary <- data %>%
  group_by(Model) %>%
  summarise(
    N_h = n(), # Stratum size
    S_h = sd(Price_USD, na.rm = TRUE), # Stratum Standard Deviation (S_h)
    .groups = "drop"
  ) %>%
  mutate(
    S_h = ifelse(is.na(S_h), 0, S_h) # Handle strata with only one observation
  )

# --------------------------------------------------
# 4. CALCULATE TOTAL STRATIFIED SAMPLE SIZE (n) using STABLE FORMULA
# --------------------------------------------------

# Calculate components needed for the stable formula
stratum_summary <- stratum_summary %>%
  mutate(
    S_h_sq = S_h^2, # Stratum Variance (S_h^2)
    NhSh = N_h * S_h, # Component for numerator (N_h * S_h)
    NhShSq = N_h * S_h_sq # Component for denominator (N_h * S_h^2)
  )

# Numerator Component: (Σ N_h S_h)^2
sum_NhSh <- sum(stratum_summary$NhSh)
n_numerator_stable <- sum_NhSh^2

# Denominator Component: Σ N_h S_h^2 + N^2 D
sum_NhShSq <- sum(stratum_summary$NhShSq)
n_denominator_stable <- sum_NhShSq + (N^2 * D)

# Final Sample Size (n) for Neyman Allocation (Rounded up)
Samp_size_corrected <- ceiling(n_numerator_stable / n_denominator_stable)

# Print Summary Block
cat("--- Stratified Sample Size Calculation ---\n")
cat("Target: Mean Price (USD) using NEYMAN ALLOCATION\n")
cat("----------------------------------------\n")
cat("Final Adjusted Total Sample Size 1(n):", Samp_size_corrected, "\n")
cat("----------------------------------------\n")

# --------------------------------------------------
# 5. NEYMAN ALLOCATION (n_h) and Output Table Generation
# --------------------------------------------------

# Calculate n_h (The allocation is based on the *calculated* Samp_size_corrected)
stratum_summary <- stratum_summary %>%
  mutate(
    # Neyman Allocation Formula: n_h = n * (N_h * S_h) / Σ(N_h * S_h)
    n_h = round(Samp_size_corrected * NhSh / sum_NhSh),
    W_h = N_h / N # Ensure W_h is present for the final table
  )

# --- Generate Final Allocation Table Output ---
cat("\n--- Final Stratified Allocation Table ---\n")

final_table <- stratum_summary %>%
  select(Model, N_h, S_h, n_h, W_h) %>%
  rename(`Population Size (N_h)` = N_h,
         `Std Dev (S_h)` = S_h,
         `Sample Stratum Size (n_h)` = n_h,
         `Stratum Weight (W_h)` = W_h)

total_row <- data.frame(
  Model = "TOTAL",
  `Population Size (N_h)` = sum(final_table$`Population Size (N_h)`),
  `Std Dev (S_h)` = NA,
  `Sample Stratum Size (n_h)` = sum(final_table$`Sample Stratum Size (n_h)`),
  `Stratum Weight (W_h)` = sum(final_table$`Stratum Weight (W_h)`)
)

final_table_with_total <- bind_rows(final_table, total_row)

print(as.data.frame(final_table_with_total),
      row.names = FALSE,
      digits = 6,
      na.encode = FALSE)

cat("\nOverall Total Sample Size (n):", Samp_size_corrected, "\n")

# =========================================================================
# 💥 THE MISSING STEP: DRAW THE STRATIFIED SAMPLE (ROBUSTLY FIXED) 💥
# =========================================================================

# Step A: Create a named vector of the required stratum sample sizes (n_h)
# (This step is correct and necessary)
allocation_vector <- stratum_summary %>%
  select(Model, n_h) %>%
  tibble::deframe()

# Ensure the 'Model' column in the population data is character for robust grouping and lookup
data <- data %>% mutate(Model = as.character(Model))

# Step B: Draw the stratified sample (FIXED LOGIC)
set.seed(42) # For reproducibility

# Draw the sample using group_modify for robust, group-specific slicing.
stratified_sample_1 <- data %>%
  # 1. Group the data by the stratification variable (Model)
  group_by(Model) %>%
  # 2. Use group_modify to apply a function to each group.
  # The function uses slice_sample, passing the allocated size from allocation_vector
  # using the group name (.y$Model is the current group's Model name).
  group_modify(~ .x %>%
                 slice_sample(n = allocation_vector[as.character(.y$Model)], replace = FALSE)) %>%
  ungroup()

# Check the drawn sample sizes against the allocation (Optional, but recommended)
cat("\n--- Drawn Sample Sizes (n_h) Check ---\n")
print(stratified_sample_1 %>% count(Model) %>% rename(n_drawn = n))
cat("--------------------------------------\n")

# ... (The rest of your code from Step C onwards is correct with the 'stratified_sample_1' object)

# =========================================================================
# 💥 FINAL, MOST ROBUST CORRECTION (Survey Design) 💥
# =========================================================================

# Step C: Define the Survey Design Object (ROBUSTLY FIXED)

# 1. Re-calculate the fpc data (Model and N_h) robustly from the population data.
#    Ensure Model is a factor here.
fpc_data_robust <- data %>%
  # The factor definition should be applied consistently
  mutate(Model = factor(Model)) %>%
  group_by(Model) %>%
  summarise(
    N_h = n(),
    .groups = "drop"
  ) %>%
  # IMPORTANT: svydesign expects the fpc argument to be a data frame
  # with N_h for the strata *in the order they appear in the sample*.
  # We make it a simple data frame.
  as.data.frame()

# 2. Re-factor the Model column in the sample data to ensure alignment.
#    Use the same factor levels as in the population/FPC data.
stratified_sample_1 <- stratified_sample_1 %>%
  mutate(Model = factor(Model, levels = levels(fpc_data_robust$Model)))

# 3. Create the survey design object (CORRECTED).
#    Crucially, we now only pass the vector of N_h values to fpc,
#    which svydesign will try to match up with the strata in the sample.
#    However, to be safest and avoid ordering issues, we will restructure fpc_data_robust
#    to be a simple data frame for svydesign to handle the matching.

# ***The most common fix is to just ensure the column names match
# and that the FPC data frame only contains the N_h values, but given your structure,
# the robust way is to make sure the factors align.***

# Let's revert the FPC calculation to the svydesign expected structure:
# The fpc data frame must have the stratum variable AND the population size variable.

# Final check before svydesign:
# The svydesign function often expects a data frame for fpc where the
# column names match the strata and fpc variables.

# Let's ensure the FPC data frame is simple, and use the robust summary we had:
fpc_summary_for_svy <- data %>%
  group_by(Model) %>%
  summarise(
    N_h = n(),
    .groups = "drop"
  ) %>%
  rename(fpc = N_h) # Rename N_h to fpc for consistency, although N_h works too

# 3. Create the survey design object.
stratified_design_1 <- svydesign(
  id = ~1,
  strata = ~Model,
  weights = NULL,
  data = stratified_sample_1,
  # Pass the population size vector directly for the strata in the sample
  fpc = fpc_summary_for_svy[match(stratified_sample_1$Model, fpc_summary_for_svy$Model), "fpc"]
)

# Optional: Print a summary of the design to check
cat("\n--- Survey Design Summary (Stratified) ---\n")
print(summary(stratified_design_1))
# --------------------------------------------------
# 6. Estimation (Means)
# --------------------------------------------------
cat("\n============================================\n")
cat("6. ESTIMATED POPULATION MEANS (STRATIFIED)\n")
cat("============================================\n")
mean_price_usd <- svymean(~Price_USD, stratified_design_1); cat("Mean Price (USD):\n"); print(mean_price_usd)
mean_mileage_km <- svymean(~Mileage_KM, stratified_design_1); cat("\nMean Mileage (KM):\n"); print(mean_mileage_km)
mean_sales_volume <- svymean(~Sales_Volume, stratified_design_1); cat("\nMean Sales Volume:\n"); print(mean_sales_volume)
mean_engine_size_l <- svymean(~Engine_Size_L, stratified_design_1); cat("\nMean Engine Size (L):\n"); print(mean_engine_size_l)

# --------------------------------------------------
# 7. Estimation (Totals)
# --------------------------------------------------
cat("\n============================================\n")
cat("7. ESTIMATED POPULATION TOTALS (STRATIFIED)\n")
cat("============================================\n")
total_price_usd <- svytotal(~Price_USD, stratified_design_1); cat("Total Price (USD):\n"); print(total_price_usd)
total_mileage_km <- svytotal(~Mileage_KM, stratified_design_1); cat("\nTotal Mileage (KM):\n"); print(total_mileage_km)
total_sales_volume <- svytotal(~Sales_Volume, stratified_design_1); cat("\nTotal Sales Volume:\n"); print(total_sales_volume)
total_engine_size_l <- svytotal(~Engine_Size_L, stratified_design_1); cat("Total Engine Size (L):\n"); print(total_engine_size_l)

# --------------------------------------------------
# 8. Estimation (Proportions)
# --------------------------------------------------
cat("\n============================================\n")
cat("8. ESTIMATED POPULATION PROPORTIONS\n")
cat("============================================\n")
prop_fuel_type <- svymean(~factor(Fuel_Type), stratified_design_1); cat("Fuel Type Proportions:\n"); print(prop_fuel_type)
prop_transmission <- svymean(~factor(Transmission), stratified_design_1); cat("\nTransmission Proportions:\n"); print(prop_transmission)
prop_sales_classification <- svymean(~factor(Sales_Classification), stratified_design_1); cat("\nSales Classification Proportions:\n"); print(prop_sales_classification)


# --------------------------------------------------
# 9. Ratio and Regression Estimation
# --------------------------------------------------

cat("\n============================================\n")
cat("10. RATIO ESTIMATION\n")
cat("============================================\n")

pop_total_mileage_km <- sum(data$Mileage_KM, na.rm = TRUE)
ratio_price_mileage <- svyratio(~Price_USD, ~Mileage_KM, stratified_design_1); cat("Ratio (Price_USD/Mileage_KM):\n"); print(ratio_price_mileage)
ratio_estimated_total_price_mileage <- predict(ratio_price_mileage, total = pop_total_mileage_km)
cat("Ratio Estimated Total Price (using Mileage_KM):\n"); print(ratio_estimated_total_price_mileage)

pop_total_sales_volume <- sum(data$Sales_Volume, na.rm = TRUE)
ratio_price_sales_volume <- svyratio(~Price_USD, ~Sales_Volume, stratified_design_1); cat("\nRatio (Price_USD/Sales_Volume):\n"); print(ratio_price_sales_volume)
ratio_estimated_total_price_sv <- predict(ratio_price_sales_volume, total = pop_total_sales_volume)
cat("Ratio Estimated Total Price (using Sales_Volume):\n"); print(ratio_estimated_total_price_sv)


cat("\n============================================\n")
cat("11. REGRESSION ESTIMATION\n")
cat("============================================\n")

reg_model <- svyglm(Price_USD ~ Mileage_KM + Engine_Size_L, design = stratified_design_1)
cat("Regression Model Summary (Weighted):\n"); print(summary(reg_model))

pop_totals <- data %>% summarise(
  Mileage_KM_total = sum(Mileage_KM, na.rm = TRUE),
  Engine_Size_L_total = sum(Engine_Size_L, na.rm = TRUE)
)

coefs <- coefficients(reg_model)
reg_estimated_total_price = coefs["(Intercept)"] * N +
  coefs["Mileage_KM"] * pop_totals$Mileage_KM_total +
  coefs["Engine_Size_L"] * pop_totals$Engine_Size_L_total

cat("\nRegression Estimated Total Price (using svyglm coefficients):\n"); print(reg_estimated_total_price)


# --------------------------------------------------
# 12. Graphical Analysis
# --------------------------------------------------

# Population Proportions (Pie Chart)
model_prop <- data %>%
  count(Model) %>%
  mutate(Prop = n / sum(n)) %>%
  arrange(desc(Prop))

print(
  ggplot(model_prop, aes(x = "", y = Prop, fill = Model)) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    coord_polar("y", start = 0) +
    theme_void() +
    labs(title = "Population Proportions by Car Model (Stratified Sample 1)") +
    geom_text(aes(label = scales::percent(Prop, accuracy = 0.1)),
              position = position_stack(vjust = 0.5), size = 4)
)

# Boxplot of Price by Model
print(
  ggplot(stratified_sample_1, aes(x = Model, y = Price_USD, fill = Model)) +
    geom_boxplot() +
    labs(title = "Price Distribution by Model (Stratified Sample 1)", x = "Model", y = "Price (USD)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
)

# Boxplot of Sales Volume by Model
print(
  ggplot(stratified_sample_1, aes(x = Model, y = Sales_Volume, fill = Model)) +
    geom_boxplot() +
    labs(title = "Sales Volume Distribution by Model (Stratified Sample 1)", x = "Model", y = "Sales Volume") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
)

# Boxplot of Engine Size by Fuel Type
print(
  ggplot(stratified_sample_1, aes(x = Fuel_Type, y = Engine_Size_L, fill = Fuel_Type)) + 
    geom_boxplot() +
    labs(title = "Engine Size Distribution by Fuel Type (Stratified Sample 1)", x = "Fuel Type", y = "Engine Size (L)") +
    theme_minimal() +
    theme(legend.position = "none")
)

# --- Aesthetic Improvement: Set a clean, minimal theme globally ---
# This applies a simple, professional background and cleaner fonts to all subsequent plots.
theme_set(theme_minimal(base_size = 14))

# Set a white outline for definition, which is maintained across all plots
HISTOGRAM_OUTLINE_COLOR = "white"

# HISTOGRAMS (Price, Mileage, Sales Volume, Engine Size)
# Using a new, high-contrast color palette: Teal, Orange, Pink, and Dark Blue.
print(
  ggplot(stratified_sample_1, aes(x = Price_USD)) + 
    # Distinct Color 1: Teal
    geom_histogram(binwidth = 5000, fill = "#17becf", color = HISTOGRAM_OUTLINE_COLOR) + 
    labs(title = "Histogram of Price (USD)", x = "Price (USD)", y = "Count")
)
print(
  ggplot(stratified_sample_1, aes(x = Mileage_KM)) + 
    # Distinct Color 2: Bright Orange
    geom_histogram(binwidth = 10000, fill = "#ff7f0e", color = HISTOGRAM_OUTLINE_COLOR) + 
    labs(title = "Histogram of Mileage (KM)", x = "Mileage (KM)", y = "Count")
)
print(
  ggplot(stratified_sample_1, aes(x = Sales_Volume)) + 
    # Distinct Color 3: Salmon Pink
    geom_histogram(binwidth = 50, fill = "#e377c2", color = HISTOGRAM_OUTLINE_COLOR) + 
    labs(title = "Histogram of Sales Volume", x = "Sales Volume", y = "Count")
)
print(
  ggplot(stratified_sample_1, aes(x = Engine_Size_L)) + 
    # Distinct Color 4: Deep Indigo
    geom_histogram(binwidth = 0.5, fill = "#394a6d", color = HISTOGRAM_OUTLINE_COLOR) + 
    labs(title = "Histogram of Engine Size (L)", x = "Engine Size (L)", y = "Count")
)



# SCATTERPLOTS (Price vs. Mileage, Engine Size, Sales Volume) with a linear fitted line

print(
  ggplot(stratified_sample_1, aes(x = Mileage_KM, y = Price_USD)) + 
    geom_point() + 
    geom_smooth(method = "lm") + # Adds a linear fitted line (straight line)
    labs(title = "Price vs. Mileage")
)
print(
  ggplot(stratified_sample_1, aes(x = Engine_Size_L, y = Price_USD)) + 
    geom_point() + 
    geom_smooth(method = "lm") + # Adds a linear fitted line (straight line)
    labs(title = "Price vs. Engine Size")
)
print(
  ggplot(stratified_sample_1, aes(x = Sales_Volume, y = Price_USD)) + 
    geom_point() + 
    geom_smooth(method = "lm") + # Adds a linear fitted line (straight line)
    labs(title = "Price vs. Sales Volume")
)
# Dot Plot (Price vs. Stratum)
print(
  ggplot(stratified_sample_1, aes(x = Price_USD, y = Model, color = Model)) +
    geom_point(alpha = 0.7, size = 3) +
    labs(title = "Price Distribution by Model (Stratified Sample 1)",
         x = "Price (USD)",
         y = "Model") +
    theme_minimal() +
    theme(legend.position = "none")
)

# --------------------------------------------------
# 13. Save Sample
# --------------------------------------------------
write.csv(stratified_sample_1, "Sample_STRATIFIED_BMW.csv", row.names = FALSE)

