##############################################################################
# IS 3001 – Two-stage cluster Sampling (BMW Data) - SAMPLE 2
##############################################################################
# --------------------------------------------------
# Load necessary libraries
# --------------------------------------------------
# Note: Assuming necessary packages are already installed from Sample 1 run
library(survey)
library(dplyr)
library(ggplot2)
library(tidyr)
library(readr)

# --------------------------------------------------
# Load the dataset
# --------------------------------------------------
# Load dataset. Ensure 'bmw.csv' is in your working directory or use the full path.
data <- read.csv("C:/Users/User/Desktop/BMW sales.csv", stringsAsFactors = FALSE) 

# Treat Car Model as cluster variable
data <- data %>%
  dplyr::mutate(Region = as.factor(Region))

# --------------------------------------------------
# Step 1: Decide on sample sizes (Same parameters as Sample 1)
# --------------------------------------------------
# Treat Car Model as cluster variable
data <- data %>%
  dplyr::mutate(Region = as.factor(Region))

# --------------------------------------------------
# Step 1: Automatically calculate sample sizes
# --------------------------------------------------

# Total number of clusters (unique models)
total_clusters <- data %>%
  dplyr::select(Region) %>%
  dplyr::distinct() %>%
  nrow()

# Average cluster size (number of cars per model)
avg_cluster_size <- data %>%
  dplyr::group_by(Region) %>%
  dplyr::summarise(count = n()) %>%
  dplyr::summarise(avg_size = mean(count)) %>%
  dplyr::pull(avg_size)

# Choose sampling fractions (adjust if needed)
cluster_fraction <- 0.4   # 30% of clusters
within_fraction  <- 0.1   # 20% of cars per cluster

# Determine sample sizes
n_clusters <- ceiling(cluster_fraction * total_clusters)
n_within   <- ceiling(within_fraction * avg_cluster_size)
total_sample_size <- n_clusters * n_within

cat("\n--- Calculated Sample Sizes ---\n")
cat("Total clusters in population:", total_clusters, "\n")
cat("Average cluster size:", round(avg_cluster_size, 2), "\n")
cat("Number of clusters to sample (n_clusters):", n_clusters, "\n")
cat("Number of cars per cluster (n_within):", n_within, "\n")
cat("Total sample size (expected):", total_sample_size, "\n\n")


# --------------------------------------------------
# Step 2: First stage - sample clusters
# --------------------------------------------------
# *** KEY CHANGE: New seed for a distinct sample ***
set.seed(456)
# Using dplyr:: functions explicitly
clusters_2 <- data %>%
  dplyr::group_by(Region) %>%
  dplyr::summarise(count = n()) %>%
  dplyr::sample_n(n_clusters) %>%
  dplyr::pull(Region)

# --------------------------------------------------
# Step 3: Second stage - sample individuals within clusters
# --------------------------------------------------
# *** KEY CHANGE: New sample object name ***
sampled_data_2 <- data %>%
  dplyr::filter(Region %in% clusters_2) %>%
  dplyr::group_by(Region) %>%
  dplyr::sample_n(min(n(), n_within))

print(head(sampled_data_2)) # Print head of Cluster Sample 2 data

# --------------------------------------------------
# Step 4: Survey Design
# --------------------------------------------------
# *** KEY CHANGE: New design object name and data ***
sampled_design_2 <- svydesign(id = ~Region, data = sampled_data_2)

# --------------------------------------------------
# Proportion Estimates (Cluster Sample 2)
# --------------------------------------------------
# *** KEY CHANGE: New estimate object names ***
prop_transmission_2 <- svymean(~Transmission, sampled_design_2)
prop_fuelType_2     <- svymean(~Fuel_Type, sampled_design_2)
prop_model_2        <- svymean(~Model, sampled_design_2)

cat("\n--- Proportion Estimates (Cluster Sample 2) ---\n")
print(prop_transmission_2)
print(prop_fuelType_2)
print(prop_model_2)

# --------------------------------------------------
# Ratio Estimation (Cluster Sample 2)
# --------------------------------------------------
# *** KEY CHANGE: New ratio object names ***
ratio1_2 <- svyratio(~Price_USD, ~Mileage_KM, sampled_design_2)
ratio2_2 <- svyratio(~tax, ~Engine_Size, sampled_design_2)

cat("\n--- Ratio Estimation (Cluster Sample 2: Price/Mileage) ---\n")
summary(ratio1_2)
cat("\n--- Ratio Estimation (Cluster Sample 2: Tax/EngineSize) ---\n")
summary(ratio2_2)

# Standard errors
cat("\n--- Standard Errors (Cluster Sample 2) ---\n")
print(SE(ratio1_2))
print(SE(ratio2_2))

# --------------------------------------------------
# Population-level summary (from full dataset) - REFERENCE
# --------------------------------------------------
cat("\n--- Population-Level Summary (Full Dataset) - REFERENCE ---\n")
pop_mean_price     <- mean(data$Price_USD, na.rm = TRUE)
pop_mean_mileage   <- mean(data$Mileage_KM, na.rm = TRUE)

pop_total_price    <- sum(data$Price_USD, na.rm = TRUE)
pop_total_mileage  <- sum(data$Mileage_KM, na.rm = TRUE)

pop_proportion_transmission <- table(data$Transmission) / nrow(data)
pop_proportion_fuelType     <- table(data$Fuel_Type) / nrow(data)
pop_proportion_model        <- table(data$Model) / nrow(data)

cat("Population Transmission Proportions:\n")
print(pop_proportion_transmission)
cat("Population Fuel Type Proportions:\n")
print(pop_proportion_fuelType)
cat("Population Model Proportions:\n")
print(pop_proportion_model)

# --------------------------------------------------
# Regression Estimation (Cluster Sample 2)
# --------------------------------------------------
cat("\n--- Regression Estimation (Cluster Sample 2: Price ~ Year + EngineSize) ---\n")
# *** KEY CHANGE: New model object name and data ***
lm3 <- lm(Price_USD ~ Year + Engine_Size_L, data = sampled_data_2)
summary(lm3)

cat("\n--- Regression Estimation (Cluster Sample 2: Tax ~ Mileage + MPG) ---\n")
# *** KEY CHANGE: New model object name and data ***
lm4 <- lm(tax ~ Mileage_KM + mpg, data = sampled_data_2)
summary(lm4)

# --------------------------------------------------
# Visualizations (Cluster Sample 2 Data)
# --------------------------------------------------

# Boxplot: Price by Transmission
ggplot(sampled_data_2, aes(x = Transmission, y = Price_USD, fill = Transmission)) +
  geom_boxplot() +
  labs(title = "Boxplot of Price by Transmission (Cluster Sample 2 Data)", x = "Transmission", y = "Price (£)") +
  theme_minimal()

# Scatterplot: Mileage vs Price
ggplot(sampled_data_2, aes(x = Mileage_KM, y = Price_USD)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Scatterplot of Mileage vs Price (Cluster Sample 2 Data)", x = "Mileage", y = "Price (£)") +
  theme_minimal()

# Histogram: Price Distribution
ggplot(sampled_data_2, aes(x = Price_USD)) +
  geom_histogram(bins = 30, fill = "purple", color = "black", alpha = 0.7) +
  labs(title = "Histogram of Car Price (Cluster Sample 2 Data)", x = "Price (£)", y = "Frequency") +
  theme_minimal()

# Bar chart: Model by Transmission
ggplot(sampled_data_2, aes(x = Region, fill = Transmission)) +
  geom_bar(position = "dodge") +
  labs(title = "Transmission Type by Region (Cluster Sample 2 Data)", x = "Region", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# --------------------------------------------------
# Boxplot: MPG by Fuel Type
# --------------------------------------------------
ggplot(sampled_data_2, aes(x = fuelType, y = mpg, fill = fuelType)) +
  geom_boxplot() +
  labs(title = "Boxplot of MPG by Fuel Type (Cluster Sample 2 Data)",
       x = "Fuel Type", y = "MPG") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# --------------------------------------------------
# Boxplot: Engine Size by Transmission
# --------------------------------------------------
ggplot(sampled_data_2, aes(x = Transmission, y = Engine_Size_L, fill = Transmission)) +
  geom_boxplot() +
  labs(title = "Boxplot of Engine Size by Transmission (Cluster Sample 2 Data)",
       x = "Transmission", y = "Engine Size") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Pie Charts for Categorical Variables (Cluster Sample 2 Data)
# --------------------------------------------------

# Transmission pie chart
sampled_data_2 %>%
  count(Transmission) %>%
  ggplot(aes(x = "", y = n, fill = Transmission)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(title = "Pie Chart of Transmission Type (Cluster Sample 2 Data)") +
  theme_void()

# Fuel Type pie chart
sampled_data_2 %>%
  count(Fuel_Type) %>%
  ggplot(aes(x = "", y = n, fill = Fuel_Type)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(title = "Pie Chart of Fuel Type (Cluster Sample 2 Data)") +
  theme_void()

# Region pie chart
sampled_data_2 %>%
  count(Region) %>%
  ggplot(aes(x = "", y = n, fill = Region)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(title = "Pie Chart of Sampled Car Models (Cluster Sample 2 Data)") +
  theme_void()

# Year pie chart
sampled_data_2 %>%
  count(Year) %>%
  ggplot(aes(x = "", y = n, fill = as.factor(Year))) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(title = "Pie Chart of Model Year (Cluster Sample 2 Data)") +
  theme_void()

##Save Sample
write.csv(sampled_data_2, 
          "C:/Users/viraj/OneDrive/Desktop/IS 3001 project 2/Sample_CLUSTER_2_BMW.csv", 
          row.names = FALSE)

