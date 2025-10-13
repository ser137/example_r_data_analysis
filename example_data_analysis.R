# Load necessary libraries
library(readr)
library(readxl)
library(dplyr)
library(ggplot2)

# =============================================================================
# SECTION 1: REGRESSION ANALYSIS
# =============================================================================

# Import regression results
regression_result <- read_csv("example_path/regression_result.csv", 
                              show_col_types = FALSE)

# Extract coefficient estimates
coefficients <- list(
  b0 = regression_result$estimate[regression_result$term == "(Intercept)"],
  b1 = regression_result$estimate[regression_result$term == "X1"],
  b2 = regression_result$estimate[regression_result$term == "X2"],
  b3 = regression_result$estimate[regression_result$term == "X1:X2"]
)

# Calculate effects of X1 on Y under different conditions
effects <- list(
  when_X2_is_0 = coefficients$b1,                     # Effect when X2 = 0
  when_X2_is_1 = coefficients$b1 + coefficients$b3,   # Effect when X2 = 1
  average = coefficients$b1 + 0.5 * coefficients$b3   # Average effect
)

# Print results
cat("Effect of X1 on Y when X2 = 0:", effects$when_X2_is_0, "\n")
cat("Effect of X1 on Y when X2 = 1:", effects$when_X2_is_1, "\n")
cat("Average effect of X1 on Y:", effects$average, "\n")

# =============================================================================
# SECTION 2: DATA IMPORT AND PROCESSING
# =============================================================================

# 1. DATA IMPORT -------------------------------------------------------------
# Import datasets from different sources
dataset_A <- read_csv("example_path/example_A.csv")
dataset_B <- read_excel("example_path/example_B.xlsx")

# 2. DATA CLEANING ----------------------------------------------------------
# Extract unique country names from both datasets
countries_A <- unique(dataset_A$B1006_NAM)
countries_B <- unique(dataset_B$cname)

# Identify mismatched country names between datasets
mismatched_countries <- setdiff(countries_A, countries_B)
print("Mismatched country names:")
print(mismatched_countries)

# Standardize country names in dataset B to match dataset A
dataset_B <- dataset_B %>%
  mutate(cname = recode(cname,
                        "France (1963-)" = "France",
                        "United Kingdom" = "Great Britain",
                        "Korea, South" = "Republic of Korea",
                        "Russia" = "Russian Federation",
                        "United States" = "United States of America"))

# 3. DATA MERGING -----------------------------------------------------------
# Merge datasets using country name and year as keys
merged_df <- dataset_A %>%
  left_join(dataset_B, by = c("B1006_NAM" = "cname", "B1008" = "year"))

# 4. DATA ANALYSIS ----------------------------------------------------------
# Calculate summary statistics by country and year
summary_df <- merged_df %>%
  group_by(B1006_NAM, B1008) %>%
  summarise(
    percent_union_members = mean(B2005 == 1, na.rm = TRUE) * 100,
    gdp_per_capita = first(gle_cgdpc),
    .groups = "drop"
  )

# Display the first few rows of the summary data
print("Summary statistics:")
head(summary_df)

# 5. DATA VISUALIZATION -----------------------------------------------------
# Create scatterplot of union membership vs GDP per capita
union_gdp_plot <- ggplot(summary_df, aes(x = percent_union_members, y = gdp_per_capita)) +
  geom_point(color = "#C8A2C8", size = 3) +
  geom_smooth(method = "lm", color = "#E74C3C", fill = "#E74C3C", alpha = 0.2, se = TRUE) +
  labs(
    title = "Relationship Between Union Membership and GDP per Capita",
    subtitle = "Analysis of cross-country economic data",
    x = "Union Membership (%)",
    y = "GDP per Capita (USD)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Display the plot
print(union_gdp_plot)

# Save the plot as a high-resolution image
output_path <- "example_path/union_vs_gdp.png"
ggsave(output_path, plot = union_gdp_plot, width = 8, height = 6, dpi = 300)
print(paste("Plot saved to:", output_path))

                              
