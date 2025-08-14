library(dplyr)
library(VIM)
library(ggplot2)
library(GGally)

# --- 1) Missing data inspection ---

# Load your dataset
# Make sure to replace "path/to/your/DATASET2.csv" with the actual path to your file
data <- read.csv("DATASET2.csv")

# Tip 1: Print the amount of NA for each variable
missing_summary <- data %>%
  summarise_all(funs(sum(is.na(.))))

print("Summary of missing data per variable:")
print(missing_summary)

# Tip 2: Visualize the missing data using VIM package
# This creates a plot that shows the number of missing values for each variable
# and the combinations of missing values.
aggr_plot <- aggr(data,
                  col = c('navyblue', 'red'),
                  numbers = TRUE,
                  sortVars = TRUE,
                  labels = names(data),
                  cex.axis = .7,
                  gap = 3,
                  ylab = c("Bar graph of missing data", "Pattern"))

# --- 2) Correlation between variables ---

# Tip: Create a correlation matrix visualization
# The ggcorr function from the GGally package provides a nice visualization of the correlation matrix.
# It's a good practice to handle missing data before calculating correlations.
# Here we use the na.omit() function which removes rows with any missing values.
# For more advanced analysis, you might consider imputation methods.

correlation_plot <- ggcorr(na.omit(data),
                           hjust = 0.76,
                           size = 5,
                           color = "grey50",
                           layout.exp = 1)

print(correlation_plot)
