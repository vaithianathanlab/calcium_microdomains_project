# Load required libraries
library(readxl)
library(tidyverse)

# Read Excel data
file_path <- file.choose()
my_data <- read_excel(file_path)

# Reshape data
reshaped_data <- my_data %>%
  pivot_longer(cols = c(x, y),
               names_to = "variable",
               values_to = "value")

# Print reshaped data
print(reshaped_data)

## Get box plots for visualization
boxplot(value ~ variable,
        data = reshaped_data,
        main = "Value by Variable",
        xlab = "Variable",ylab = "Value",
        col = c("#33CCCC","#CC99FF"))

# Summarize data
summary_stats <- reshaped_data %>%
  group_by(variable) %>%
  summarise(
    count = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    se = sd(value, na.rm = TRUE) / sqrt(count)
  )

# Print summary statistics
print(summary_stats)

# Assumption 1: Conduct Shapiro-Wilk normality test for normal distribution
## If output p > 0.05, data is normally distributed

# Shapiro-Wilk normality test for first group
with(reshaped_data, shapiro.test(value[variable == "x"]))

# Shapiro-Wilk normality test for second group
with(reshaped_data, shapiro.test(value[variable == "y"]))

# Assumption 2: Homogeneity of variance
## If p > 0.05, then we have met the assumption
res.ftest <- var.test(value ~ variable, data = reshaped_data)
res.ftest

# Check if the assumption 2 is met
if (res.ftest$p.value > 0.05) {
  # If met, perform independent samples t-test assuming equal variances
  # If equal variance, use TRUE; if unequal, use FALSE
  res <- t.test(value ~ variable, data = reshaped_data, var.equal = TRUE)
} else {
  # If assumption 2 is not met, perform Welch's t-test
  res <- t.test(value ~ variable, data = reshaped_data)
}

# Print the result
print(res)

# Print the p-value and significance statement
p_value <- res$p.value
if (p_value < 0.05) {
  cat("The p-value is", format(p_value, scientific = FALSE), "- The result is significant.\n")
} else {
  cat("The p-value is", format(p_value, scientific = FALSE), "- The result is not significant.\n")
}
