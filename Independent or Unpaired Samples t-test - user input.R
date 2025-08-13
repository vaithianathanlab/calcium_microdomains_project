# Function to calculate t-statistic
calculate_t_statistic <- function(mean1, mean2, sd1, sd2, n1, n2) {
  numerator <- mean1 - mean2
  denominator <- sqrt((sd1^2 / n1) + (sd2^2 / n2))
  t_statistic <- numerator / denominator
  return(t_statistic)
}

# Function to calculate degrees of freedom
calculate_degrees_of_freedom <- function(sd1, sd2, n1, n2) {
  numerator_df <- (sd1^2 / n1 + sd2^2 / n2)^2
  denominator_df <- (sd1^2 / n1)^2 / (n1 - 1) + (sd2^2 / n2)^2 / (n2 - 1)
  degrees_of_freedom <- numerator_df / denominator_df
  return(round(degrees_of_freedom, digits = 0))
}

# Function to calculate p-value
calculate_p_value <- function(t_statistic, degrees_of_freedom) {
  p_value <- 2 * pt(-abs(t_statistic), df = degrees_of_freedom)
  return(p_value)
}

# Function to perform independent samples t-test
perform_t_test <- function() {
  cat("Enter the mean for Group 1:\n")
  mean_group1 <- as.numeric(readline())
  if (is.na(mean_group1)) {
    cat("Mean for Group 1 must be a number.\n")
    return()
  }
  
  cat("Enter the mean for Group 2:\n")
  mean_group2 <- as.numeric(readline())
  if (is.na(mean_group2)) {
    cat("Mean for Group 2 must be a number.\n")
    return()
  }
  
  cat("\nEnter the standard deviation for Group 1: ")
  sd_group1 <- as.numeric(readline())
  if (is.na(sd_group1) || sd_group1 <= 0) {
    cat("Standard deviation for Group 1 must be a positive number.\n")
    return()
  }
  
  cat("Enter the standard deviation for Group 2: ")
  sd_group2 <- as.numeric(readline())
  if (is.na(sd_group2) || sd_group2 <= 0) {
    cat("Standard deviation for Group 2 must be a positive number.\n")
    return()
  }
  
  cat("\nEnter the sample size for Group 1: ")
  n_group1 <- as.integer(readline())
  if (is.na(n_group1) || n_group1 <= 1) {
    cat("Sample size for Group 1 must be a positive integer greater than 1.\n")
    return()
  }
  
  cat("Enter the sample size for Group 2: ")
  n_group2 <- as.integer(readline())
  if (is.na(n_group2) || n_group2 <= 1) {
    cat("Sample size for Group 2 must be a positive integer greater than 1.\n")
    return()
  }
  
  # Calculate t-statistic
  t_statistic <- calculate_t_statistic(mean_group1, mean_group2, sd_group1, sd_group2, n_group1, n_group2)
  
  # Calculate degrees of freedom
  degrees_of_freedom <- calculate_degrees_of_freedom(sd_group1, sd_group2, n_group1, n_group2)
  
  # Calculate p-value
  p_value <- calculate_p_value(t_statistic, degrees_of_freedom)
  
  # Print results
  cat("\n\nIndependent Samples t-test Results:\n")
  cat("===============================\n")
  cat("T-statistic:", t_statistic, "\n")
  cat("P-value:", p_value, "\n")
  cat("===============================\n")
  cat("Conclusion:\n")
  if (p_value < 0.05) {
    cat("There is a significant difference between the means.\n")
  } else {
    cat("There is no significant difference between the means.\n")
  }
}

# Call the function to perform t-test
perform_t_test()
