# Read and print Excel data that you open
library(readxl)
file_path <- file.choose()
data <- read_excel(file_path)
print(data)

# data$cell converts the cell column into a factor, 
# which is needed for the analysis
data$cell <- factor(data$cell)

# Calculate summary statistics by groups – count, mean, and standard deviation
library(dplyr)
grouped_data <- group_by(data, cell) %>%
  summarise(
    count = n(),
    mean = mean(amplitude, na.rm = TRUE),
    sd = sd(amplitude, na.rm = TRUE),
    sum_of_squares = sum((amplitude - mean)^2, na.rm = TRUE) # This gives you within group variability
  )

ungrouped_data <- ungroup(grouped_data)

# Get box plots for visualization
boxplot(amplitude ~ cell,
        data = data,
        main = "Amplitude by Cell",
        xlab = "Cell",ylab = "Amplitude",
        col = "red",border = "black")

# Perform Welch one-way test
# If p-value < 0.05, then there are differences between cells.
oneway.test(amplitude ~ cell, data = data)

# Assumption 2: Normality
# Identify whether distribution is normal
# If the numbers follow the reference line, then it should be fine.
library("car")
qqPlot(data$amplitude)

# the post-hoc we use that does not assume homogeneity of variance is the 
# Games-Howell post hoc test:
library(rstatix)
posthoc <- games_howell_test(data, amplitude ~ cell)
print(posthoc, n = 100)
