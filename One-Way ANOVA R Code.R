# Read and print Excel data that you open
library(readxl)
file_path <- file.choose()
data <- read_excel(file_path)
print(data)

# data$ribbon converts the ribbon column into a factor, 
# which is needed for the analysis
data$cell <- factor(data$cell)

# Get box plots for visualization
boxplot(amplitude ~ cell,
        data = data,
        main = "Amplitude by Ribbon",
        xlab = "Ribbon",ylab = "Amplitude",
        col = "lightpink",border = "black")

# Perform one-way ANOVA
res.aov <- aov(amplitude ~ cell, data = data)
summary(res.aov)

# Assumption: Normality
# Identify whether distribution is normal
# If the numbers follow the reference line, then it should be fine.
library("car")
qqPlot(data$amplitude)

# Tukey post-hoc
TukeyHSD(res.aov)

options(digits=5)
