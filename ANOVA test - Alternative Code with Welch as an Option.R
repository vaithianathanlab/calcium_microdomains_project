# Load required packages
library(readxl)
library(tidyr)
library(dplyr)
library(car)
library(DescTools)
library(FSA)
library(rstatix)
library(tibble)


# Step 1: Read Excel data
file_path <- file.choose()  # Opens file dialog
my_data <- read_excel(file_path)

# Step 2: Dynamically detect group columns
group_cols <- names(my_data)

# Step 3: Reshape to long format using detected groups
data_long <- my_data %>%
  pivot_longer(cols = all_of(group_cols),
               names_to = "Group",
               values_to = "Value") %>%
  drop_na()

# Ensure Group is a factor
data_long$Group <- as.factor(data_long$Group)

# Step 4: Normality test (Shapiro-Wilk per group)
normality_results <- data_long %>%
  group_by(Group) %>%
  summarise(p_value = shapiro.test(Value)$p.value, .groups = "drop")

cat("Normality Test Results (Shapiro-Wilk):\n")
print(normality_results)
cat("\n")

# Step 5: Levene’s Test for homogeneity of variances
levene_result <- leveneTest(Value ~ Group, data = data_long)

cat("Levene’s Test for Homogeneity of Variance:\n")
print(levene_result)
cat("\n")

# Step 6: Assumptions Summary
cat("Summary of ANOVA Assumptions:\n")

# Normality interpretation
for (i in 1:nrow(normality_results)) {
  group <- normality_results$Group[i]
  p <- normality_results$p_value[i]
  if (p > 0.05) {
    cat(paste0("- Normality in ", group, ": OK (p = ", round(p, 3), ")\n"))
  } else {
    cat(paste0("- Normality in ", group, ": X Violated (p = ", round(p, 3), ")\n"))
  }
}

# Homogeneity interpretation
levene_p <- levene_result$`Pr(>F)`[1]
if (levene_p > 0.05) {
  cat(paste0("- Homogeneity of Variance: OK (p = ", round(levene_p, 3), ")\n"))
} else {
  cat(paste0("- Homogeneity of Variance: X Violated (p = ", round(levene_p, 3), ")\n"))
}

# Step 7: Choose appropriate test based on assumptions
if (all(normality_results$p_value > 0.05) & levene_p > 0.05) {
  # Regular ANOVA
  anova_result <- aov(Value ~ Group, data = data_long)
  cat("\nPerforming One-Way ANOVA (All assumptions met):\n")
  print(summary(anova_result))
  
  cat("\nTukey's Post-Hoc Test (ANOVA):\n")
  tukey_result <- TukeyHSD(anova_result)
  print(tukey_result)
  
} else if (all(normality_results$p_value > 0.05) & levene_p <= 0.05) {
  # Welch's ANOVA
  cat("\nPerforming Welch's ANOVA (Homogeneity Violated):\n")
  welch_anova_result <- oneway.test(Value ~ Group, data = data_long, var.equal = FALSE)
  print(welch_anova_result)
  
  cat("\nGames-Howell Post-Hoc Test (Welch's ANOVA):\n")
  games_howell_result <- data_long %>%
    games_howell_test(Value ~ Group)
  print(games_howell_result)
  
} else {
  # Kruskal-Wallis
  cat("\nPerforming Kruskal-Wallis Test (Normality Violated):\n")
  kruskal_result <- kruskal.test(Value ~ Group, data = data_long)
  print(kruskal_result)
  
  cat("\nDunn's Test Post-Hoc (Kruskal-Wallis):\n")
  dunn_result <- dunnTest(Value ~ Group, data = data_long)
  print(dunn_result)
}

# Step 8: Generate Final Summary Statement
cat("\n\n--- Statistical Summary ---\n")

if (exists("anova_result")) {
  anova_summary <- summary(anova_result)[[1]]
  df1 <- anova_summary[1, "Df"]
  df2 <- anova_summary[2, "Df"]
  F_val <- signif(anova_summary[1, "F value"], 2)
  p_val <- signif(anova_summary[1, "Pr(>F)"], 2)
  
  cat(paste0("One-way ANOVA result: F(", df1, ", ", df2, ") = ", F_val, 
             ", p = ", p_val, ", followed by Tukey's HSD post hoc test.\n"))
  
} else if (exists("welch_anova_result")) {
  df1 <- signif(welch_anova_result$parameter[1], 2)
  df2 <- signif(welch_anova_result$parameter[2], 2)
  F_val <- signif(welch_anova_result$statistic, 2)
  p_val <- signif(welch_anova_result$p.value, 2)
  
  cat(paste0("Welch's ANOVA result: F(", df1, ", ", df2, ") = ", F_val,
             ", p = ", p_val, ", followed by Games-Howell post hoc test.\n"))
  
} else if (exists("kruskal_result")) {
  chi_val <- signif(kruskal_result$statistic, 2)
  df <- kruskal_result$parameter
  p_val <- signif(kruskal_result$p.value, 2)
  
  cat(paste0("Kruskal-Wallis test result: χ²(", df, ") = ", chi_val, 
             ", p = ", p_val, ", followed by Dunn's post hoc test.\n"))
  
}
