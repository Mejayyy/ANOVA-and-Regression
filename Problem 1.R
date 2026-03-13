library(readr)
library(dplyr)
library(ggplot2)


# =============================================================================
# 1. EXPERIMENT DESCRIPTION
# =============================================================================
# Research Question: How do Region (Rural/Urban) and Parent Education Level 
# (Primary/Secondary/Tertiary/None) affect student academic performance?
#
# Factors:
# - Factor 1 (Region): Between-subjects factor with 2 levels (Rural, Urban)
# - Factor 2 (Parent Education): Between-subjects factor with 4 levels 
#   (Primary, Secondary, Tertiary, None)
# 
# Dependent Variable: Student performance score (assuming from SAP-4000 dataset)
# Design: 2x4 factorial design (8 groups total)

data_raw <- read_csv("SAP-4000.csv")

# Display the structure of the raw data
cat("Raw dataset structure:\n")
str(data_raw)
cat("\nFirst few rows:\n")
head(data_raw)
cat("\nColumn names:\n")
colnames(data_raw)

# Check unique values in factors
cat("\nUnique values in Region:\n")
print(unique(data_raw$Region))
cat("\nUnique values in Parent Education:\n")
print(unique(data_raw))



# Clean and prepare the data
data <- data_raw %>%
  # Handle column names (remove spaces, standardize)
  select(
    Region = Region,
    Parent_Education = `Parent Education`,
    Exam_Score = `Exam_Score`
  ) %>%
  # Remove any missing values
  filter(!is.na(Region) & !is.na(Parent_Education) & !is.na(Exam_Score)) %>%
  # Convert to factors with proper levels
  mutate(
    Region = factor(Region),
    Parent_Education = factor(Parent_Education, 
                              levels = c("None", "Primary", "Secondary", "Tertiary"))
  )

# Check for any data issues
cat("\nCleaned dataset summary:\n")
summary(data)
cat("\nAny missing values?\n")
sapply(data, function(x) sum(is.na(x)))

# Check if we have a balanced design
cat("\nSample sizes per group (checking for balance):\n")
group_sizes <- table(data$Region, data$Parent_Education)
print(group_sizes)

# Check if all combinations exist
cat("\nNumber of observations per group:\n")
print(as.data.frame(group_sizes))

# Handle cases where some groups might be missing or have very few observations
min_group_size <- min(group_sizes[group_sizes > 0])
cat("\nMinimum group size:", min_group_size, "\n")

if(min_group_size < 5) {
  cat("Warning: Some groups have very few observations (< 5). Consider combining categories or using different methods.\n")
}

# Display basic information
cat("Dataset Structure:\n")
str(data)
cat("\nSample sizes per group:\n")
table(data$Region, data$Parent_Education)

# =============================================================================
# 3. DESCRIPTIVE STATISTICS AND VISUALIZATION
# =============================================================================

# Group means and standard deviations
group_stats <- data %>%
  group_by(Region, Parent_Education) %>%
  summarise(
    n = n(),
    mean = mean(Exam_Score),
    sd = sd(Exam_Score),
    .groups = 'drop'
  )

print("Group Statistics:")
print(group_stats)

# Create interaction plot
ggplot(group_stats, aes(x = Parent_Education, y = mean, color = Region, group = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(title = "Interaction Plot: Region × Parent Education",
       x = "Parent Education Level",
       y = "Mean Exam Score",
       color = "Region") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Boxplot
ggplot(data, aes(x = Parent_Education, y = Exam_Score, fill = Region)) +
  geom_boxplot() +
  labs(title = "Exam Scores by Parent Education and Region",
       x = "Parent Education Level",
       y = "Exam Score") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))


# =============================================================================
# 4. BARTLETT TEST IMPLEMENTATION AND COMPARISON
# =============================================================================
# Custom Bartlett Test Implementation
bartlett_custom <- function(data_list) {
  # Calculate sample sizes, means, and variances for each group
  n_i <- sapply(data_list, length)
  s2_i <- sapply(data_list, var)
  
  # Total sample size and pooled variance
  n <- sum(n_i)
  r <- length(data_list)
  s2_pooled <- sum((n_i - 1) * s2_i) / (n - r)
  
  # Bartlett statistic numerator
  numerator <- (n - r) * log(s2_pooled) - sum((n_i - 1) * log(s2_i))
  
  # Bartlett statistic denominator (correction factor)
  denominator <- 1 + (1 / (3 * (r - 1))) * (sum(1 / (n_i - 1)) - 1 / (n - r))
  
  # Bartlett statistic
  K2 <- numerator / denominator
  
  # Degrees of freedom and p-value
  df <- r - 1
  p_value <- 1 - pchisq(K2, df)
  
  return(list(
    statistic = K2,
    df = df,
    p_value = p_value
  ))
}

# Prepare data for Bartlett test (split by groups)
data_groups <- split(data$Exam_Score, 
                     interaction(data$Region, data$Parent_Education))

# Custom implementation
custom_result <- bartlett_custom(data_groups)
cat("Custom Bartlett Test Results:\n")
cat("K² statistic:", round(custom_result$statistic, 4), "\n")
cat("Degrees of freedom:", custom_result$df, "\n")
cat("P-value:", round(custom_result$p_value, 4), "\n\n")




builtin_result <- bartlett.test(Exam_Score ~ interaction(Region, Parent_Education), 
                                data = data)
cat("Built-in Bartlett Test Results:\n")
print(builtin_result)

#----------------------------------------
# =============================================================================
# 5. TWO-WAY ANOVA
# =============================================================================



# Perform two-way ANOVA
anova_model <- aov(Exam_Score ~ Region * Parent_Education, data = data)
anova_summary <- summary(anova_model)

cat("Two-Way ANOVA Results:\n")
print(anova_summary)


# Check normality of residuals
cat("\nANOVA Assumptions Check:\n")
cat("1. Normality of Residuals:\n")
shapiro_test <- shapiro.test(residuals(anova_model))
shapiro_test
?aov
# Visual checks
par(mfrow = c(2, 2))
plot(anova_model)
par(mfrow = c(1, 1))

## =============================================================================
# 7. POST-HOC ANALYSIS WITH T-TESTS
# =============================================================================


cat("POST-HOC ANALYSIS\n")


# Pairwise t-tests for all group combinations
pairwise_results <- pairwise.t.test(data$Exam_Score, 
                                    interaction(data$Region, data$Parent_Education),
                                    
                                    )

print(pairwise_results)

# =============================================================================
# 8. PERMUTATION TEST FOR TWO SPECIFIC GROUPS
# =============================================================================

# Select two groups for comparison: Rural+None vs Urban+Tertiary
group1 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "None"]
#group2 <- data$Exam_Score[data$Region == "Urban" & data$Parent_Education == "Tertiary"]
group2 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "Primary"]

# Standard t-test
t_test_result <- t.test(group1, group2)
cat("Standard t-test (Rural+None vs Urban+Tertiary):\n")
cat("t-statistic:", round(t_test_result$statistic, 4), "\n")
cat("p-value:", round(t_test_result$p.value, 4), "\n\n")

# Permutation test
permutation_test <- function(x, y, n_perm = 10000) {
  # Observed difference in means
  obs_diff <- mean(x) - mean(y)
  
  # Combine groups
  combined <- c(x, y)
  n1 <- length(x)
  n_total <- length(combined)
  
  # Generate permutation distribution
  perm_diffs <- replicate(n_perm, {
    # Randomly shuffle and split
    shuffled <- sample(combined)
    new_x <- shuffled[1:n1]
    new_y <- shuffled[(n1+1):n_total]
    mean(new_x) - mean(new_y)
  })
  
  # Calculate p-value (two-tailed)
  p_value <- mean(abs(perm_diffs) >= abs(obs_diff))
  
  return(list(
    observed_diff = obs_diff,
    p_value = p_value,
    perm_diffs = perm_diffs
  ))
}

perm_result <- permutation_test(group1, group2)

cat("Permutation test (Rural+None vs Urban+Tertiary):\n")
cat("Observed difference:", round(perm_result$observed_diff, 4), "\n")
cat("Permutation p-value:", round(perm_result$p_value, 4), "\n")

# Plot permutation distribution
hist(perm_result$perm_diffs, 
     breaks = 50, 
     main = "Permutation Distribution of Mean Differences",
     xlab = "Difference in Means",
     col = "lightblue",
     border = "white")
abline(v = perm_result$observed_diff, col = "red", lwd = 2, lty = 2)
abline(v = -perm_result$observed_diff, col = "red", lwd = 2, lty = 2)
legend("topright", 
       legend = c("Observed Difference", "Null Distribution"), 
       col = c("red", "lightblue"),
       lty = c(2, 1), lwd = c(2, 1))


