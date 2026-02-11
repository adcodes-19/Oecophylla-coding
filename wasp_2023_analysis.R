wasp_2023 <- read.csv("2023_data_sheet.csv")

str(wasp_2023) #gives you data types of all your variables

wasp_2023$col_no <- factor(wasp_2023$col_no)
wasp_2023$nest_status <- factor(wasp_2023$nest_status)


####################################################################
#Clean the data sheet to include only those nests present since day 1
####################################################################

#Identify the colonies present on day 1
library(dplyr)

col_day_1 <- unique(wasp_2023$col_no[wasp_2023$obs_day == 1 & wasp_2023$nest_status == "Present"])

wasp_2023_clean <- wasp_2023[wasp_2023$col_no %in% col_day_1,]

# Add new column based on single or multiple foundresses
wasp_2023_clean$foundress_category <- factor(
  ifelse(wasp_2023_clean$adults_present == 1, "Single", "Multiple"),
  levels = c("Single", "Multiple")
)


#Check if this is actually the number of foundresses on the nest from the data
# Count "Single"
sum(wasp_2023_clean$foundress_category == "Single")
# Count "Multiple"
sum(wasp_2023_clean$foundress_category == "Multiple")

# Check the counts (checkpoint for the cleaned data)
table(wasp_2023_clean)
nrow(wasp_2023_clean)
head(wasp_2023_clean)
unique(wasp_2023_clean$col_no)

# Load necessary package
library(ggplot2)

# Create a line plot showing cell number over observation days for each colony
ggplot(wasp_2023_clean, aes(x = obs_day, y = cell.no, group = col_no, color = col_no)) +
  geom_line() +
  geom_point() +
  labs(title = "Per colony growth curve",
       x = "Observation Day",
       y = "Number of Cells",
       color = "Colony") +
  theme_minimal()


###############################################################################################
#Testing for differences between absolute foundress group numbers- not needed for this analysis
###############################################################################################

#To test for parametric test eligibility

# Load necessary packages
library(dplyr)
library(ggplot2)

#Summary statistics by group
library(skimr)
skim(wasp_2023_clean)

#Subsetting the data into Number of cells of nests built by single and multiple foundresses
single <- wasp_2023_clean$cell.no[wasp_2023_clean$foundress_category == "Single"]
multiple <- wasp_2023_clean$cell.no[wasp_2023_clean$foundress_category == "Multiple"]


#Testing normality #Straight line plots and p-value >0.05 indicates normality
qqnorm(single)
shapiro.test(single)
qqnorm(multiple)
shapiro.test(multiple)

#Testing equal variance #p>0.05 means nearly equal variance
library(car)
leveneTest(cell.no ~ foundress_category, data = wasp_2023_clean)


#If data is not normal, log transform it to see if that helps, otherwise run a non-parametric test


###############################################################################################
#To plot growth curves of single and multiple foundresses
###############################################################################################

library(dplyr)
library(ggplot2)

#To compare mean cell number for each group at each obs day

# Calculate summary statistics
growth_comparison <- wasp_2023_clean %>%
  group_by(obs_day, foundress_category) %>%
  summarise(
    mean_cells = mean(cell.no, na.rm = TRUE),
    se_cells = sd(cell.no, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

# Create the plot with ribbons
ggplot(growth_comparison, aes(x = obs_day, y = mean_cells,
                              color = foundress_category,
                              fill = foundress_category,
                              group = foundress_category)) +
  # Add ribbon first (background layer)
  geom_ribbon(aes(ymin = mean_cells - se_cells,
                  ymax = mean_cells + se_cells),
              alpha = 0.3, color = NA) +
  # Add line on top
  geom_line(size = 1.2) +
  # Add points on top
  geom_point(size = 3) +
  # Labels and theme
  labs(title = "Mean colony growth over time",
       x = "Observation day",
       y = "Mean number of cells +/- SE",
       color = "foundress_group",
       fill = "foundress_group") +
  theme_minimal() +
  theme(legend.position = "right")


###############################################################################################
#To compare growth RATES
###############################################################################################

library(dplyr)
library(ggplot2)
library(car)

# Calculate growth rates normalized to Day 1 cell count
# growth_rate = (current cells - Day 1 cells) / Day 1 cells
growth_rate_data <- wasp_2023_clean %>%
  arrange(col_no, obs_day) %>%
  group_by(col_no) %>%
  mutate(
    day1_cells = first(cell.no),
    daily_growth_rate = (cell.no - day1_cells) / day1_cells
  ) %>%
  # Remove Day 1 itself (growth rate = 0 by definition)
  filter(obs_day != first(obs_day)) %>%
  # Exclude colonies that started with 0 cells (division by zero)
  filter(day1_cells > 0) %>%
  ungroup()

# Summary statistics
growth_rate_data %>%
  group_by(foundress_category) %>%
  summarise(
    n = n(),
    mean = mean(daily_growth_rate, na.rm = TRUE),
    sd = sd(daily_growth_rate, na.rm = TRUE),
    median = median(daily_growth_rate, na.rm = TRUE),
    .groups = "drop"
  )

# Calculate average growth rate at each observation day
avg_growth_rate <- growth_rate_data %>%
  group_by(obs_day, foundress_category) %>%
  summarise(
    n = n(),
    mean_rate = mean(daily_growth_rate, na.rm = TRUE),
    se_rate = sd(daily_growth_rate, na.rm = TRUE) / sqrt(n()),
    median_rate = median(daily_growth_rate, na.rm = TRUE),
    .groups = "drop"
  )

# Plot with ribbons
ggplot(avg_growth_rate, aes(x = obs_day, y = mean_rate,
                            color = foundress_category,
                            fill = foundress_category,
                            group = foundress_category)) +
  geom_ribbon(aes(ymin = mean_rate - se_rate,
                  ymax = mean_rate + se_rate),
              alpha = 0.3, color = NA) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray", size = 0.8) +
  annotate("text", x = max(avg_growth_rate$obs_day) * 0.95, y = 0.5,
           label = "Growth", color = "darkgreen", hjust = 1, size = 4) +
  annotate("text", x = max(avg_growth_rate$obs_day) * 0.95, y = -0.5,
           label = "Decline", color = "darkred", hjust = 1, size = 4) +
  labs(title = "Normalized Growth Rates Over Time (Relative to Day 1)",
       subtitle = "Mean +/- SE; dashed line at zero = no change from Day 1",
       x = "Observation Day",
       y = "Normalized Growth Rate (proportion of Day 1 cells)",
       color = "Foundress Category",
       fill = "Foundress Category") +
  theme_minimal() +
  theme(legend.position = "top",
        text = element_text(size = 12))


#Testing parametric assumptions
# Q-Q plot
p3 <- ggplot(growth_rate_data, aes(sample = daily_growth_rate,
                                   color = foundress_category)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ foundress_category) +
  labs(title = "Q-Q Plot") +
  theme_minimal()


#  Shapiro-Wilk test #If p<0.05, data is not normal
print("Normality Tests:")
single_growth <- growth_rate_data %>%
  filter(foundress_category == "Single") %>%
  pull(daily_growth_rate)
print("Single foundresses:")
print(shapiro.test(single_growth))

multiple_growth <- growth_rate_data %>%
  filter(foundress_category == "Multiple") %>%
  pull(daily_growth_rate)
print("Multiple foundresses:")
print(shapiro.test(multiple_growth))

# Step 5: Levene's test
#p<0.05, Variances are not equal
leveneTest(daily_growth_rate ~ foundress_category, data = growth_rate_data)

# Step 6: Run appropriate test based on results
print("Statistical Test:")
# If assumptions met:
#print(t.test(daily_growth_rate ~ foundress_category,
            # data = growth_rate_data,
             #var.equal = FALSE))

# If assumptions not met:
wilcox.test(daily_growth_rate ~ foundress_category,
                 data = growth_rate_data)



####################################################################################
#Survival analysis
####################################################################################
library(survival)
library(survminer)
library(dplyr)

# Prepare survival data - death when cell.no = 0
survival_data <- wasp_2023_clean %>%
  group_by(col_no, foundress_category) %>%
  arrange(col_no, obs_day) %>%
  summarise(
    # Time of last observation
    time = max(obs_day),

    # Event: 1 if cell number reached 0 (death), 0 if still has cells
    final_cells = last(cell.no),
    event = ifelse(final_cells == 0, 1, 0),

    .groups = "drop"
  )

# Check the data
print("Survival data:")
print(survival_data)

# Summary by group
survival_data %>%
  group_by(foundress_category) %>%
  summarise(
    n_colonies = n(),
    n_died = sum(event == 1),
    n_survived = sum(event == 0)
  )

# Create survival object
surv_obj <- Surv(time = survival_data$time, event = survival_data$event)

# Fit survival curves
surv_fit <- survfit(surv_obj ~ foundress_category, data = survival_data)

# Plot both curves
ggsurvplot(
  surv_fit,
  data = survival_data,
  conf.int = TRUE,
  pval = TRUE,
  censor = FALSE,
  legend.title = "Foundress Category",
  xlab = "Time (Days)",
  ylab = "Survival Probability",
  title = "Colony Survival (Death = Cell Number Reaches 0)"
)



# ==============================================================================
# LOG-RANK TEST (Compare the two curves statistically)
# ==============================================================================

# Run log-rank test
log_rank_test <- survdiff(surv_obj ~ foundress_category,
                          data = survival_data)

# Print results
print("===============================================")
print("LOG-RANK TEST RESULTS")
print("===============================================")
print(log_rank_test)

# Extract and display p-value
p_value <- 1 - pchisq(log_rank_test$chisq, df = 1)
cat(sprintf("\nChi-square statistic: %.3f\n", log_rank_test$chisq))
cat(sprintf("Degrees of freedom: %d\n", 1))
cat(sprintf("P-value: %.4f\n\n", p_value))

# Interpret result
if (p_value < 0.001) {
  cat("Interpretation: Highly significant difference (p < 0.001) ***\n")
} else if (p_value < 0.01) {
  cat("Interpretation: Very significant difference (p < 0.01) **\n")
} else if (p_value < 0.05) {
  cat("Interpretation: Significant difference (p < 0.05) *\n")
} else {
  cat("Interpretation: No significant difference (p >= 0.05)\n")
}

# ==============================================================================
# SUMMARY STATISTICS BY GROUP
# ==============================================================================

print("\n===============================================")
print("SUMMARY STATISTICS BY GROUP")
print("===============================================")

summary_stats <- survival_data %>%
  group_by(foundress_category) %>%
  summarise(
    n_colonies = n(),
    n_died = sum(event == 1),
    n_survived = sum(event == 0),
    prop_died = mean(event) * 100,
    median_survival = median(time),
    .groups = "drop"
  )

print(summary_stats)

# ==============================================================================
# PLOT WITH TEST RESULTS
# ==============================================================================

# Create plot with p-value displayed
ggsurvplot(
  surv_fit,
  data = survival_data,

  # Display statistical test results
  pval = TRUE,                          # Show p-value on plot
  pval.method = TRUE,                   # Show "Log-rank" label
  pval.size = 5,                        # Size of p-value text

  # Styling
  conf.int = TRUE,                      # Show confidence intervals
  censor = FALSE,                       # No censoring marks

  # Colors
  palette = c("Multiple" = "red",
              "Single" = "blue"),

  # Labels
  legend.title = "Foundress Category",
  xlab = "Time (Days)",
  ylab = "Survival Probability",
  title = "Colony Survival Comparison (Log-Rank Test)",

  # Risk table (optional - shows number at risk at each time)
  risk.table = TRUE,
  risk.table.height = 0.25
)

# ==============================================================================
# ADDITIONAL TEST: Cox Proportional Hazards Model
# ==============================================================================

print("\n===============================================")
print("COX PROPORTIONAL HAZARDS MODEL")
print("===============================================")

# Fit Cox model
cox_model <- coxph(surv_obj ~ foundress_category, data = survival_data)
print(summary(cox_model))

# Extract hazard ratio
hr <- exp(coef(cox_model))
hr_ci <- exp(confint(cox_model))

cat(sprintf("\nHazard Ratio (Single vs Multiple): %.2f\n", hr))
cat(sprintf("95%% Confidence Interval: [%.2f, %.2f]\n", hr_ci[1], hr_ci[2]))

if (hr > 1) {
  cat(sprintf("\nInterpretation: Single foundress colonies have %.2fx higher risk of reaching 0 cells\n", hr))
} else {
  cat(sprintf("\nInterpretation: Single foundress colonies have %.2fx lower risk of reaching 0 cells\n", 1/hr))
}



# ==============================================================================
# For adult wasps present
# ==============================================================================

###############################################################################################
# To plot adults_present curves of single and multiple foundresses
###############################################################################################

library(dplyr)
library(ggplot2)

# ==============================================================================
# PART 1: Mean Adults Present Over Time
# ==============================================================================

# Calculate summary statistics for adults_present
adults_comparison <- wasp_2023_clean %>%
  group_by(obs_day, foundress_category) %>%
  summarise(
    mean_adults = mean(adults_present, na.rm = TRUE),
    se_adults = sd(adults_present, na.rm = TRUE) / sqrt(n()),
    n_colonies = n(),
    .groups = "drop"
  )

# Create the plot with ribbons
ggplot(adults_comparison, aes(x = obs_day, y = mean_adults,
                              color = foundress_category,
                              fill = foundress_category,
                              group = foundress_category)) +
  # Add ribbon first (background layer)
  geom_ribbon(aes(ymin = mean_adults - se_adults,
                  ymax = mean_adults + se_adults),
              alpha = 0.3, color = NA) +
  # Add line on top
  geom_line(size = 1.2) +
  # Add points on top
  geom_point(size = 3) +
  # Labels and theme
  labs(title = "Mean Adults Present Over Time",
       x = "Observation Day",
       y = "Mean Number of Adults +/- SE",
       color = "Foundress Category",
       fill = "Foundress Category") +
  theme_minimal() +
  theme(legend.position = "right")

# ==============================================================================
# PART 2: Calculate Growth Rates for Adults
# ==============================================================================

# Calculate growth rates for adults_present, normalized to Day 1
# growth_rate = (current adults - Day 1 adults) / Day 1 adults
adults_growth_rate_data <- wasp_2023_clean %>%
  arrange(col_no, obs_day) %>%
  group_by(col_no) %>%
  mutate(
    day1_adults = first(adults_present),
    daily_adults_growth_rate = (adults_present - day1_adults) / day1_adults
  ) %>%
  # Remove Day 1 itself (growth rate = 0 by definition)
  filter(obs_day != first(obs_day)) %>%
  # Exclude colonies that started with 0 adults (division by zero)
  filter(day1_adults > 0) %>%
  ungroup()

# Summary statistics by group
print("Summary Statistics for Adults Growth Rate:")
adults_growth_rate_data %>%
  group_by(foundress_category) %>%
  summarise(
    n = n(),
    mean_rate = mean(daily_adults_growth_rate, na.rm = TRUE),
    sd_rate = sd(daily_adults_growth_rate, na.rm = TRUE),
    median_rate = median(daily_adults_growth_rate, na.rm = TRUE),
    min_rate = min(daily_adults_growth_rate, na.rm = TRUE),
    max_rate = max(daily_adults_growth_rate, na.rm = TRUE),
    .groups = "drop"
  )

# ==============================================================================
# PART 3: Plot Adults Growth Rates Over Time
# ==============================================================================

# Calculate average growth rate at each observation day
avg_adults_growth_rate <- adults_growth_rate_data %>%
  group_by(obs_day, foundress_category) %>%
  summarise(
    n = n(),
    mean_rate = mean(daily_adults_growth_rate, na.rm = TRUE),
    se_rate = sd(daily_adults_growth_rate, na.rm = TRUE) / sqrt(n()),
    median_rate = median(daily_adults_growth_rate, na.rm = TRUE),
    .groups = "drop"
  )

# Plot growth rates with ribbons
ggplot(avg_adults_growth_rate, aes(x = obs_day, y = mean_rate,
                                   color = foundress_category,
                                   fill = foundress_category,
                                   group = foundress_category)) +
  # Confidence ribbons
  geom_ribbon(aes(ymin = mean_rate - se_rate,
                  ymax = mean_rate + se_rate),
              alpha = 0.3, color = NA) +
  # Lines and points
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  # Zero reference line
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray", size = 0.8) +
  # Annotations
  annotate("text", x = max(avg_adults_growth_rate$obs_day) * 0.95, y = 0.1,
           label = "Growth", color = "darkgreen", hjust = 1, size = 4) +
  annotate("text", x = max(avg_adults_growth_rate$obs_day) * 0.95, y = -0.1,
           label = "Decline", color = "darkred", hjust = 1, size = 4) +
  # Labels
  labs(title = "Normalized Adults Growth Rates Over Time (Relative to Day 1)",
       subtitle = "Mean +/- SE; dashed line at zero = no change from Day 1",
       x = "Observation Day",
       y = "Normalized Adults Growth Rate (proportion of Day 1)",
       color = "Foundress Category",
       fill = "Foundress Category") +
  theme_minimal() +
  theme(legend.position = "top",
        text = element_text(size = 12))

# ==============================================================================
# PART 4: Test Parametric Assumptions for Adults Growth Rate
# ==============================================================================

library(car)

# Boxplot to visualize distribution
ggplot(adults_growth_rate_data, aes(x = foundress_category,
                                    y = daily_adults_growth_rate,
                                    fill = foundress_category)) +
  geom_boxplot(outlier.alpha = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Distribution of Daily Adults Growth Rates",
       x = "Foundress Category",
       y = "Daily Adults Growth Rate (adults/day)") +
  theme_minimal() +
  theme(legend.position = "none")

# Q-Q plot to check normality
ggplot(adults_growth_rate_data, aes(sample = daily_adults_growth_rate,
                                    color = foundress_category)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ foundress_category) +
  labs(title = "Q-Q Plot: Adults Growth Rate",
       subtitle = "Points should follow line if data is normal") +
  theme_minimal()

# Shapiro-Wilk test for normality
# If p < 0.05, data is NOT normal
print("Normality Tests for Adults Growth Rate:")

single_adults_growth <- adults_growth_rate_data %>%
  filter(foundress_category == "Single") %>%
  pull(daily_adults_growth_rate)
print("Single foundresses:")
print(shapiro.test(single_adults_growth))

multiple_adults_growth <- adults_growth_rate_data %>%
  filter(foundress_category == "Multiple") %>%
  pull(daily_adults_growth_rate)
print("Multiple foundresses:")
print(shapiro.test(multiple_adults_growth))

# Levene's test for equal variances
# If p < 0.05, variances are NOT equal
print("Levene's Test for Equal Variances:")
leveneTest(daily_adults_growth_rate ~ foundress_category,
           data = adults_growth_rate_data)

# ==============================================================================
# PART 5: Statistical Test for Adults Growth Rate
# ==============================================================================

# Based on normality tests, choose appropriate test
print("\n===============================================")
print("STATISTICAL TEST: Adults Growth Rate Comparison")
print("===============================================")

# If assumptions NOT met (likely), use non-parametric test
print("\nMann-Whitney U Test (Wilcoxon Rank Sum Test):")
adults_growth_test <- wilcox.test(daily_adults_growth_rate ~ foundress_category,
                                  data = adults_growth_rate_data)
print(adults_growth_test)

# Interpret
if (adults_growth_test$p.value < 0.001) {
  cat("\nInterpretation: Highly significant difference (p < 0.001) ***\n")
} else if (adults_growth_test$p.value < 0.01) {
  cat("\nInterpretation: Very significant difference (p < 0.01) **\n")
} else if (adults_growth_test$p.value < 0.05) {
  cat("\nInterpretation: Significant difference (p < 0.05) *\n")
} else {
  cat("\nInterpretation: No significant difference (p >= 0.05)\n")
}

# ==============================================================================
# PART 6: Overall Comparison of Mean Adults Present
# ==============================================================================

# Calculate overall mean adults_present for each group
print("\n===============================================")
print("OVERALL MEAN ADULTS PRESENT BY GROUP")
print("===============================================")

overall_adults_summary <- wasp_2023_clean %>%
  group_by(foundress_category) %>%
  summarise(
    n_observations = n(),
    n_colonies = n_distinct(col_no),
    mean_adults = mean(adults_present, na.rm = TRUE),
    sd_adults = sd(adults_present, na.rm = TRUE),
    median_adults = median(adults_present, na.rm = TRUE),
    min_adults = min(adults_present, na.rm = TRUE),
    max_adults = max(adults_present, na.rm = TRUE),
    .groups = "drop"
  )

print(overall_adults_summary)

# Test overall difference in adults_present
print("\n===============================================")
print("STATISTICAL TEST: Overall Adults Present Comparison")
print("===============================================")

# Test normality for overall adults_present
single_adults_all <- wasp_2023_clean %>%
  filter(foundress_category == "Single") %>%
  pull(adults_present)

multiple_adults_all <- wasp_2023_clean %>%
  filter(foundress_category == "Multiple") %>%
  pull(adults_present)

print("Normality tests for adults_present:")
print("Single:")
print(shapiro.test(single_adults_all))
print("Multiple:")
print(shapiro.test(multiple_adults_all))

# Mann-Whitney U test for overall adults_present
print("\nMann-Whitney U Test for Overall Adults Present:")
overall_adults_test <- wilcox.test(adults_present ~ foundress_category,
                                   data = wasp_2023_clean)
print(overall_adults_test)

# Interpret
if (overall_adults_test$p.value < 0.001) {
  cat("\nInterpretation: Highly significant difference in adults present (p < 0.001) ***\n")
} else if (overall_adults_test$p.value < 0.01) {
  cat("\nInterpretation: Very significant difference in adults present (p < 0.01) **\n")
} else if (overall_adults_test$p.value < 0.05) {
  cat("\nInterpretation: Significant difference in adults present (p < 0.05) *\n")
} else {
  cat("\nInterpretation: No significant difference in adults present (p >= 0.05)\n")
}

# ==============================================================================
# PART 7: Compare by Time Periods (Optional)
# ==============================================================================

# Test adults_present in different time periods
print("\n===============================================")
print("ADULTS PRESENT BY TIME PERIOD")
print("===============================================")

wasp_with_periods <- wasp_2023_clean %>%
  mutate(period = case_when(
    obs_day <= 60 ~ "Early (<=60 days)",
    obs_day <= 120 ~ "Mid (61-120 days)",
    obs_day > 120 ~ "Late (>120 days)"
  ))

# Test each period
early_adults <- wasp_with_periods %>% filter(period == "Early (<=60 days)")
mid_adults <- wasp_with_periods %>% filter(period == "Mid (61-120 days)")
late_adults <- wasp_with_periods %>% filter(period == "Late (>120 days)")

# Early period test
if(nrow(early_adults) > 0 &&
   n_distinct(early_adults$foundress_category) == 2) {
  early_p <- wilcox.test(adults_present ~ foundress_category,
                         data = early_adults)$p.value
  cat(sprintf("Early period: p = %.4f\n", early_p))
} else {
  cat("Early period: Cannot test (insufficient data)\n")
}

# Mid period test
if(nrow(mid_adults) > 0 &&
   n_distinct(mid_adults$foundress_category) == 2) {
  mid_p <- wilcox.test(adults_present ~ foundress_category,
                       data = mid_adults)$p.value
  cat(sprintf("Mid period: p = %.4f\n", mid_p))
} else {
  cat("Mid period: Cannot test (insufficient data)\n")
}

# Late period test
if(nrow(late_adults) > 0 &&
   n_distinct(late_adults$foundress_category) == 2) {
  late_p <- wilcox.test(adults_present ~ foundress_category,
                        data = late_adults)$p.value
  cat(sprintf("Late period: p = %.4f\n", late_p))
} else {
  cat("Late period: Cannot test (insufficient data)\n")
}

# ==============================================================================
# SUMMARY OUTPUT
# ==============================================================================

cat("\n\n")
cat("=====================================\n")
cat("SUMMARY OF ADULTS PRESENT ANALYSIS\n")
cat("=====================================\n\n")

cat("1. MEAN ADULTS PRESENT:\n")
cat(sprintf("   Single: %.2f +/- %.2f (mean +/- SD)\n",
            overall_adults_summary$mean_adults[overall_adults_summary$foundress_category == "Single"],
            overall_adults_summary$sd_adults[overall_adults_summary$foundress_category == "Single"]))
cat(sprintf("   Multiple: %.2f +/- %.2f (mean +/- SD)\n",
            overall_adults_summary$mean_adults[overall_adults_summary$foundress_category == "Multiple"],
            overall_adults_summary$sd_adults[overall_adults_summary$foundress_category == "Multiple"]))
cat(sprintf("   Statistical test: p = %.4f\n\n", overall_adults_test$p.value))

cat("2. ADULTS GROWTH RATE:\n")
cat(sprintf("   Single: %.3f adults/day (mean)\n",
            mean(adults_growth_rate_data$daily_adults_growth_rate[adults_growth_rate_data$foundress_category == "Single"], na.rm = TRUE)))
cat(sprintf("   Multiple: %.3f adults/day (mean)\n",
            mean(adults_growth_rate_data$daily_adults_growth_rate[adults_growth_rate_data$foundress_category == "Multiple"], na.rm = TRUE)))
cat(sprintf("   Statistical test: p = %.4f\n\n", adults_growth_test$p.value))

cat("=====================================\n")
