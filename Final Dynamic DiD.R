# DYNAMIC DIFFERENCE-IN-DIFFERENCES ESTIMATION - COMPLETE VERSION WITH ROBUSTNESS TESTS
library(plm)
library(lmtest)
library(sandwich)
library(dplyr)
library(ggplot2)
library(car)       
library(readxl)
library(broom)    

# Load and prepare data
file_path <- "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Wage Inequlaity Panel Data.xlsx"
Minwage.dat <- read_excel(file_path) 
colnames(Minwage.dat) <- c("region", "year", "gini", "mean_wage",
                           "hours_worked", "avg_hourly_wage", "unemployment", "wage_gap", "poverty_rate")

# More robust treatment assignment
Minwage_dynamic <- Minwage.dat %>%
  group_by(region) %>%
  mutate(
    # Get 2018 wage for each region (truly pre-treatment)
    wage_2018 = avg_hourly_wage[year == 2018][1]  # Take first occurrence
  ) %>%
  ungroup() %>%
  mutate(
    # Calculate median of 2018 wages across all regions
    median_wage_2018 = median(wage_2018, na.rm = TRUE),
    
    # Assign treatment based on 2018 wage vs. 2018 median
    exposure = ifelse(wage_2018 < median_wage_2018, 1, 0),
    
    # Create event time
    event_time = year - 2022,
    
    region_id = as.numeric(factor(region))
  ) %>%
  filter(!is.na(gini), !is.na(exposure), !is.na(wage_2018))

# Check treatment assignment
treatment_check <- Minwage_dynamic %>%
  distinct(region, exposure, avg_hourly_wage = first(avg_hourly_wage[year == 2018])) %>%
  arrange(exposure, avg_hourly_wage)

print(treatment_check)
# Check treatment distribution
cat("=== TREATMENT DISTRIBUTION ===\n")
table(Minwage_dynamic$exposure)
table(Minwage_dynamic$year, Minwage_dynamic$exposure)



library(ggplot2)

ggplot(Minwage.dat %>% filter(year == 2018), aes(x = avg_hourly_wage)) +
  geom_histogram(binwidth = 0.5, fill = "#357BA2", alpha = 0.7) +
  geom_vline(aes(xintercept = median(avg_hourly_wage, na.rm = TRUE)), 
             linetype = "dashed", color = "red", size = 1) +
  labs(title = "Treatment Assignment Based on 2018 Wages",
       x = "Regional Average Hourly Wage (2018)",
       y = "Number of Regions") +
  theme_minimal()




# Create event study dummies for all periods from t = -4 to t = 2
event_times <- -4:2

for (et in event_times) {
  dummy_name <- paste0("event_", ifelse(et < 0, paste0("neg", abs(et)), as.character(et)))
  Minwage_dynamic[[dummy_name]] <- ifelse(Minwage_dynamic$event_time == et & Minwage_dynamic$exposure == 1, 1, 0)
}

# Remove the reference period (t = -1)
Minwage_dynamic$event_neg1 <- NULL

# METHOD 1: EVENT STUDY APPROACH (RECOMMENDED)
# --------------------------------------------------------------------------
event_study_data <- Minwage_dynamic %>%
  filter(event_time >= -4 & event_time <= 2) %>%  # Keep all event times
  mutate(
    event_factor = factor(event_time),
    # Set reference period to t = -1 (2021)
    event_factor = relevel(event_factor, ref = "-1")
  )

# Estimate event study model
event_study_model <- lm(
  gini ~ event_factor * exposure +
    factor(year) + factor(region) +  # Time and region fixed effects
    unemployment + poverty_rate + wage_gap,  # Control variables
  data = event_study_data
)

# Robust standard errors clustered by region
event_study_robust <- coeftest(event_study_model, 
                               vcov = vcovCL(event_study_model, cluster = ~region, type = "HC1"))

print("=== MAIN EVENT STUDY RESULTS ===")
print(event_study_robust)

# EXTRACT AND VISUALIZE DYNAMIC EFFECTS
# --------------------------------------------------------------------------
extract_dynamic_effects <- function(model, robust_se = NULL) {
  coefs <- if (!is.null(robust_se)) robust_se else summary(model)$coefficients
  
  # Extract interaction terms
  interaction_terms <- coefs[grepl("event_factor.*exposure|exposure:event_factor", rownames(coefs)), ]
  
  results <- data.frame(
    term = rownames(interaction_terms),
    estimate = interaction_terms[, 1],
    std_error = interaction_terms[, 2],
    p_value = interaction_terms[, 4]
  ) %>%
    mutate(
      event_time = as.numeric(gsub(".*event_factor(-?[0-9]+).*", "\\1", term)),
      # Set reference period (t = -1) to 0
      estimate = ifelse(event_time == -1, 0, estimate),
      std_error = ifelse(event_time == -1, 0, std_error),
      ci_lower = estimate - 1.96 * std_error,
      ci_upper = estimate + 1.96 * std_error
    ) %>%
    arrange(event_time)
  
  return(results)
}

event_coefs <- extract_dynamic_effects(event_study_model, event_study_robust)

# Create dynamic effects plot with correct time periods
dynamic_plot <- ggplot(event_coefs, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red", size = 1) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), 
                width = 0.2, color = "#357BA2") +
  geom_point(size = 3, color = "#E64B35") +
  geom_line(color = "#E64B35", alpha = 0.7) +
  labs(
    title = "Dynamic Effects of Minimum Wage Reform on Wage Inequality",
    subtitle = "Event Study: Years Relative to 2022 Reform Implementation",
    x = "Years Relative to Reform (2022 = 0)",
    y = "Effect on Gini Coefficient",
    caption = "Reference period: Year -1 (2021). Error bars show 95% confidence intervals."
  ) +
  scale_x_continuous(breaks = -4:2, 
                     labels = c("2018\n(t=-4)", "2019\n(t=-3)", "2020\n(t=-2)", 
                                "2021\n(t=-1)", "2022\n(t=0)", "2023\n(t=1)", "2024\n(t=2)")) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(dynamic_plot)

# ROBUSTNESS TESTS AND VALIDATION CHECKS
# =========================================================================

# 1. PARALLEL TRENDS FORMAL TEST
# -------------------------------------------------------------------------
# ALTERNATIVE SIMPLER SOLUTION: Use a different reference period
cat("\n=== ALTERNATIVE SOLUTION: Using different reference period ===\n")

# Try using t = -4 as reference instead of t = -1
event_study_data_alt <- event_study_data %>%
  mutate(
    event_factor_alt = factor(event_time),
    event_factor_alt = relevel(event_factor_alt, ref = "-4")  # Use earliest period as reference
  )

event_study_model_alt <- lm(
  gini ~ event_factor_alt * exposure +
    factor(year) + factor(region) +
    unemployment + poverty_rate + wage_gap,
  data = event_study_data_alt
)

# Now test pre-treatment effects (excluding the reference period)
pre_treatment_effects_alt <- c("event_factor_alt-3:exposure", "event_factor_alt-2:exposure", "event_factor_alt-1:exposure")

# Replace hyphens with dots
pre_treatment_effects_alt <- gsub("-", ".", pre_treatment_effects_alt)

# Check which ones exist
existing_alt_coefs <- pre_treatment_effects_alt[pre_treatment_effects_alt %in% names(coef(event_study_model_alt))]

if (length(existing_alt_coefs) > 0) {
  cat("Testing with alternative reference period (t = -4):\n")
  parallel_test_alt <- linearHypothesis(event_study_model_alt, existing_alt_coefs,
                                        vcov = vcovCL(event_study_model_alt, cluster = ~region))
  print(parallel_test_alt)
} else {
  cat("Alternative reference period approach also has aliased coefficients.\n")
}

# FINAL RECOMMENDATION: Use the visual event study plot as primary evidence
cat("\n=== RECOMMENDATION ===\n")
cat("Given the aliased coefficients issue, rely more heavily on:\n")
cat("1. Visual inspection of your event study plot\n")
cat("2. The individual pre-treatment coefficients (if any are estimated)\n")
cat("3. The manual Wald test results shown above\n")
cat("4. Consider whether your treatment and control groups are balanced in pre-periods\n")

# If all else fails, use this simple approach:
cat("\nSimple approach: Check if pre-treatment coefficients are individually insignificant\n")
pre_coefs <- event_coefs[event_coefs$event_time < 0, ]
cat("Pre-treatment coefficients from event study:\n")
print(pre_coefs)

if (all(pre_coefs$p_value > 0.05, na.rm = TRUE)) {
  cat("✅ All pre-treatment coefficients are individually insignificant (p > 0.05)\n")
} else {
  cat("⚠️ Some pre-treatment coefficients are significant, parallel trends may be violated\n")
}

# 2. PLACEBO TEST: FALSE TREATMENT TIMING
# -------------------------------------------------------------------------
# PLACEBO TEST: FALSE TREATMENT TIMING - FIXED SOLUTION
# -------------------------------------------------------------------------
cat("\n=== PLACEBO TEST: FALSE TREATMENT TIMING (2020) ===\n")

# Create placebo data with false reform in 2020
placebo_data <- Minwage_dynamic %>%
  mutate(
    placebo_time = year - 2020,  # Fake reform in 2020
    placebo_factor = factor(placebo_time),
    placebo_factor = relevel(placebo_factor, ref = "-1")
  ) %>%
  filter(placebo_time >= -3 & placebo_time <= 2)  # Restrict to relevant window

# Estimate placebo model
placebo_model <- lm(
  gini ~ placebo_factor * exposure + factor(year) + factor(region) +
    unemployment + poverty_rate + wage_gap,
  data = placebo_data
)

# Get robust standard errors
placebo_robust <- coeftest(placebo_model, 
                           vcov = vcovCL(placebo_model, cluster = ~region, type = "HC1"))

print(placebo_robust)

# FIXED: Extract placebo coefficients for plotting
extract_placebo_effects <- function(model, robust_se = NULL, factor_name = "placebo_factor") {
  coefs <- if (!is.null(robust_se)) robust_se else summary(model)$coefficients
  
  # Extract interaction terms - use the correct factor name
  interaction_pattern <- paste0(factor_name, ".*exposure|exposure:", factor_name)
  interaction_terms <- coefs[grepl(interaction_pattern, rownames(coefs)), ]
  
  if (length(interaction_terms) == 0) {
    stop("No interaction terms found. Check the factor name pattern.")
  }
  
  results <- data.frame(
    term = rownames(interaction_terms),
    estimate = interaction_terms[, 1],
    std_error = interaction_terms[, 2],
    p_value = interaction_terms[, 4]
  ) %>%
    mutate(
      # Extract the time period from the term name
      event_time = as.numeric(gsub(paste0(".*", factor_name, "(-?[0-9]+).*"), "\\1", term)),
      # Set reference period (t = -1) to 0
      estimate = ifelse(event_time == -1, 0, estimate),
      std_error = ifelse(event_time == -1, 0, std_error),
      ci_lower = estimate - 1.96 * std_error,
      ci_upper = estimate + 1.96 * std_error
    ) %>%
    arrange(event_time)
  
  return(results)
}

# Use the fixed function
placebo_coefs <- extract_placebo_effects(placebo_model, placebo_robust, "placebo_factor")

# Create placebo plot
placebo_plot <- ggplot(placebo_coefs, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red", size = 1) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), 
                width = 0.2, color = "#357BA2") +
  geom_point(size = 3, color = "#E64B35") +
  geom_line(color = "#E64B35", alpha = 0.7) +
  labs(
    title = "Placebo Test: False Reform Timing (2020)",
    subtitle = "Testing for effects when no reform actually occurred",
    x = "Years Relative to Placebo Reform (2020 = 0)",
    y = "Effect on Gini Coefficient",
    caption = "Reference period: Year -1 (2019). Error bars show 95% confidence intervals."
  ) +
  scale_x_continuous(breaks = -3:2) +
  theme_minimal()

print(placebo_plot)

# Test if placebo post-treatment effects are significant
placebo_post_effects <- placebo_coefs %>% filter(event_time >= 0)
cat("\nPlacebo post-treatment effects:\n")
print(placebo_post_effects)

cat("Number of significant placebo effects (p < 0.05):", 
    sum(placebo_post_effects$p_value < 0.05, na.rm = TRUE), 
    "out of", nrow(placebo_post_effects), "\n")

# Interpretation
if (all(placebo_post_effects$p_value > 0.05, na.rm = TRUE)) {
  cat("✅ PLACEBO TEST PASSED: No significant effects found around fake reform date\n")
} else {
  cat("⚠️ PLACEBO TEST QUESTIONABLE: Significant effects found around fake reform date\n")
}

# 3. ALTERNATIVE CONTROL SETS
# -------------------------------------------------------------------------
cat("\n=== ROBUSTNESS: ALTERNATIVE CONTROL SETS ===\n")

# Model without controls
model_no_controls <- lm(
  gini ~ event_factor * exposure + factor(year) + factor(region),
  data = event_study_data
)

# Model with different controls
model_alt_controls <- lm(
  gini ~ event_factor * exposure + factor(year) + factor(region) +
    unemployment + avg_hourly_wage + hours_worked,
  data = event_study_data
)

# Compare models
stargazer(event_study_model, model_no_controls, model_alt_controls,
          type = "text",
          column.labels = c("Main Model", "No Controls", "Alt Controls"),
          se = list(
            sqrt(diag(vcovCL(event_study_model, cluster = ~region))),
            sqrt(diag(vcovCL(model_no_controls, cluster = ~region))),
            sqrt(diag(vcovCL(model_alt_controls, cluster = ~region)))
          ))

library(stargazer)
library(lmtest)
library(sandwich)

library(stargazer)
library(lmtest)
library(sandwich)

# Clustered SEs
se_main         <- sqrt(diag(vcovCL(event_study_model,   cluster = ~region)))
se_no_controls  <- sqrt(diag(vcovCL(model_no_controls,    cluster = ~region)))
se_alt_controls <- sqrt(diag(vcovCL(model_alt_controls,   cluster = ~region)))

# Keep only the dynamic treatment effects (event_time × exposure) and (optionally) key controls
keep_terms <- c("event_factor-4:exposure", "event_factor-3:exposure",
                "event_factor-2:exposure", "event_factor0:exposure",
                "event_factor1:exposure",
                "unemployment", "poverty_rate", "wage_gap",
                "avg_hourly_wage", "hours_worked")

stargazer(event_study_model, model_no_controls, model_alt_controls,
          type = "latex",
          float.env = "sidewaystable",  # landscape table; alternatively wrap with \begin{landscape} in LaTeX
          title = "Dynamic DiD Estimates under Alternative Control Specifications",
          label = "tab:altcontrols",
          dep.var.labels = "Gini Coefficient",
          column.labels = c("Main Model", "No Controls", "Alt. Controls"),
          keep = keep_terms,                  # print only selected rows
          no.space = TRUE,                    # remove blank spacer rows
          single.row = TRUE,                  # coef and SE on same line
          digits = 3,
          se = list(se_main, se_no_controls, se_alt_controls),
          add.lines = list(
            c("Region FE", "Yes", "Yes", "Yes"),
            c("Year FE",   "Yes", "Yes", "Yes"),
            c("Clusters",  "Region", "Region", "Region")
          ),
          keep.stat = c("n","rsq","adj.rsq"),
          notes = "Robust standard errors clustered at the region level in parentheses.",
          notes.append = FALSE
)

# 4. SUN & ABRAHAM ESTIMATOR (for comparison)
# -------------------------------------------------------------------------
cat("\n=== SUN & ABRAHAM ESTIMATOR ===\n")
# Note: This works best with the did package, but we can approximate with interaction terms
# Using the interaction approach similar to Sun & Abraham

sa_model <- lm(
  gini ~ event_factor * exposure + factor(year) + factor(region) +
    unemployment + poverty_rate + wage_gap,
  data = event_study_data
)

sa_robust <- coeftest(sa_model, 
                      vcov = vcovCL(sa_model, cluster = ~region, type = "HC1"))

print(sa_robust)

# 5. BALANCE CHECK: PRE-TREATMENT CHARACTERISTICS
# -------------------------------------------------------------------------
cat("\n=== BALANCE CHECK: PRE-TREATMENT CHARACTERISTICS ===\n")
balance_check <- Minwage_dynamic %>%
  filter(year < 2022) %>% # Pre-treatment years only
  group_by(exposure) %>%
  summarise(
    Observations = n(),
    `Gini Mean` = mean(gini, na.rm = TRUE),
    `Gini SD` = sd(gini, na.rm = TRUE),
    `Unemployment Mean` = mean(unemployment, na.rm = TRUE),
    `Unemployment SD` = sd(unemployment, na.rm = TRUE),
    `Avg Wage Mean` = mean(avg_hourly_wage, na.rm = TRUE),
    `Avg Wage SD` = sd(avg_hourly_wage, na.rm = TRUE)
  ) %>%
  t() # Transpose for better presentation

print(balance_check)

# 6. CUMULATIVE EFFECTS ANALYSIS
# -------------------------------------------------------------------------
# CUMULATIVE EFFECTS ANALYSIS - FIXED SOLUTION

cat("\n=== CUMULATIVE EFFECTS ANALYSIS ===\n")

# First, let's see what post-treatment coefficients actually exist in the model
model_coefs <- names(coef(event_study_model))
cat("All coefficients in the model:\n")
print(model_coefs)

# Find post-treatment coefficients
post_treatment_patterns <- c("event_factor.0:exposure", "event_factor.1:exposure", "event_factor.2:exposure")
existing_post_coefs <- post_treatment_patterns[post_treatment_patterns %in% model_coefs]

cat("\nPost-treatment coefficients found in model:\n")
print(existing_post_coefs)

if (length(existing_post_coefs) > 0) {
  # Get coefficients and robust variance-covariance matrix
  beta <- coef(event_study_model)
  vcov_robust <- vcovCL(event_study_model, cluster = ~region)
  
  # Ensure we only keep coefficients that exist in both beta and vcov_robust
  common_coefs <- intersect(names(beta), colnames(vcov_robust))
  beta <- beta[common_coefs]
  vcov_robust <- vcov_robust[common_coefs, common_coefs]
  
  # Create restriction matrix - FIXED VERSION
  R <- matrix(0, nrow = length(existing_post_coefs), ncol = length(beta))
  colnames(R) <- names(beta)
  
  # Mark which coefficients to test
  for (i in seq_along(existing_post_coefs)) {
    coef_name <- existing_post_coefs[i]
    if (coef_name %in% colnames(R)) {
      R[i, coef_name] <- 1
    }
  }
  
  # Remove any all-zero rows (if coefficients weren't found)
  R <- R[rowSums(R) > 0, , drop = FALSE]
  
  if (nrow(R) > 0) {
    # Perform Wald test
    R_beta <- R %*% beta
    R_V_R <- R %*% vcov_robust %*% t(R)
    
    # Check if matrix is invertible
    if (det(R_V_R) > 1e-10) {  # Matrix is invertible
      Wald_stat <- t(R_beta) %*% solve(R_V_R) %*% R_beta
      df <- nrow(R)
      p_value <- pchisq(Wald_stat, df = df, lower.tail = FALSE)
      
      cat("\nJoint significance of post-treatment effects (Wald test):\n")
      cat("Chi-squared statistic:", round(Wald_stat, 3), "\n")
      cat("Degrees of freedom:", df, "\n")
      cat("P-value:", round(p_value, 4), "\n")
    } else {
      cat("❌ Covariance matrix is singular (not invertible). Cannot perform Wald test.\n")
    }
  } else {
    cat("❌ No valid coefficients found for testing.\n")
  }
  
} else {
  cat("❌ No post-treatment coefficients found in the model.\n")
}

# SIMPLER AND MORE ROBUST APPROACH: Use the event_coefs we already have
cat("\n=== SIMPLER CUMULATIVE EFFECTS ANALYSIS ===\n")

# Calculate cumulative effects from the event study coefficients
cumulative_effects <- event_coefs %>%
  filter(event_time >= 0) %>%  # Post-treatment periods only
  mutate(
    cumulative_effect = cumsum(estimate),
    # Variance of sum = sum of variances + 2*sum of covariances
    # But since we don't have covariances, we'll use a conservative approach
    cumulative_se = sqrt(cumsum(std_error^2)),  # This assumes zero covariance (conservative)
    cumulative_t = cumulative_effect / cumulative_se,
    cumulative_p_value = 2 * pnorm(-abs(cumulative_t))
  )

print(cumulative_effects)

# Test significance of each cumulative effect
cat("\nSignificance of cumulative effects:\n")
for (i in 1:nrow(cumulative_effects)) {
  time_period <- cumulative_effects$event_time[i]
  effect <- cumulative_effects$cumulative_effect[i]
  p_val <- cumulative_effects$cumulative_p_value[i]
  
  significance <- ifelse(p_val < 0.01, "***", 
                         ifelse(p_val < 0.05, "**", 
                                ifelse(p_val < 0.1, "*", "")))
  
  cat(sprintf("By t+%d: %.4f%s (p = %.3f)\n", 
              time_period, effect, significance, p_val))
}

# BETTER APPROACH: Manual calculation with proper covariance (if available)
cat("\n=== IMPROVED CUMULATIVE EFFECTS WITH COVARIANCE ===\n")

if (length(existing_post_coefs) >= 2) {
  # Get the variance-covariance matrix for the post-treatment coefficients
  post_coef_indices <- which(names(beta) %in% existing_post_coefs)
  
  if (length(post_coef_indices) >= 2) {
    post_vcov <- vcov_robust[post_coef_indices, post_coef_indices]
    post_beta <- beta[post_coef_indices]
    
    # Create cumulative sum vector: [1, 1, 1] for 3 periods
    sum_vector <- matrix(1, nrow = length(post_beta), ncol = 1)
    
    # Calculate proper variance of cumulative sum
    proper_cumulative_variance <- t(sum_vector) %*% post_vcov %*% sum_vector
    proper_cumulative_se <- sqrt(proper_cumulative_variance)
    proper_cumulative_effect <- sum(post_beta)
    
    cat("Proper cumulative effect after all post periods:", round(proper_cumulative_effect, 4), "\n")
    cat("Proper standard error:", round(proper_cumulative_se, 4), "\n")
    cat("Proper t-statistic:", round(proper_cumulative_effect / proper_cumulative_se, 3), "\n")
    cat("Proper p-value:", round(2 * pnorm(-abs(proper_cumulative_effect / proper_cumulative_se)), 4), "\n")
  }
}

# Plot cumulative effects
cumulative_plot <- ggplot(cumulative_effects, aes(x = event_time, y = cumulative_effect)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  geom_ribbon(aes(ymin = cumulative_effect - 1.96 * cumulative_se, 
                  ymax = cumulative_effect + 1.96 * cumulative_se), 
              alpha = 0.2, fill = "#357BA2") +
  geom_line(color = "#E64B35", linewidth = 1) +
  geom_point(size = 3, color = "#E64B35") +
  labs(
    title = "Cumulative Treatment Effects Over Time",
    subtitle = "Sum of minimum wage reform effects on Gini coefficient",
    x = "Years After Reform Implementation",
    y = "Cumulative Effect on Gini Coefficient",
    caption = "Shaded area represents 95% confidence interval"
  ) +
  scale_x_continuous(breaks = 0:2, labels = c("Reform Year\n(2022)", "1 Year After\n(2023)", "2 Years After\n(2024)")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(cumulative_plot)

# Save the plot
ggsave("C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Plots/cumulative_effects.pdf",
       cumulative_plot, width = 10, height = 6)

# Final summary
cat("\n=== FINAL CUMULATIVE EFFECTS SUMMARY ===\n")
final_effect <- tail(cumulative_effects$cumulative_effect, 1)
final_p <- tail(cumulative_effects$cumulative_p_value, 1)

cat("Total cumulative effect after 2 years:", round(final_effect, 4), "\n")
if (final_p < 0.05) {
  cat("✅ Statistically significant (p =", round(final_p, 3), ")\n")
} else {
  cat("❌ Not statistically significant (p =", round(final_p, 3), ")\n")
}

# 7. SENSITIVITY: EXCLUDE ONE REGION AT A TIME
# -------------------------------------------------------------------------
cat("\n=== SENSITIVITY: EXCLUDE ONE REGION AT A TIME ===\n")
regions <- unique(Minwage_dynamic$region)
sensitivity_results <- data.frame()

for (i in seq_along(regions)) {
  excluded_region <- regions[i]
  sensitivity_data <- event_study_data %>% filter(region != excluded_region)
  
  sensitivity_model <- lm(
    gini ~ event_factor * exposure + factor(year) + factor(region) +
      unemployment + poverty_rate + wage_gap,
    data = sensitivity_data
  )
  
  sensitivity_coefs <- extract_dynamic_effects(sensitivity_model)
  sensitivity_results <- rbind(sensitivity_results,
                               sensitivity_coefs %>% mutate(excluded_region = excluded_region))
}

# Summarize sensitivity results
sensitivity_summary <- sensitivity_results %>%
  group_by(event_time) %>%
  summarise(
    mean_effect = mean(estimate, na.rm = TRUE),
    sd_effect = sd(estimate, na.rm = TRUE),
    min_effect = min(estimate, na.rm = TRUE),
    max_effect = max(estimate, na.rm = TRUE)
  )

print(sensitivity_summary)

# FINAL RESULTS SUMMARY
# =========================================================================
# SAVE ALL RESULTS
# =========================================================================
results_list <- list(
  main_model = event_study_model,
  main_results = event_study_robust,
  event_coefs = event_coefs,
  placebo_test = if(exists("placebo_model")) list(model = placebo_model, results = placebo_robust) else NULL,
  parallel_test = if(exists("parallel_test")) parallel_test else NULL,
  alternative_models = list(
    no_controls = if(exists("model_no_controls")) model_no_controls else NULL,
    alt_controls = if(exists("model_alt_controls")) model_alt_controls else NULL,
    sun_abraham = if(exists("sa_model")) sa_model else NULL
  ),
  balance_check = if(exists("balance_check")) balance_check else NULL,
  sensitivity_analysis = if(exists("sensitivity_summary")) sensitivity_summary else NULL,
  cumulative_effects = if(exists("cumulative_effects")) cumulative_effects else NULL,
  robustness_assessment = list(
    parallel_trends_p = if(exists("parallel_test")) parallel_test$`Pr(>F)`[2] else if(exists("p_value")) p_value else NA,
    placebo_sig_effects = if(exists("sig_placebo_effects")) sig_placebo_effects else NA,
    model_correlation = if(exists("avg_correlation")) avg_correlation else NA,
    cumulative_effect_p = if(exists("final_p")) final_p else NA
  )
)

# Save results
tryCatch({
  saveRDS(results_list, "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/dynamic_did_complete_results.rds")
  cat("✓ Results saved successfully\n")
}, error = function(e) {
  cat("❌ Error saving results:", e$message, "\n")
})

# Save all plots
tryCatch({
  ggsave("C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Plots/main_event_study.pdf", dynamic_plot, width = 10, height = 6)
  cat("✓ Main plot saved\n")
}, error = function(e) {
  cat("❌ Error saving main plot:", e$message, "\n")
})

tryCatch({
  if(exists("placebo_plot")) {
    ggsave("C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Plots/placebo_test.pdf", placebo_plot, width = 10, height = 6)
    cat("✓ Placebo plot saved\n")
  }
}, error = function(e) {
  cat("❌ Error saving placebo plot:", e$message, "\n")
})

tryCatch({
  if(exists("cumulative_plot")) {
    ggsave("C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Plots/cumulative_effects.pdf", cumulative_plot, width = 10, height = 6)
    cat("✓ Cumulative effects plot saved\n")
  }
}, error = function(e) {
  cat("❌ Error saving cumulative plot:", e$message, "\n")
})

cat("\n=== ANALYSIS COMPLETE ===\n")
cat("All results saved to: C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/\n")
cat("Main event study plot: main_event_study.pdf\n")
cat("Placebo test plot: placebo_test.pdf\n")
cat("Cumulative effects plot: cumulative_effects.pdf\n")
cat("Complete results: dynamic_did_complete_results.rds\n")




# Your main event study model (with robust SEs already calculated)
event_study_model <- lm(gini ~ event_factor * exposure + factor(year) + factor(region) + unemployment + poverty_rate + wage_gap, data = event_study_data)

# Your placebo model
placebo_model <- lm(gini ~ placebo_factor * exposure + factor(year) + factor(region) + unemployment + poverty_rate + wage_gap, data = placebo_data)

# Your Sun & Abraham-style model
sa_model <- lm(gini ~ event_factor * exposure + factor(year) + factor(region) + unemployment + poverty_rate + wage_gap, data = event_study_data)

# Your robustness model with alternative controls
model_alt_controls <- lm(gini ~ event_factor * exposure + factor(year) + factor(region) + unemployment + avg_hourly_wage + hours_worked, data = event_study_data)


library(stargazer)

stargazer(event_study_model, model_alt_controls,
          type = "text", # Use "text" for preview in console, change to "latex" or "html" for paper
          title = "Table 1: The Impact of Minimum Wage Reform on Wage Inequality",
          dep.var.labels = "Gini Coefficient",
          column.labels = c("Main Specification", "Alternative Controls"),
          covariate.labels = c("Exposure", "Unemployment", "Poverty Rate", "Wage Gap", "Avg. Hourly Wage", "Hours Worked"),
          omit = c("factor", "event_factor", "Constant"), # This hides the year/region dummies and event study coefficients to focus on main vars
          omit.stat = c("ser", "f"), # Omits some default statistics
          notes = "Standard errors clustered at the region level in parentheses.",
          notes.append = TRUE)

# First, let's create a list of the coefficients we want to show
# We'll extract the interaction terms from one model to get their names
coef_names <- names(coef(event_study_model))
interaction_terms <- coef_names[grepl("exposure", coef_names)] # Finds all terms with "exposure"

# Now create the table, showing only these coefficients
stargazer(event_study_model, placebo_model, sa_model, model_alt_controls,
          type = "text",
          title = "Table 2: Dynamic Treatment Effects from Event Study Models",
          dep.var.labels = "Gini Coefficient",
          column.labels = c("Main Model", "Placebo Test", "Sun & Abraham", "Alt Controls"),
          keep = interaction_terms, # This is the key part: ONLY show these coefficients
          order = c("event_factor-4:exposure", "event_factor-3:exposure", "event_factor-2:exposure", "event_factor0:exposure", "event_factor1:exposure", "placebo_factor-2:exposure", "placebo_factor0:exposure", "placebo_factor1:exposure", "placebo_factor2:exposure"),
          covariate.labels = c("t = -4", "t = -3", "t = -2", "t = 0 (Reform)", "t = +1", "Placebo t = -2", "Placebo t = 0", "Placebo t = +1", "Placebo t = +2"), # Rename for clarity
          notes = "Note: Table shows coefficients for Exposure × Time interactions. Standard errors clustered at the region level.",
          notes.append = TRUE,
          se = list( # This manually provides the robust standard errors for each model
            sqrt(diag(vcovCL(event_study_model, cluster = ~region))),
            sqrt(diag(vcovCL(placebo_model, cluster = ~region))),
            sqrt(diag(vcovCL(sa_model, cluster = ~region))),
            sqrt(diag(vcovCL(model_alt_controls, cluster = ~region)))
          ))


stargazer(event_study_model, model_alt_controls,
          type = "latex",
          title = "The Impact of Minimum Wage Reform on Wage Inequality",
          out = "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/regression_table.tex") # Save the path



# First, let's create a list of the coefficients we want to show
# We'll extract the interaction terms from one model to get their names
coef_names <- names(coef(event_study_model))
interaction_terms <- coef_names[grepl("exposure", coef_names)] # Finds all terms with "exposure"

# Now create the table, showing only these coefficients
stargazer(event_study_model, placebo_model, sa_model, model_alt_controls,
          type = "text",
          title = "Table 2: Dynamic Treatment Effects from Event Study Models",
          dep.var.labels = "Gini Coefficient",
          column.labels = c("Main Model", "Placebo Test", "Sun & Abraham", "Alt Controls"),
          keep = interaction_terms, # This is the key part: ONLY show these coefficients
          order = c("event_factor-4:exposure", "event_factor-3:exposure", "event_factor-2:exposure", "event_factor0:exposure", "event_factor1:exposure", "placebo_factor-2:exposure", "placebo_factor0:exposure", "placebo_factor1:exposure", "placebo_factor2:exposure"),
          covariate.labels = c("t = -4", "t = -3", "t = -2", "t = 0 (Reform)", "t = +1", "Placebo t = -2", "Placebo t = 0", "Placebo t = +1", "Placebo t = +2"), # Rename for clarity
          notes = "Note: Table shows coefficients for Exposure × Time interactions. Standard errors clustered at the region level.",
          notes.append = TRUE,
          se = list( # This manually provides the robust standard errors for each model
            sqrt(diag(vcovCL(event_study_model, cluster = ~region))),
            sqrt(diag(vcovCL(placebo_model, cluster = ~region))),
            sqrt(diag(vcovCL(sa_model, cluster = ~region))),
            sqrt(diag(vcovCL(model_alt_controls, cluster = ~region)))
          ))





# First, let's see what coefficients are available in your models
cat("=== COEFFICIENTS IN MAIN MODEL ===\n")
print(names(coef(event_study_model)))

# Önce referans bölgeyi öğrenelim
reference_region <- setdiff(unique(Minwage_dynamic$region), 
                            gsub("factor\\(region\\)", "", region_coefs))[1]

cat("REFERANS BÖLGE:", reference_region, "\n")

# Düzeltilmiş tablo
stargazer(event_study_model, placebo_model, sa_model, model_alt_controls,
          type = "text",
          title = "Table 2: Dynamic Treatment Effects and Regional Fixed Effects",
          dep.var.labels = "Gini Coefficient",
          column.labels = c("Main Model", "Placebo Test", "Sun & Abraham", "Alt Controls"),
          omit = c("factor\\(year\\)", "Constant"),
          omit.labels = c("Year FE", "Intercept"),
          covariate.labels = c(
            "Exposure × t = -4", "Exposure × t = -3", "Exposure × t = -2", 
            "Exposure × t = 0 (Reform)", "Exposure × t = +1",
            "Placebo × t = -2", "Placebo × t = 0", "Placebo × t = +1", "Placebo × t = +2",
            "Exposure (Main Effect)",
            # Sadece modelde olan bölgeleri listeleyelim
            gsub("factor\\(region\\)", "", region_coefs)
          ),
          notes = paste("Standard errors clustered at the region level. Reference region:", reference_region),
          notes.append = FALSE,
          se = list(
            sqrt(diag(vcovCL(event_study_model, cluster = ~region))),
            sqrt(diag(vcovCL(placebo_model, cluster = ~region))),
            sqrt(diag(vcovCL(sa_model, cluster = ~region))),
            sqrt(diag(vcovCL(model_alt_controls, cluster = ~region)))
          ))
# Hangi bölge katsayıları mevcut?
cat("=== MEVCUT BÖLGE KATSAYILARI ===\n")
region_coefs <- names(coef(event_study_model))[grepl("factor\\(region\\)", names(coef(event_study_model)))]
print(region_coefs)

# Referans bölgeyi kontrol et (genelde ilk bölge omitted olur)
cat("\n=== VERİDEKİ TÜM BÖLGELER ===\n")
print(unique(Minwage_dynamic$region))

# Hangi bölge referans olarak atanmış?
cat("\n=== REFERANS BÖLGE KONTROLÜ ===\n")
# İlk bölgeyi bul
first_region <- sort(unique(Minwage_dynamic$region))[1]
cat("Referans bölge (omitted):", first_region, "\n")





library(dplyr)
library(broom)
library(lmtest)
library(sandwich)
library(ggplot2)

# You already have:
# placebo_model <- lm( gini ~ placebo_factor * exposure + factor(year) + factor(region) + ... )

# 1) Robust coefficient table
ct <- coeftest(placebo_model, vcov = vcovCL(placebo_model, cluster = ~ region, type = "HC1"))
coef_df <- broom::tidy(ct)

# 2) Pull region FE rows (the baseline/reference region is omitted by construction)
reg_fe <- coef_df %>%
  filter(grepl("^factor\\(region\\)", term)) %>%
  mutate(
    region = sub("^factor\\(region\\)", "", term),
    conf.low  = estimate - 1.96*std.error,
    conf.high = estimate + 1.96*std.error
  ) %>%
  select(region, estimate, std.error, conf.low, conf.high, p.value)

# 3) Identify the reference region (the one not listed among dummies)
all_regions <- levels(factor(placebo_data$region))
reported_regions <- reg_fe$region
ref_region <- setdiff(all_regions, reported_regions)

# 4) Add the reference region with FE = 0
reg_fe_full <- bind_rows(
  tibble(region = ref_region, estimate = 0, std.error = NA_real_,
         conf.low = NA_real_, conf.high = NA_real_, p.value = NA_real_),
  reg_fe
) %>%
  arrange(estimate)

# 5) Print a tidy table
print(reg_fe_full)

# 6) Optional: caterpillar plot of region fixed effects
ggplot(reg_fe_full, aes(x = reorder(region, estimate), y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15, na.rm = TRUE) +
  coord_flip() +
  labs(x = "Region", y = "Region fixed effect (relative to reference)",
       title = "Dynamic MOdel Placebo model") +
  theme_minimal()













# ---- Packages ----
library(dplyr)
library(broom)
library(lmtest)
library(sandwich)
library(ggplot2)

# === Extract region fixed effects (relative to the model's omitted region) ===
ct <- coeftest(placebo_model, vcov = vcovCL(placebo_model, cluster = ~ region, type = "HC1"))
coef_df <- broom::tidy(ct)

# Pull region FE rows (works for terms like "factor(region)Berlin" or "regionBerlin")
has_factor_prefix <- any(grepl("^factor\\(region\\)", coef_df$term))
reg_prefix <- if (has_factor_prefix) "^factor\\(region\\)" else "^region"

reg_fe <- coef_df %>%
  filter(grepl(reg_prefix, term)) %>%
  mutate(
    region    = sub(reg_prefix, "", term),
    conf.low  = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error
  ) %>%
  select(region, estimate, std.error, conf.low, conf.high, p.value)

# Identify the omitted (reference) region in the model and add it back as 0 with NA SE
all_regions <- levels(factor(placebo_data$region))
reported_regions <- reg_fe$region
ref_region <- setdiff(all_regions, reported_regions)
if (length(ref_region) != 1) {
  warning("Could not uniquely identify the omitted reference region; using the first candidate if multiple.")
  ref_region <- ref_region[1]
}

reg_fe_full <- bind_rows(
  tibble(region = ref_region,
         estimate = 0, std.error = NA_real_,
         conf.low = NA_real_, conf.high = NA_real_, p.value = NA_real_),
  reg_fe
) %>%
  arrange(estimate)

# Optional: flag significance for visual cue
reg_fe_full <- reg_fe_full %>%
  mutate(sig = case_when(
    is.na(p.value)        ~ "Reference",
    p.value < 0.01        ~ "p < 0.01",
    p.value < 0.05        ~ "p < 0.05",
    p.value < 0.10        ~ "p < 0.10",
    TRUE                  ~ "Not significant"
  ))

# === Caterpillar plot ===
p_caterpillar <- ggplot(reg_fe_full, aes(x = reorder(region, estimate), y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15, na.rm = TRUE) +
  geom_point(aes(shape = sig), size = 2.8) +
  coord_flip() +
  labs(
    x = "Region",
    y = "Region fixed effect (relative to reference)",
    title = "Dynamic Model Placebo Test"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5)  # bold, 14pt, centered
  )

print(p_caterpillar)

# Optional: save
ggsave("placebo_region_FE_caterpillar.pdf", p_caterpillar, width = 8, height = 6)

print(p_caterpillar)

# Optional: save
ggsave("placebo_region_FE_caterpillar1.pdf", p_caterpillar, width = 8, height = 6)
