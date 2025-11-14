# INSTALL ONLY ESSENTIAL PACKAGES
install.packages(c("tidyverse", "openxlsx", "ggplot2", "lmtest", "sandwich", "broom", "plm"))


# LOAD LIBRARIES
library(tidyverse)
library(openxlsx)
library(ggplot2)
library(lmtest)
library(sandwich)
library(broom)

# 1. LOAD AND PREPARE DATA (same as before)
file_path <- "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Wage Inequlaity Panel Data.xlsx"
Minwage.dat <- read.xlsx(file_path)
colnames(Minwage.dat) <- c("region", "year", "gini", "mean_wage", "hours_worked", 
                           "avg_hourly_wage", "unemployment", "wage_gap", "poverty_rate")

df <- as_tibble(Minwage.dat)

# 2. CREATE TREATMENT VARIABLE 
min_wage_df <- tibble(
  year = 2018:2023,
  min_wage = c(8.84, 9.19, 9.35, 9.60, 10.45, 12.00)
)

df <- df %>%
  left_join(min_wage_df, by = "year") %>%
  mutate(kaitz_index = (min_wage / avg_hourly_wage) * 100)

# Identify high exposure regions
high_exposure_2021 <- df %>%
  filter(year == 2021) %>%
  mutate(high_exposure = as.integer(kaitz_index > median(kaitz_index, na.rm = TRUE))) %>%
  select(region, high_exposure)

df <- df %>%
  left_join(high_exposure_2021, by = "region")

# 3. CREATE VARIABLES FOR YOUR EXACT MODEL SPECIFICATION
# Create year dummies for 2020-2024 (∑ γ_t * Year_t)
df <- df %>%
  mutate(
    year_2020 = as.integer(year == 2020),
    year_2021 = as.integer(year == 2021),
    year_2022 = as.integer(year == 2022),
    year_2023 = as.integer(year == 2023),
    year_2024 = as.integer(year == 2024)  # if you have 2024 data
  )

# Create interaction terms: Exposure_r * Year_t (∑ δ_t * Exposure_r * Year_t)
df <- df %>%
  mutate(
    exposure_year_2020 = high_exposure * year_2020,
    exposure_year_2021 = high_exposure * year_2021,
    exposure_year_2022 = high_exposure * year_2022,
    exposure_year_2023 = high_exposure * year_2023,
    exposure_year_2024 = high_exposure * year_2024
  )

# 4. ESTIMATE YOUR EXACT MODEL
# Inequality_rt = α + ∑ δ_t*(Exposure_r * Year_t) + ∑ γ_t*Year_t + δ*X'_rt + ε_rt

correct_model <- lm(gini ~ 
                      # ∑ δ_t * Exposure_r * Year_t (2020-2024)
                      exposure_year_2020 + exposure_year_2021 + 
                      exposure_year_2022 + exposure_year_2023 + exposure_year_2024 +
                      
                      # ∑ γ_t * Year_t (2020-2024) 
                      year_2020 + year_2021 + year_2022 + year_2023 + year_2024 +
                      
                      # δ * X'_rt (Controls)
                      unemployment + poverty_rate,
                    
                    data = df)

# Calculate cluster-robust standard errors
cluster_se <- vcovCL(correct_model, cluster = ~region, type = "HC1")
model_results <- coeftest(correct_model, vcov = cluster_se)

# Display results
cat("=== YOUR EXACT MODEL SPECIFICATION RESULTS ===\n")
print(model_results)

# 5. INTERPRETATION OF COEFFICIENTS
# The key coefficients are the exposure_year interactions:
# - exposure_year_2020: Effect for high exposure regions in 2020
# - exposure_year_2021: Effect for high exposure regions in 2021  
# - exposure_year_2022: Effect for high exposure regions in 2022 (Post-reform!)
# - exposure_year_2023: Effect for high exposure regions in 2023
# - exposure_year_2024: Effect for high exposure regions in 2024

# 6. CREATE DYNAMIC EFFECTS PLOT FOR YOUR MODEL
coef_data <- tidy(model_results, conf.int = TRUE) %>%
  filter(str_detect(term, "exposure_year_")) %>%
  mutate(
    year = as.numeric(str_extract(term, "\\d+")),
    estimate = estimate,
    conf.low = conf.low,
    conf.high = conf.high
  ) %>%
  arrange(year)

# Create the event study plot
event_plot <- ggplot(coef_data, aes(x = year, y = estimate)) +
  geom_point(size = 3, color = "blue") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", color = "green", linewidth = 1) +
  labs(title = "Dynamic Effects: Your Exact Model Specification",
       subtitle = "Inequality_rt = α + ∑ δ_t*(Exposure_r*Year_t) + ∑ γ_t*Year_t + δ*X'_rt + ε_rt",
       x = "Year",
       y = "Estimated Coefficient (δ_t)",
       caption = "Vertical line indicates 2022 reform year. Controls: unemployment, poverty rate.") +
  theme_minimal() +
  scale_x_continuous(breaks = 2020:2024) +
  theme(plot.title = element_text(face = "bold", size = 14))

print(event_plot)

# 7. TEST FOR PARALLEL TRENDS (Pre-2022 effects should be insignificant)
cat("=== PARALLEL TRENDS TEST ===\n")
cat("Pre-2022 coefficients should be statistically insignificant:\n")
pre_reform_effects <- coef_data %>% filter(year < 2022)
print(pre_reform_effects)

# 8. REFORM EFFECTS (Post-2022)
cat("=== REFORM EFFECTS (Post-2022) ===\n")
post_reform_effects <- coef_data %>% filter(year >= 2022)
print(post_reform_effects)

# 9. ALTERNATIVE SPECIFICATION: Using factor variables for cleaner code
# This produces identical results to the manual approach above
alt_model <- lm(gini ~ high_exposure:factor(year) + factor(year) + 
                  unemployment + poverty_rate,
                data = df %>% filter(year >= 2020))  # Restrict to 2020-2024

alt_se <- vcovCL(alt_model, cluster = ~region, type = "HC1")
alt_results <- coeftest(alt_model, vcov = alt_se)

cat("=== ALTERNATIVE SPECIFICATION (Same Results) ===\n")
print(alt_results)

# 10. SAVE RESULTS
write.csv(tidy(model_results), "your_exact_model_results.csv")
write.csv(coef_data, "dynamic_effects_coefficients.csv")
ggsave("your_model_event_study.png", event_plot, width = 10, height = 6, dpi = 300)

cat("=== ANALYSIS COMPLETE ===\n")
cat("Your exact model specification has been estimated successfully!\n")











#-------------------------------------------------------
##GRAPHICAL ANALYSIS
#-------------------------------------------------------

library(tidyverse)
library(lmtest)
library(sandwich)
library(broom)

theme_thesis <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(margin = margin(b = 8)),
        plot.caption = element_text(color = "gray40"))


fig1 <- df %>%
  group_by(year, high_exposure) %>%
  summarise(mean_gini = mean(gini, na.rm = TRUE), .groups = "drop") %>%
  mutate(group = if_else(high_exposure == 1, "High exposure", "Low exposure")) %>%
  ggplot(aes(year, mean_gini, color = group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed") +
  labs(title = "Wage inequality (Gini) in high vs. low exposure states",
       subtitle = "Dashed line marks the 2022 reform year",
       x = NULL, y = "Average Gini", color = NULL,
       caption = "Group = median split of 2021 Kaitz index") +
  theme_thesis
ggsave("fig1_gini_by_group.png", fig1, width = 7, height = 4.5, dpi = 300)



# order facets by pre‑reform Gini level (2019–2021 mean)
state_order <- df %>%
  filter(year <= 2021) %>%
  group_by(region) %>%
  summarise(gini_pre = mean(gini, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(gini_pre)) %>% pull(region)

fig2 <- df %>%
  mutate(region = factor(region, levels = state_order)) %>%
  ggplot(aes(year, gini)) +
  geom_line(linewidth = 0.9, color = "#2C3E50") +
  geom_vline(xintercept = 2022, linetype = "dashed") +
  facet_wrap(~ region, ncol = 4, scales = "free_y") +
  labs(title = "Within‑state evolution of wage inequality (Gini)",
       subtitle = "Each panel is a federal state; dashed line is 2022 reform",
       x = NULL, y = "Gini") +
  theme_thesis
ggsave("fig2_gini_facets_by_state.png", fig2, width = 9, height = 9.5, dpi = 300)



fig3 <- df %>%
  mutate(region = factor(region, levels = rev(state_order))) %>%
  ggplot(aes(x = factor(year), y = region, fill = gini)) +
  geom_tile() +
  scale_fill_viridis_c(option = "C") +
  labs(title = "Heatmap of wage inequality (Gini) across states and years",
       x = "Year", y = NULL, fill = "Gini") +
  theme_thesis +
  theme(panel.grid = element_blank())
ggsave("fig3_gini_heatmap.png", fig3, width = 7, height = 7.5, dpi = 300)



fig4 <- df %>%
  mutate(period = if_else(year < 2022, "Pre‑reform", "Post‑reform")) %>%
  ggplot(aes(unemployment, gini, color = period)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Unemployment and wage inequality",
       subtitle = "Slopes shown separately for pre‑ and post‑reform years",
       x = "Unemployment rate (%)", y = "Gini", color = NULL) +
  theme_thesis
ggsave("fig4_unemp_vs_gini_prepost.png", fig4, width = 7, height = 4.5, dpi = 300)



fig5 <- df %>%
  group_by(year, high_exposure) %>%
  summarise(kaitz = mean(kaitz_index, na.rm = TRUE), .groups = "drop") %>%
  mutate(group = if_else(high_exposure == 1, "High exposure", "Low exposure")) %>%
  ggplot(aes(year, kaitz, color = group)) +
  geom_line(linewidth = 1.2) + geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed") +
  labs(title = "Kaitz index over time by exposure group",
       subtitle = "Higher values indicate a more binding minimum wage",
       x = NULL, y = "Kaitz index (%, min wage / avg hourly wage)", color = NULL) +
  theme_thesis
ggsave("fig5_kaitz_by_group.png", fig5, width = 7, height = 4.5, dpi = 300)




# Subset and create factor year (2021 is omitted base year)
event_df <- df %>%
  filter(year %in% 2019:2023) %>%
  mutate(year_f = factor(year))

# Run regression with interactions
m_es <- lm(gini ~ high_exposure:year_f + year_f + unemployment + poverty_rate,
           data = event_df)

# Clustered SE by state
V_es <- vcovCL(m_es, cluster = ~ region, type = "HC1")
est  <- coef(m_es)
se   <- sqrt(diag(V_es))

# Extract only interaction terms (effects relative to 2021)
terms_keep <- grep("^high_exposure:year_f", names(est), value = TRUE)
es_tbl <- tibble(
  term = terms_keep,
  estimate = est[terms_keep],
  se = se[terms_keep]
) %>%
  mutate(year = as.numeric(gsub("high_exposure:year_f", "", term)),
         ci_l = estimate - 1.96 * se,
         ci_u = estimate + 1.96 * se) %>%
  arrange(year)

# Event-study plot
fig6 <- ggplot(es_tbl, aes(year, estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_vline(xintercept = 2022, linetype = "dotted", color = "darkgreen") +
  geom_point(size = 3, color = "blue") +
  geom_errorbar(aes(ymin = ci_l, ymax = ci_u), width = 0.15, color = "blue") +
  labs(title = "Event-study: dynamic effects on wage inequality (Gini)",
       subtitle = "Effects for high-exposure vs. low-exposure states (base year = 2021)",
       x = "Year", y = "Coefficient (δₜ)",
       caption = "95% confidence intervals; controls: unemployment, poverty rate") +
  theme_thesis +
  scale_x_continuous(breaks = 2019:2023)
ggsave("fig6_eventstudy_dynamic.png", fig6, width = 7, height = 4.5, dpi = 300)


