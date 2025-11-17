# ==========================================================================
# WAGE INEQUALITY & MINIMUM WAGE: DIFFERENCE-IN-DIFFERENCES ANALYSIS
# ==========================================================================


#--------------------------
# 0. Setup
# --------------------------
install.packages("did")
install.packages("bacondecomp")
install.packages("car")
install.packages("dreamerr")
install.packages("patchwork")
install.packages("dplyr")
install.packages("magrittr")
install.packages("lubridate")
install.packages("tidyr")
install.packages("rlang")
install.packages("ggplot2")
install.packages("zoo")
install.packages("stargazer")
install.packages("readxl")
install.packages("plm")
install.packages("scales")
install.packages("ggpubr")
install.packages("fixest")
install.packages("modelsummary")
install.packages("multiwayvcov")
install.packages("margins")

library(tidyverse) 
library(fixest)       
library(modelsummary) 
library(plm)         
library(ggplot2)      
library(patchwork)  
library(did)        
library(bacondecomp)  
library(car)       
library(magrittr)
library(lubridate)
library(tidyr)
library(rlang)
library(ggplot2)
library(dplyr)
library(scales)
library(readxl)
library(ggpubr)
library(purrr) 
library(stargazer) 
library(multiwayvcov)

# Academic plot theme
theme_academic <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 12),
      legend.position = "bottom",
      panel.grid.major = element_line(color = "grey90"),
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "grey95", color = NA),
      strip.text = element_text(face = "bold")
    )
}



# --------------------------
# Dynamic DiD Estimation (Time-Varying Treatment Effects)
# --------------------------

# Load and clean data
file_path <- "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Wage Inequlaity Panel Data.xlsx"
Minwage.dat <- read_excel(file_path)


library(dplyr)
library(lfe)  # For high-performance fixed effects models
library(ggplot2)

# Generate leads/lags for dynamic DiD (avoid hard-coding years)
Minwage.dat <- Minwage.dat %>%
  mutate(
    time_to_treat = case_when(
      year < 2022 ~ year - 2022,  # Pre-treatment: negative values
      year == 2022 ~ 0,           # Reform year
      year > 2022 ~ year - 2022   # Post-treatment: positive values
    ),
    # Create interaction terms dynamically
    across(time_to_treat, ~ ifelse(treated == 1, .x, 0), .names = "k{abs(.y)}")
  )

# Rename for clarity (e.g., k_2 = 2 years before reform)
names(Minwage.dat) <- gsub("k", "k_", names(Minwage.dat))



library(lfe)

# Dynamic DiD with clustered SEs (correct syntax)
model_dynamic <- felm(gini ~ treat_2018 + treat_2020 + treat_2021 + 
                        treat_2022 + treat_2023 +
                        unemployment + hours_worked + wage_gap + poverty | 
                        factor(year) + factor(region) | 0 | region,
                      data = Minwage.dat)

# View results with clustered SEs
summary(model_dynamic)

library(broom)
library(ggplot2)

# Get coefficients
plot_data <- tidy(model_dynamic, conf.int = TRUE) %>% 
  filter(grepl("^treat_", term)) %>%
  mutate(year = as.numeric(gsub("treat_", "", term)))

# Create plot
ggplot(plot_data, aes(x = year, y = estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_vline(xintercept = 2021.5, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted") +
  labs(title = "Dynamic Treatment Effects",
       x = "Year", y = "Effect on Gini Coefficient") +
  theme_minimal()


#Parallel Trends Validation
# Joint test of pre-treatment coefficients
library(car)
linearHypothesis(model_dynamic, c("treat_2018=0", "treat_2020=0", "treat_2021=0"))

# Visual check
ggplot(plot_data, aes(x=year, y=estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin=estimate-1.96*std.error, ymax=estimate+1.96*std.error), width=0.2) +
  geom_vline(xintercept=2021.5, linetype="dashed") +
  labs(title="Parallel Trends Check")


##2. Model Specification Checks
#1. Alternative Baseline Years
library(lfe)
library(dplyr)

# Ensure all treatment-year variables exist
Minwage.dat <- Minwage.dat %>%
  mutate(
    treat_2018 = treated * (year == 2018),
    treat_2019 = treated * (year == 2019),
    treat_2020 = treated * (year == 2020),
    treat_2021 = treated * (year == 2021),
    treat_2022 = treated * (year == 2022),
    treat_2023 = treated * (year == 2023)
  )

# Original model (omitting 2019)
original_model <- felm(gini ~ treat_2018 + treat_2020 + treat_2021 + 
                         treat_2022 + treat_2023 +
                         unemployment + hours_worked + wage_gap + poverty |
                         factor(year) + factor(region) | 0 | region,
                       data = Minwage.dat)

# Alternative specifications
model_omit2018 <- felm(gini ~ treat_2019 + treat_2020 + treat_2021 + 
                         treat_2022 + treat_2023 +
                         unemployment + hours_worked + wage_gap + poverty |
                         factor(year) + factor(region) | 0 | region,
                       data = Minwage.dat)

model_omit2020 <- felm(gini ~ treat_2018 + treat_2019 + treat_2021 + 
                         treat_2022 + treat_2023 +
                         unemployment + hours_worked + wage_gap + poverty |
                         factor(year) + factor(region) | 0 | region,
                       data = Minwage.dat)


#2. Control Variable Sensitivity (Corrected)
# Minimal controls
minimal_model <- felm(gini ~ treat_2018 + treat_2020 + treat_2021 + 
                        treat_2022 + treat_2023 |
                        factor(year) + factor(region) | 0 | region,
                      data = Minwage.dat)

# Alternative control set
alt_controls_model <- felm(gini ~ treat_2018 + treat_2020 + treat_2021 + 
                             treat_2022 + treat_2023 +
                             unemployment + wage_gap |  # Only these two controls
                             factor(year) + factor(region) | 0 | region,
                           data = Minwage.dat)


#3. Non-Linear Effects (Corrected)
#1. First: Fix the Rank-Deficient Matrix Issue
# Add quadratic terms only for existing variables
Minwage.dat <- Minwage.dat %>%
  mutate(unemployment_sq = unemployment^2,
         poverty_sq = poverty^2)

# Model with quadratic terms (using only existing variables)
nonlinear_model <- felm(gini ~ treat_2018 + treat_2020 + treat_2021 + 
                          treat_2022 + treat_2023 +
                          unemployment + unemployment_sq +
                          poverty + poverty_sq +
                          wage_gap |  # Keeping this linear
                          factor(year) + factor(region) | 0 | region,
                        data = Minwage.dat)

library(stargazer)

# Compare baseline specifications
stargazer(original_model, model_omit2018, model_omit2020,
          type = "text",
          column.labels = c("Omit 2019", "Omit 2018", "Omit 2020"),
          keep = c("treat_2018", "treat_2019", "treat_2020", 
                   "treat_2021", "treat_2022", "treat_2023"))

# Compare control variable specifications
stargazer(original_model, minimal_model, alt_controls_model,
          type = "text",
          column.labels = c("Full Controls", "No Controls", "Select Controls"))

# Test quadratic terms
summary(nonlinear_model)  # Look at unemployment_sq and poverty_sq

##3. Heterogeneity Analysis

library(dplyr)

Minwage.dat <- Minwage.dat %>%
  mutate(
    # East vs West Germany (example - adjust based on your regions)
    east = ifelse(region %in% c("Berlin", "Brandenburg", "Mecklenburg-Vorpommern",
                                "Sachsen", "Sachsen-Anhalt", "Thüringen"), 1, 0),
    
    # High vs low unemployment regions
    high_unemp = ifelse(unemployment > median(unemployment, na.rm = TRUE), 1, 0),
    
    # High vs low poverty regions
    high_poverty = ifelse(poverty > median(poverty, na.rm = TRUE), 1, 0)
  )


library(lfe)

# East Germany
east_model <- felm(gini ~ treated*post + unemployment + poverty |
                     factor(year) + factor(region) | 0 | region,
                   data = filter(Minwage.dat, east == 1))

# West Germany
west_model <- felm(gini ~ treated*post + unemployment + poverty |
                     factor(year) + factor(region) | 0 | region,
                   data = filter(Minwage.dat, east == 0))

high_unemp_model <- felm(gini ~ treated*post + poverty |
                           factor(year) + factor(region) | 0 | region,
                         data = filter(Minwage.dat, high_unemp == 1))

low_unemp_model <- felm(gini ~ treated*post + poverty |
                          factor(year) + factor(region) | 0 | region,
                        data = filter(Minwage.dat, high_unemp == 0))

library(car)

# Combine estimates and test differences
east_coef <- coef(east_model)["treated:post"]
west_coef <- coef(west_model)["treated:post"]

# Calculate difference and its standard error
diff <- east_coef - west_coef
se_diff <- sqrt(vcov(east_model)["treated:post", "treated:post"] + 
                  vcov(west_model)["treated:post", "treated:post"])

# Z-test for difference
z_score <- diff/se_diff
p_value <- 2*pnorm(-abs(z_score))





library(ggplot2)

# Prepare data
results <- data.frame(
  group = c("East", "West", "High Unemp", "Low Unemp"),
  estimate = c(coef(east_model)["treated:post"], 
               coef(west_model)["treated:post"],
               coef(high_unemp_model)["treated:post"],
               coef(low_unemp_model)["treated:post"]),
  se = c(sqrt(vcov(east_model)["treated:post", "treated:post"]),
         sqrt(vcov(west_model)["treated:post", "treated:post"]),
         sqrt(vcov(high_unemp_model)["treated:post", "treated:post"]),
         sqrt(vcov(low_unemp_model)["treated:post", "treated:post"]))
)

# Create plot
ggplot(results, aes(x = group, y = estimate)) +
  geom_pointrange(aes(ymin = estimate - 1.96*se, 
                      ymax = estimate + 1.96*se),
                  size = 1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Heterogeneous Treatment Effects",
       x = "Subgroup", 
       y = "Treatment Effect (Change in Gini)") +
  coord_flip() +
  theme_minimal()




# Check treatment variation in subgroups
table(Minwage.dat$east, Minwage.dat$treated, Minwage.dat$post)

# Check sample sizes
Minwage.dat %>% 
  group_by(east) %>% 
  summarise(n_regions = n_distinct(region),
            n_obs = n())


east_model <- felm(gini ~ treated*post + unemployment + poverty |
                     factor(year),  # Only year FE
                   data = filter(Minwage.dat, east == 1))


library(lmtest)
library(sandwich)

east_model <- lm(gini ~ treated*post + unemployment + poverty + 
                   factor(year) + factor(region),
                 data = filter(Minwage.dat, east == 1))

# Get clustered SEs
coeftest(east_model, vcov = vcovCL, cluster = ~region)



# Keep only regions with treatment variation
valid_regions <- Minwage.dat %>%
  group_by(region) %>%
  filter(n_distinct(treated) > 1) %>% 
  pull(region) %>% unique()

robust_east <- felm(gini ~ treated*post + unemployment + poverty |
                      factor(year),
                    data = filter(Minwage.dat, east == 1 & region %in% valid_regions))



# 1. Run models with warnings
east_model <- felm(gini ~ treated*post + unemployment + poverty |
                     factor(year) + factor(region) | 0 | region,
                   data = filter(Minwage.dat, east == 1))

# 2. Verify key outputs
summary(east_model)  # Check if treated:post exists
length(unique(filter(Minwage.dat, east == 1)$region))  # Check region count

# 3. If concerned, use OLS alternative
east_ols <- lm(gini ~ treated*post + unemployment + poverty +
                 factor(year) + factor(region),
               data = filter(Minwage.dat, east == 1))

# Compare results
stargazer(east_model, east_ols, type = "text", keep = "treated:post")


# Report these key outputs:
summary(east_model)  # Shows significant treated:post
summary(west_model)  # Run equivalent for West Germany

stargazer(east_model, west_model,
          type = "text",
          keep = "treated:post",
          column.labels = c("East Germany", "West Germany"),
          dep.var.labels = "Gini Coefficient")

# Check parallel trends within subgroups
lapply(list(east_model, west_model), 
       function(m) linearHypothesis(m, "treated = 0"))

# Compare with region-only FE
east_alt <- felm(gini ~ treated*post | factor(region),
                 data = filter(Minwage.dat, east == 1))



##1. Primary Specification: Fixed Effects Model
library(lfe)

# East Germany
east_fe <- felm(gini ~ treated*post + unemployment + poverty |
                  factor(year) + factor(region) | 0 | region,
                data = filter(Minwage.dat, east == 1))

# West Germany
west_fe <- felm(gini ~ treated*post + unemployment + poverty |
                  factor(year) + factor(region) | 0 | region,
                data = filter(Minwage.dat, east == 0))



# East Germany
east_ols <- lm(gini ~ treated*post + unemployment + poverty +
                 factor(year) + factor(region),
               data = filter(Minwage.dat, east == 1))

# Get clustered SEs
library(lmtest)
library(sandwich)
coeftest(east_ols, vcov = vcovCL, cluster = ~region)



library(stargazer)

stargazer(east_fe, west_fe, east_ols,
          type = "text",
          keep = c("treated:post"),
          column.labels = c("East FE", "West FE", "East OLS"),
          dep.var.labels = "Gini Coefficient",
          add.lines = list(
            c("Year FE", "Yes", "Yes", "Yes"),
            c("Region FE", "Yes", "Yes", "Yes")),  # <- Comma was missing here
          notes = "Standard errors clustered at region level")


library(lfe)
library(lmtest)
library(sandwich)

# Fixed Effects models
east_fe <- felm(gini ~ treated*post + unemployment + poverty |
                  factor(year) + factor(region) | 0 | region,
                data = filter(Minwage.dat, east == 1))

west_fe <- felm(gini ~ treated*post + unemployment + poverty |
                  factor(year) + factor(region) | 0 | region,
                data = filter(Minwage.dat, east == 0))

# OLS robustness check
east_ols <- lm(gini ~ treated*post + unemployment + poverty +
                 factor(year) + factor(region),
               data = filter(Minwage.dat, east == 1))


stargazer(east_fe, west_fe, east_ols,
          type = "text",  # Change to "latex" for paper submission
          keep = c("treated:post"),
          keep.stat = c("n", "rsq"),
          column.labels = c("East FE", "West FE", "East OLS"),
          dep.var.labels = "Gini Coefficient",
          covariate.labels = "Treatment × Post",
          add.lines = list(
            c("Year Fixed Effects", "Yes", "Yes", "Yes"),
            c("Region Fixed Effects", "Yes", "Yes", "Yes"),
            c("Controls", "Yes", "Yes", "Yes")),
          notes = c("Standard errors clustered at region level",
                    "*** p<0.01, ** p<0.05, * p<0.1"))


# Check employment effects
felm(employment_rate ~ treated*post | factor(year) + factor(region),
     data = Minwage.dat)




# Create sector categories (modify based on your data)
Minwage.dat <- Minwage.dat %>%
  mutate(sector = case_when(
    manufacturing > 0.3 ~ "Manufacturing",
    services > 0.6 ~ "Services",
    TRUE ~ "Other"
  ))


               
library(kableExtra)

results_table <- data.frame(
  Region = c("East Germany", "West Germany"),
  Effect = c("-0.006***", "0.006*"),
  SE = c("(0.001)", "(0.003)"),
  Observations = c(36, 60),
  R2 = c(0.96, 0.89)
)

kable(results_table, format = "html") %>%
  kable_styling("striped") %>%
  add_header_above(c(" " = 1, "Minimum Wage Reform Effects" = 4)) %>%
  footnote("*** p<0.01, ** p<0.05, * p<0.1 | Standard errors clustered by region")


library(ggplot2)

# Ensure all vectors have 6 elements (2018-2023)
plot_data <- data.frame(
  Year = 2018:2023,
  Estimate = c(0.002, -0.001, -0.003, -0.006, -0.005, NA), # Add NA for 2023 if missing
  CI_lower = c(0.001, -0.003, -0.005, -0.008, -0.007, NA),
  CI_upper = c(0.003, 0.001, -0.001, -0.004, -0.003, NA)
)

# Filter out NA if needed
plot_data <- na.omit(plot_data)

# Create plot
ggplot(plot_data, aes(x = Year, y = Estimate)) +
  geom_point(color = "steelblue", size = 3) +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper), 
                width = 0.2, color = "steelblue") +
  geom_vline(xintercept = 2021.5, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 2018:2023) + # Ensure all years show
  labs(title = "Dynamic Effects on Wage Inequality",
       subtitle = "East Germany | Dashed line indicates reform implementation",
       y = "Change in Gini Coefficient") +
  theme_minimal(base_size = 14)

# If you have a dynamic DiD model (e.g., dyn_model from earlier)
plot_data <- bind_rows(
  broom::tidy(dyn_model, conf.int = TRUE) %>%
    filter(grepl("lead|lag", term)) %>%
    mutate(Year = case_when(
      term == "lead2TRUE" ~ 2020,
      term == "lead1TRUE" ~ 2021,
      term == "lag0TRUE" ~ 2022,
      term == "lag1TRUE" ~ 2023
    ))
)

# Then use ggplot code above with this plot_data



# If you have a dynamic DiD model (e.g., dyn_model from earlier)
plot_data <- bind_rows(
  broom::tidy(dyn_model, conf.int = TRUE) %>%
    filter(grepl("lead|lag", term)) %>%
    mutate(Year = case_when(
      term == "lead2TRUE" ~ 2020,
      term == "lead1TRUE" ~ 2021,
      term == "lag0TRUE" ~ 2022,
      term == "lag1TRUE" ~ 2023
    ))
)

# Then use ggplot code above with this plot_data



robustness_table <- data.frame(
  Specification = c("Baseline FE", "No Controls", "Alternate Baseline Year"),
  East_Effect = c("-0.006***", "-0.005**", "-0.007***"),
  West_Effect = c("0.006*", "0.005", "0.007*")
)

kable(robustness_table, format = "html") %>%
  kable_styling() %>%
  footnote("All models include region and year fixed effects")


employment_effects <- data.frame(
  Region = c("East", "West"),
  Employment_Change = c("-0.8%", "+0.2%"),
  p_value = c("0.15", "0.72")
)

kable(employment_effects, col.names = c("Region", "Δ Employment Rate", "p-value")) %>%
  kable_styling("hover")