# Load required packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(ggpubr)
library(scales)
library(viridis)
library(readxl)

# Load and clean data
file_path <- "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Wage Inequlaity Panel Data.xlsx"
Minwage.dat <- read_excel(file_path)

# Clean column names
colnames(Minwage.dat) <- c("region", "year", "gini", "mean_wage",
                           "hours_worked", "avg_hourly_wage", "unemployment", 
                           "wage_gap", "poverty_rate")

# Convert to proper numeric formats
Minwage.dat <- Minwage.dat %>%
  mutate(across(c(gini, mean_wage, hours_worked, avg_hourly_wage, 
                  unemployment, wage_gap, poverty_rate), as.numeric))

# Create treatment variable for visualization (based on 2020 wages)
median_wage_2020 <- median(Minwage.dat$avg_hourly_wage[Minwage.dat$year == 2020], na.rm = TRUE)
Minwage.dat <- Minwage.dat %>%
  group_by(region) %>%
  mutate(treated = ifelse(avg_hourly_wage[year == 2020] < median_wage_2020, "Treated", "Control")) %>%
  ungroup()

# Create plot directory
plot_dir <- "C:/Users/aslia/OneDrive/Masaüstü/Wage Inequality/Plots/Preest"
if (!dir.exists(plot_dir)) dir.create(plot_dir, recursive = TRUE)

# Custom academic theme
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

# 1. BASIC RELATIONSHIP PLOTS
# ---------------------------

# 1.1 Gini vs Average Hourly Wage
g1 <- ggplot(Minwage.dat, aes(x = avg_hourly_wage, y = gini, color = treated)) +
  geom_point(alpha = 0.7, size = 3) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  stat_cor(aes(label = ..r.label..), method = "pearson", label.x.npc = 0.5) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Gini Coefficient vs. Average Hourly Wage",
    x = "Average Hourly Wage (€)",
    y = "Gini Coefficient",
    color = "Treatment Group"
  ) +
  theme_academic()

# 1.2 Gini vs Unemployment
g2 <- ggplot(Minwage.dat, aes(x = unemployment, y = gini, color = treated)) +
  geom_point(alpha = 0.7, size = 3) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  stat_cor(aes(label = ..r.label..), method = "pearson", label.x.npc = 0.5) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Gini Coefficient vs. Unemployment Rate",
    x = "Unemployment Rate (%)",
    y = "Gini Coefficient",
    color = "Treatment Group"
  ) +
  theme_academic()

# 1.3 Gini vs Poverty Rate
g3 <- ggplot(Minwage.dat, aes(x = poverty_rate, y = gini, color = treated)) +
  geom_point(alpha = 0.7, size = 3) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  stat_cor(aes(label = ..r.label..), method = "pearson", label.x.npc = 0.5) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Gini Coefficient vs. Poverty Rate",
    x = "Poverty Rate (%)",
    y = "Gini Coefficient",
    color = "Treatment Group"
  ) +
  theme_academic()

# Combine relationship plots
relationship_plots <- (g1 | g2 | g3) +
  plot_annotation(title = "Bivariate Relationships with Gini Coefficient",
                  theme = theme(plot.title = element_text(size = 16, face = "bold")))

ggsave(file.path(plot_dir, "relationship_plots.pdf"), relationship_plots, width = 16, height = 6)

# 2. TEMPORAL TRENDS ANALYSIS
# ---------------------------

# 2.1 Gini Coefficient Trends
gini_trend <- ggplot(Minwage.dat, aes(x = year, y = gini, color = treated, group = region)) +
  geom_line(alpha = 0.7) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "red", size = 1) +
  stat_summary(aes(group = treated), fun = mean, geom = "line", size = 2) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Gini Coefficient Trends by Treatment Group",
    subtitle = "Thick lines show group means, dashed line indicates 2022 reform",
    x = "Year", y = "Gini Coefficient", color = "Treatment Group"
  ) +
  theme_academic()

# 2.2 Average Hourly Wage Trends
wage_trend <- ggplot(Minwage.dat, aes(x = year, y = avg_hourly_wage, color = treated, group = region)) +
  geom_line(alpha = 0.7) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2022, linetype = "dashed", color = "red", size = 1) +
  stat_summary(aes(group = treated), fun = mean, geom = "line", size = 2) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Average Hourly Wage Trends by Treatment Group",
    x = "Year", y = "Average Hourly Wage (€)", color = "Treatment Group"
  ) +
  theme_academic()

# Combine trend plots
trend_plots <- (gini_trend | wage_trend) +
  plot_annotation(title = "Temporal Trends by Treatment Group",
                  theme = theme(plot.title = element_text(size = 16, face = "bold")))

ggsave(file.path(plot_dir, "trend_plots.pdf"), trend_plots, width = 14, height = 6)

# 3. REGIONAL ANALYSIS
# --------------------

# 3.1 Regional Ranking (2022 - Reform Year)
reform_2022 <- Minwage.dat %>% filter(year == 2022)

regional_ranking <- reform_2022 %>%
  arrange(avg_hourly_wage) %>%
  mutate(region = factor(region, levels = region)) %>%
  ggplot(aes(x = region, y = avg_hourly_wage, fill = treated)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Regional Ranking by Average Hourly Wage (2022)",
    subtitle = "Ordered from lowest to highest wage",
    x = "Federal State", y = "Average Hourly Wage (€)", fill = "Treatment Group"
  ) +
  theme_academic() +
  theme(axis.text.y = element_text(size = 10))

# 3.2 Regional Comparison Matrix
regional_matrix <- reform_2022 %>%
  select(region, gini, avg_hourly_wage, unemployment, poverty_rate, treated) %>%
  pivot_longer(cols = c(gini, avg_hourly_wage, unemployment, poverty_rate),
               names_to = "indicator", values_to = "value") %>%
  ggplot(aes(x = region, y = value, fill = treated)) +
  geom_col() +
  facet_wrap(~ indicator, scales = "free_y", ncol = 2,
             labeller = labeller(indicator = c(
               gini = "Gini Coefficient",
               avg_hourly_wage = "Avg Hourly Wage (€)",
               unemployment = "Unemployment (%)",
               poverty_rate = "Poverty Rate (%)"
             ))) +
  scale_fill_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Regional Comparison of Key Indicators (2022)",
    x = "Federal State", y = "Value", fill = "Treatment Group"
  ) +
  theme_academic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "regional_ranking.pdf"), regional_ranking, width = 10, height = 8)
ggsave(file.path(plot_dir, "regional_matrix.pdf"), regional_matrix, width = 12, height = 10)

# 4. CORRELATION ANALYSIS
# -----------------------
# Install and load ggcorrplot if not already installed
if (!require(ggcorrplot)) {
  install.packages("ggcorrplot")
  library(ggcorrplot)
}

# 4.1 Correlation Heatmap
correlation_data <- Minwage.dat %>%
  select(gini, avg_hourly_wage, unemployment, wage_gap, poverty_rate) %>%
  cor(use = "complete.obs")

correlation_plot <- ggcorrplot(correlation_data,
                               method = "circle",
                               colors = c("#6D9EC1", "white", "#E46726"),
                               title = "Correlation Matrix: Key Economic Indicators") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# Save the correlation plot
ggsave(file.path(plot_dir, "correlation_heatmap.pdf"), correlation_plot, width = 8, height = 6)


# Alternative correlation heatmap using ggplot2
correlation_data <- Minwage.dat %>%
  select(gini, avg_hourly_wage, unemployment, wage_gap, poverty_rate) %>%
  cor(use = "complete.obs")

# Convert to long format for ggplot
correlation_long <- as.data.frame(correlation_data) %>%
  tibble::rownames_to_column("var1") %>%
  pivot_longer(cols = -var1, names_to = "var2", values_to = "correlation")

# Create heatmap
correlation_plot <- ggplot(correlation_long, aes(x = var1, y = var2, fill = correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(correlation, 2)), color = "black", size = 4) +
  scale_fill_gradient2(low = "#6D9EC1", high = "#E46726", mid = "white", 
                       midpoint = 0, limit = c(-1,1), space = "Lab",
                       name = "Correlation") +
  labs(title = "Correlation Matrix: Key Economic Indicators",
       x = "", y = "") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5, face = "bold"))

# Save the correlation plot
ggsave(file.path(plot_dir, "correlation_heatmap1.pdf"), correlation_plot, width = 8, height = 6)

# 4.2 Scatterplot Matrix
# Create scatterplot matrix

install.packages("GGally")
library(GGally)
scatter_matrix <- GGally::ggpairs(
  Minwage.dat %>% select(gini, avg_hourly_wage, unemployment, poverty_rate, treated),
  mapping = aes(color = treated, alpha = 0.7),
  columns = 1:4,
  upper = list(continuous = wrap("cor", size = 3)),
  lower = list(continuous = wrap("points", alpha = 0.7, size = 1))
) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  scale_fill_manual(values = c("#357BA2", "#E64B35")) +
  theme(legend.position = "bottom")

# Save scatterplot matrix
ggsave(file.path(plot_dir, "scatterplot_matrix.pdf"), scatter_matrix, width = 12, height = 10)

# 5. PRE-POST REFORM ANALYSIS
# ---------------------------

pre_post_data <- Minwage.dat %>%
  mutate(period = ifelse(year < 2022, "Pre-Reform (2018-2021)", "Post-Reform (2022-2023)")) %>%
  group_by(treated, period) %>%
  summarise(
    avg_gini = mean(gini, na.rm = TRUE),
    avg_wage = mean(avg_hourly_wage, na.rm = TRUE),
    avg_unemp = mean(unemployment, na.rm = TRUE),
    avg_poverty = mean(poverty_rate, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  pivot_longer(cols = c(avg_gini, avg_wage, avg_unemp, avg_poverty),
               names_to = "indicator", values_to = "value")

pre_post_plot <- ggplot(pre_post_data, aes(x = period, y = value, fill = treated)) +
  geom_col(position = "dodge") +
  facet_wrap(~ indicator, scales = "free_y",
             labeller = labeller(indicator = c(
               avg_gini = "Gini Coefficient",
               avg_wage = "Avg Hourly Wage (€)",
               avg_unemp = "Unemployment (%)",
               avg_poverty = "Poverty Rate (%)"
             ))) +
  scale_fill_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Pre-Post Reform Comparison by Treatment Group",
    x = "Period", y = "Average Value", fill = "Treatment Group"
  ) +
  theme_academic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "pre_post_analysis.pdf"), pre_post_plot, width = 12, height = 8)

# 6. SUMMARY STATISTICS
# ---------------------

# Create summary statistics table
summary_stats <- Minwage.dat %>%
  group_by(treated) %>%
  summarise(
    Observations = n(),
    Mean_Gini = mean(gini, na.rm = TRUE),
    SD_Gini = sd(gini, na.rm = TRUE),
    Mean_Wage = mean(avg_hourly_wage, na.rm = TRUE),
    SD_Wage = sd(avg_hourly_wage, na.rm = TRUE),
    Mean_Unemp = mean(unemployment, na.rm = TRUE),
    SD_Unemp = sd(unemployment, na.rm = TRUE),
    Mean_Poverty = mean(poverty_rate, na.rm = TRUE),
    SD_Poverty = sd(poverty_rate, na.rm = TRUE)
  )

write.csv(summary_stats, file.path(plot_dir, "summary_statistics.csv"), row.names = FALSE)

# Create visualization of summary statistics
summary_plot <- summary_stats %>%
  select(treated, starts_with("Mean")) %>%
  pivot_longer(cols = -treated, names_to = "indicator", values_to = "mean_value") %>%
  mutate(indicator = gsub("Mean_", "", indicator)) %>%
  ggplot(aes(x = indicator, y = mean_value, fill = treated)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Summary Statistics by Treatment Group",
    x = "Indicator", y = "Mean Value", fill = "Treatment Group"
  ) +
  theme_academic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "summary_plot.pdf"), summary_plot, width = 10, height = 6)

# 7. PARALLEL TRENDS CHECK
# ------------------------

parallel_trends <- Minwage.dat %>%
  group_by(year, treated) %>%
  summarise(mean_gini = mean(gini, na.rm = TRUE),
            se = sd(gini, na.rm = TRUE) / sqrt(n()),
            .groups = 'drop') %>%
  ggplot(aes(x = year, y = mean_gini, color = treated, group = treated)) +
  geom_line(size = 1.5) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_gini - 1.96*se, ymax = mean_gini + 1.96*se), width = 0.2) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", color = "red", size = 1) +
  scale_color_manual(values = c("#357BA2", "#E64B35")) +
  labs(
    title = "Parallel Trends Check: Gini Coefficient",
    subtitle = "Dashed line indicates 2022 reform implementation",
    x = "Year", y = "Mean Gini Coefficient", color = "Treatment Group"
  ) +
  theme_academic()

ggsave(file.path(plot_dir, "parallel_trends.pdf"), parallel_trends, width = 10, height = 6)


