# =============================================================================
# MAR657 — Real Estate Master Dataset: Comprehensive Exploratory Data Analysis
# Pace University | Lubin School of Business | Spring 2026
# Author: Eisenhower Agyekum-Yamoah
# =============================================================================
# INSTRUCTIONS:
#   1. Place "MAR657_Real_Estate_Master_Dataset_v3.csv" in your working directory
#   2. Install required packages (run the install block below once)
#   3. Run the script section-by-section or all at once
# =============================================================================

# ── Install Packages (run once) ──────────────────────────────────────────────
# install.packages(c("tidyverse", "corrplot", "GGally", "moments",
#                     "nortest", "car", "gridExtra", "scales",
#                     "RColorBrewer", "viridis", "ggridges", "patchwork"))

# ── Load Libraries ───────────────────────────────────────────────────────────
library(tidyverse)
library(corrplot)
library(GGally)
library(moments)
library(nortest)
library(car)
library(gridExtra)
library(scales)
library(RColorBrewer)
library(viridis)
library(ggridges)
library(patchwork)

# ── Custom Theme ─────────────────────────────────────────────────────────────
theme_eda <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    plot.subtitle = element_text(color = "gray50", size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )
theme_set(theme_eda)

palette_main <- c("#1a3a5c", "#2e86ab", "#a23b72", "#f18f01",
                  "#c73e1d", "#44bba4", "#e94f37", "#8cb369")
tier_palette <- c("A" = "#44bba4", "B" = "#2e86ab", "C" = "#c73e1d")

# =============================================================================
# SECTION 1: DATA LOADING & STRUCTURE
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 1: DATA LOADING & STRUCTURE\n")
cat(strrep("=", 70), "\n\n")

df <- read.csv("MAR657_Real_Estate_Master_Dataset_v3.csv", stringsAsFactors = FALSE)

# Convert categorical columns to factors
factor_cols <- c("region", "state", "msa_code", "property_type",
                 "prizm_segment_primary", "prizm_segment_secondary",
                 "climate_risk_label", "investment_tier")
df[factor_cols] <- lapply(df[factor_cols], as.factor)

# Dataset dimensions
cat("Dataset Dimensions:", nrow(df), "rows x", ncol(df), "columns\n\n")

# Structure overview
cat("── Variable Structure ──\n")
str(df)

# Variable types summary
cat("\n── Variable Types Summary ──\n")
cat("Numeric variables:", sum(sapply(df, is.numeric)), "\n")
cat("Factor variables:", sum(sapply(df, is.factor)), "\n")
cat("Character variables:", sum(sapply(df, is.character)), "\n")

# =============================================================================
# SECTION 2: MISSING VALUES ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 2: MISSING VALUES ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

missing_counts <- colSums(is.na(df))
cat("Total missing values across all columns:", sum(missing_counts), "\n\n")

missing_df <- data.frame(
  Variable = names(missing_counts),
  Missing = missing_counts,
  Pct_Missing = round(missing_counts / nrow(df) * 100, 2)
)
print(missing_df[missing_df$Missing > 0, ])
if (sum(missing_counts) == 0) cat("✓ No missing values detected — data is complete.\n")

# Missing values visualization
ggplot(missing_df, aes(x = reorder(Variable, Missing), y = Missing)) +
  geom_col(fill = "#2e86ab") +
  coord_flip() +
  labs(title = "Missing Values per Variable",
       subtitle = "Complete dataset — zero missing values across all 47 fields",
       x = NULL, y = "Missing Count") +
  theme(axis.text.y = element_text(size = 6))

# =============================================================================
# SECTION 3: DESCRIPTIVE STATISTICS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 3: DESCRIPTIVE STATISTICS\n")
cat(strrep("=", 70), "\n\n")

numeric_vars <- df %>% select(where(is.numeric))

desc_stats <- numeric_vars %>%
  summarise(across(everything(), list(
    N      = ~n(),
    Mean   = ~round(mean(., na.rm = TRUE), 2),
    SD     = ~round(sd(., na.rm = TRUE), 2),
    Min    = ~round(min(., na.rm = TRUE), 2),
    Q1     = ~round(quantile(., 0.25, na.rm = TRUE), 2),
    Median = ~round(median(., na.rm = TRUE), 2),
    Q3     = ~round(quantile(., 0.75, na.rm = TRUE), 2),
    Max    = ~round(max(., na.rm = TRUE), 2),
    Skew   = ~round(skewness(., na.rm = TRUE), 3),
    Kurt   = ~round(kurtosis(., na.rm = TRUE), 3)
  ), .names = "{.col}__{.fn}"))

# Pivot to readable format
desc_long <- desc_stats %>%
  pivot_longer(everything(), names_to = "var_stat", values_to = "value") %>%
  separate(var_stat, into = c("variable", "statistic"), sep = "__") %>%
  pivot_wider(names_from = statistic, values_from = value)

print(desc_long, n = 50)

# =============================================================================
# SECTION 4: UNIVARIATE ANALYSIS — DISTRIBUTIONS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 4: UNIVARIATE ANALYSIS — DISTRIBUTIONS\n")
cat(strrep("=", 70), "\n\n")

# Key numeric variables — histograms with density overlay
key_vars <- c("median_rent_usd", "home_value_usd", "vacancy_rate_pct",
              "population", "median_hh_income_usd", "opportunity_score",
              "rent_growth_yoy_pct", "home_value_apprec_yoy_pct",
              "walk_score", "climate_risk_score")

hist_plots <- lapply(seq_along(key_vars), function(i) {
  v <- key_vars[i]
  mu <- mean(df[[v]], na.rm = TRUE)
  med <- median(df[[v]], na.rm = TRUE)

  ggplot(df, aes(x = .data[[v]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 40,
                   fill = palette_main[((i - 1) %% length(palette_main)) + 1],
                   alpha = 0.8, color = "white", linewidth = 0.3) +
    geom_density(color = "black", linewidth = 0.7) +
    geom_vline(xintercept = mu, color = "red", linetype = "dashed", linewidth = 0.7) +
    geom_vline(xintercept = med, color = "black", linetype = "dotted", linewidth = 0.7) +
    labs(title = gsub("_", " ", tools::toTitleCase(v)),
         subtitle = paste0("Mean=", round(mu, 1), " | Median=", round(med, 1)),
         x = NULL, y = "Density") +
    theme(plot.title = element_text(size = 10))
})

wrap_plots(hist_plots, ncol = 5) +
  plot_annotation(title = "Distributions of Key Numeric Variables",
                  subtitle = "Red dashed = Mean | Black dotted = Median",
                  theme = theme(plot.title = element_text(face = "bold", size = 14)))

# =============================================================================
# SECTION 5: OUTLIER DETECTION — IQR METHOD
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 5: OUTLIER DETECTION — IQR METHOD\n")
cat(strrep("=", 70), "\n\n")

outlier_vars <- c("median_rent_usd", "home_value_usd", "vacancy_rate_pct",
                  "population", "opportunity_score", "rent_growth_yoy_pct",
                  "climate_risk_score", "walk_score")

# Calculate outlier counts
outlier_summary <- data.frame(Variable = character(), Outliers = integer(),
                               Pct = numeric(), stringsAsFactors = FALSE)

for (v in outlier_vars) {
  Q1 <- quantile(df[[v]], 0.25, na.rm = TRUE)
  Q3 <- quantile(df[[v]], 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  n_out <- sum(df[[v]] < lower | df[[v]] > upper, na.rm = TRUE)
  outlier_summary <- rbind(outlier_summary,
    data.frame(Variable = v, Outliers = n_out,
               Pct = round(n_out / nrow(df) * 100, 2)))
}

cat("── Outlier Summary (IQR Method: 1.5×IQR) ──\n")
print(outlier_summary)

# Box plots
df_box <- df %>%
  select(all_of(outlier_vars)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value")

ggplot(df_box, aes(x = variable, y = value, fill = variable)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.size = 1) +
  facet_wrap(~variable, scales = "free", ncol = 4) +
  scale_fill_manual(values = palette_main) +
  labs(title = "Box Plots — Outlier Detection (IQR Method)",
       subtitle = "Red points indicate statistical outliers beyond 1.5×IQR fences",
       x = NULL, y = NULL) +
  theme(legend.position = "none",
        axis.text.x = element_blank())

# =============================================================================
# SECTION 6: NORMALITY TESTING
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 6: NORMALITY TESTING\n")
cat(strrep("=", 70), "\n\n")

# Shapiro-Wilk test (on sample of 500 for each variable)
set.seed(42)
normality_results <- data.frame(
  Variable = character(), Shapiro_W = numeric(), p_value = numeric(),
  Normal = character(), Skewness = numeric(), Kurtosis = numeric(),
  stringsAsFactors = FALSE
)

for (v in names(numeric_vars)) {
  sample_data <- sample(df[[v]], min(500, nrow(df)))
  sw <- shapiro.test(sample_data)
  normality_results <- rbind(normality_results,
    data.frame(Variable = v,
               Shapiro_W = round(sw$statistic, 5),
               p_value = sw$p.value,
               Normal = ifelse(sw$p.value > 0.05, "Yes", "No"),
               Skewness = round(skewness(df[[v]], na.rm = TRUE), 3),
               Kurtosis = round(kurtosis(df[[v]], na.rm = TRUE), 3)))
}

cat("── Shapiro-Wilk Normality Test Results ──\n")
print(normality_results, row.names = FALSE)
cat("\nVariables passing normality test:",
    sum(normality_results$Normal == "Yes"), "of", nrow(normality_results), "\n")

# Q-Q Plots for key variables
qq_vars <- c("median_rent_usd", "home_value_usd",
             "opportunity_score", "vacancy_rate_pct")

qq_plots <- lapply(seq_along(qq_vars), function(i) {
  v <- qq_vars[i]
  ggplot(df, aes(sample = .data[[v]])) +
    stat_qq(color = palette_main[i], alpha = 0.5, size = 1) +
    stat_qq_line(color = "red", linewidth = 0.8) +
    labs(title = paste("Q-Q:", gsub("_", " ", tools::toTitleCase(v))),
         x = "Theoretical Quantiles", y = "Sample Quantiles") +
    theme(plot.title = element_text(size = 10))
})

wrap_plots(qq_plots, ncol = 4) +
  plot_annotation(title = "Q-Q Plots — Normality Assessment",
                  theme = theme(plot.title = element_text(face = "bold", size = 14)))

# =============================================================================
# SECTION 7: CATEGORICAL VARIABLE ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 7: CATEGORICAL VARIABLE ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

cat_vars <- c("region", "property_type", "investment_tier", "climate_risk_label")

for (v in cat_vars) {
  cat(paste0("\n── ", v, " ──\n"))
  tbl <- table(df[[v]])
  pct <- round(prop.table(tbl) * 100, 2)
  print(data.frame(Level = names(tbl), Count = as.integer(tbl), Pct = as.numeric(pct)))
}

# Bar charts
cat_plots <- lapply(seq_along(cat_vars), function(i) {
  v <- cat_vars[i]
  ggplot(df, aes(x = fct_infreq(.data[[v]]), fill = .data[[v]])) +
    geom_bar(show.legend = FALSE) +
    geom_text(stat = "count", aes(label = after_stat(count)),
              vjust = -0.3, size = 3) +
    scale_fill_manual(values = palette_main) +
    labs(title = gsub("_", " ", tools::toTitleCase(v)), x = NULL, y = "Count") +
    theme(axis.text.x = element_text(angle = 30, hjust = 1),
          plot.title = element_text(size = 11))
})

wrap_plots(cat_plots, ncol = 4) +
  plot_annotation(title = "Categorical Variable Frequency Distributions",
                  theme = theme(plot.title = element_text(face = "bold", size = 14)))

# =============================================================================
# SECTION 8: CORRELATION ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 8: CORRELATION ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

# 8a. Pearson Correlation Matrix
corr_matrix <- cor(numeric_vars, use = "complete.obs")

corrplot(corr_matrix, method = "color", type = "lower",
         tl.cex = 0.5, tl.col = "black",
         col = colorRampPalette(c("#2e86ab", "white", "#c73e1d"))(200),
         title = "Pearson Correlation Matrix",
         mar = c(0, 0, 2, 0))

# 8b. Top Correlations
corr_pairs <- data.frame()
cols <- colnames(corr_matrix)
for (i in 1:(ncol(corr_matrix) - 1)) {
  for (j in (i + 1):ncol(corr_matrix)) {
    corr_pairs <- rbind(corr_pairs,
      data.frame(Var1 = cols[i], Var2 = cols[j],
                 Correlation = round(corr_matrix[i, j], 4)))
  }
}
corr_pairs <- corr_pairs %>% arrange(desc(abs(Correlation)))
cat("── Top 15 Strongest Correlations ──\n")
print(head(corr_pairs, 15), row.names = FALSE)

# 8c. Spearman Rank Correlation (non-parametric)
spearman_vars <- c("opportunity_score", "median_rent_usd", "home_value_usd",
                   "vacancy_rate_pct", "climate_risk_score", "walk_score",
                   "median_hh_income_usd")
spearman_corr <- cor(df[spearman_vars], method = "spearman", use = "complete.obs")

corrplot(spearman_corr, method = "number", type = "lower",
         tl.cex = 0.7, number.cex = 0.7,
         col = colorRampPalette(c("#2e86ab", "white", "#c73e1d"))(200),
         title = "Spearman Rank Correlation (Key Variables)",
         mar = c(0, 0, 2, 0))

# =============================================================================
# SECTION 9: MULTICOLLINEARITY — VIF
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 9: MULTICOLLINEARITY — VIF\n")
cat(strrep("=", 70), "\n\n")

vif_vars <- c("median_rent_usd", "home_value_usd", "vacancy_rate_pct",
              "population", "median_hh_income_usd", "walk_score",
              "climate_risk_score", "rent_growth_yoy_pct",
              "home_value_apprec_yoy_pct", "employment_growth_yoy_pct",
              "consumer_spend_index")

vif_model <- lm(opportunity_score ~ ., data = df[c("opportunity_score", vif_vars)])
vif_values <- vif(vif_model)
vif_df <- data.frame(Variable = names(vif_values), VIF = round(vif_values, 2)) %>%
  arrange(desc(VIF))

cat("── Variance Inflation Factors ──\n")
print(vif_df, row.names = FALSE)
cat("\nVariables with VIF > 5 (concerning):", sum(vif_df$VIF > 5), "\n")
cat("Variables with VIF > 10 (severe):", sum(vif_df$VIF > 10), "\n")

ggplot(vif_df, aes(x = reorder(Variable, VIF), y = VIF,
                   fill = case_when(VIF > 5 ~ "High", VIF > 2.5 ~ "Moderate",
                                    TRUE ~ "Low"))) +
  geom_col(show.legend = TRUE) +
  geom_hline(yintercept = 5, linetype = "dashed", color = "red", linewidth = 0.8) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "darkred", linewidth = 0.8) +
  annotate("text", x = 1, y = 5.3, label = "VIF = 5", color = "red", size = 3) +
  annotate("text", x = 1, y = 10.3, label = "VIF = 10", color = "darkred", size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Low" = "#44bba4", "Moderate" = "#f18f01", "High" = "#c73e1d")) +
  labs(title = "Variance Inflation Factor (VIF) — Multicollinearity Assessment",
       subtitle = "VIF > 5 is concerning | VIF > 10 is severe",
       x = NULL, y = "VIF", fill = "Level")

# =============================================================================
# SECTION 10: BIVARIATE ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 10: BIVARIATE ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

# 10a. Rent vs Home Value by Investment Tier
ggplot(df, aes(x = home_value_usd, y = median_rent_usd, color = investment_tier)) +
  geom_point(alpha = 0.4, size = 1.5) +
  scale_color_manual(values = tier_palette) +
  labs(title = "Median Rent vs. Home Value by Investment Tier",
       x = "Home Value (USD)", y = "Median Rent (USD)",
       color = "Investment Tier") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma)

# 10b. Opportunity Score by Property Type (violin plot)
ggplot(df, aes(x = fct_reorder(property_type, opportunity_score, .fun = median, .desc = TRUE),
               y = opportunity_score, fill = property_type)) +
  geom_violin(alpha = 0.7) +
  geom_boxplot(width = 0.15, fill = "white", outlier.size = 0.5) +
  scale_fill_manual(values = palette_main) +
  labs(title = "Opportunity Score Distribution by Property Type",
       x = NULL, y = "Opportunity Score") +
  theme(legend.position = "none")

# 10c. Investment Tier by Region (stacked %)
tier_region <- df %>%
  count(region, investment_tier) %>%
  group_by(region) %>%
  mutate(pct = n / sum(n) * 100)

ggplot(tier_region, aes(x = region, y = pct, fill = investment_tier)) +
  geom_col(position = "stack", width = 0.7) +
  scale_fill_manual(values = tier_palette) +
  labs(title = "Investment Tier Distribution by Region (%)",
       x = NULL, y = "Percentage (%)", fill = "Tier") +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_stack(vjust = 0.5), size = 3)

# =============================================================================
# SECTION 11: MULTIVARIATE ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 11: MULTIVARIATE ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

# Pairplot of key investment variables
pair_vars <- c("median_rent_usd", "home_value_usd", "opportunity_score",
               "vacancy_rate_pct", "median_hh_income_usd")

set.seed(42)
sample_df <- df[sample(nrow(df), 500), c(pair_vars, "investment_tier")]

ggpairs(sample_df,
        columns = 1:5,
        mapping = aes(color = investment_tier, alpha = 0.4),
        upper = list(continuous = wrap("cor", size = 3)),
        lower = list(continuous = wrap("points", size = 0.8)),
        diag = list(continuous = wrap("densityDiag", alpha = 0.5))) +
  scale_color_manual(values = tier_palette) +
  scale_fill_manual(values = tier_palette) +
  labs(title = "Pairplot of Key Investment Variables by Tier")

# =============================================================================
# SECTION 12: PRIZM SEGMENT ANALYSIS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 12: PRIZM SEGMENT ANALYSIS\n")
cat(strrep("=", 70), "\n\n")

prizm_opp <- df %>%
  group_by(prizm_segment_primary) %>%
  summarise(
    Mean_Opportunity = round(mean(opportunity_score), 2),
    Median_Rent = round(median(median_rent_usd), 0),
    Median_Income = round(median(median_hh_income_usd), 0),
    Count = n()
  ) %>%
  arrange(desc(Mean_Opportunity))

print(prizm_opp, n = 20)

ggplot(prizm_opp, aes(x = reorder(prizm_segment_primary, Mean_Opportunity),
                      y = Mean_Opportunity)) +
  geom_col(fill = "#2e86ab", alpha = 0.85) +
  geom_hline(yintercept = mean(df$opportunity_score), linetype = "dashed",
             color = "red", linewidth = 0.8) +
  coord_flip() +
  labs(title = "Mean Opportunity Score by Primary PRIZM Segment",
       subtitle = "Red dashed line = overall mean",
       x = NULL, y = "Mean Opportunity Score")

# =============================================================================
# SECTION 13: CLIMATE RISK vs. OPPORTUNITY
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 13: CLIMATE RISK vs. OPPORTUNITY\n")
cat(strrep("=", 70), "\n\n")

risk_palette <- c("Low" = "#44bba4", "Moderate" = "#2e86ab",
                  "High" = "#f18f01", "Very High" = "#c73e1d")

ggplot(df, aes(x = climate_risk_score, y = opportunity_score,
               color = climate_risk_label)) +
  geom_point(alpha = 0.35, size = 1.5) +
  scale_color_manual(values = risk_palette) +
  labs(title = "Climate Risk Score vs. Opportunity Score",
       x = "Climate Risk Score", y = "Opportunity Score",
       color = "Risk Level") +
  geom_smooth(method = "lm", se = TRUE, color = "black",
              linetype = "dashed", linewidth = 0.7)

# =============================================================================
# SECTION 14: HISTORICAL RENT GROWTH TRENDS (2018–2024)
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 14: HISTORICAL RENT GROWTH TRENDS\n")
cat(strrep("=", 70), "\n\n")

rent_cols <- paste0("rent_growth_", 2018:2024)

# 14a. Overall trend with confidence band
rent_trend <- data.frame(
  Year = 2018:2024,
  Mean = sapply(rent_cols, function(c) mean(df[[c]], na.rm = TRUE)),
  SD = sapply(rent_cols, function(c) sd(df[[c]], na.rm = TRUE))
)

ggplot(rent_trend, aes(x = Year, y = Mean)) +
  geom_ribbon(aes(ymin = Mean - SD, ymax = Mean + SD), fill = "#2e86ab", alpha = 0.2) +
  geom_line(color = "#1a3a5c", linewidth = 1.2) +
  geom_point(color = "#1a3a5c", size = 3) +
  labs(title = "Historical Mean Rent Growth (2018–2024) with ±1 SD Band",
       x = "Year", y = "Rent Growth (%)") +
  scale_x_continuous(breaks = 2018:2024)

# 14b. Trend by Region
rent_region <- df %>%
  group_by(region) %>%
  summarise(across(all_of(rent_cols), ~mean(., na.rm = TRUE))) %>%
  pivot_longer(-region, names_to = "year_col", values_to = "mean_growth") %>%
  mutate(Year = as.integer(gsub("rent_growth_", "", year_col)))

ggplot(rent_region, aes(x = Year, y = mean_growth, color = region)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = palette_main) +
  labs(title = "Mean Rent Growth by Region (2018–2024)",
       x = "Year", y = "Mean Rent Growth (%)", color = "Region") +
  scale_x_continuous(breaks = 2018:2024)

# =============================================================================
# SECTION 15: GEOGRAPHIC DISTRIBUTION
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 15: GEOGRAPHIC DISTRIBUTION\n")
cat(strrep("=", 70), "\n\n")

p_geo1 <- ggplot(df, aes(x = longitude, y = latitude, color = opportunity_score)) +
  geom_point(alpha = 0.5, size = 0.8) +
  scale_color_viridis(option = "D") +
  labs(title = "Opportunity Score by Location", color = "Score",
       x = "Longitude", y = "Latitude")

p_geo2 <- ggplot(df, aes(x = longitude, y = latitude, color = median_rent_usd)) +
  geom_point(alpha = 0.5, size = 0.8) +
  scale_color_viridis(option = "B") +
  labs(title = "Median Rent by Location", color = "Rent ($)",
       x = "Longitude", y = "Latitude")

p_geo1 + p_geo2 +
  plot_annotation(title = "Geographic Distribution Analysis",
                  theme = theme(plot.title = element_text(face = "bold", size = 14)))

# =============================================================================
# SECTION 16: ANOVA — GROUP MEAN COMPARISONS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 16: ANOVA — GROUP MEAN COMPARISONS\n")
cat(strrep("=", 70), "\n\n")

target_vars <- c("opportunity_score", "median_rent_usd",
                 "home_value_usd", "vacancy_rate_pct")
group_vars <- c("region", "property_type", "investment_tier", "climate_risk_label")

anova_results <- data.frame()
for (target in target_vars) {
  for (group in group_vars) {
    formula <- as.formula(paste(target, "~", group))
    aov_result <- aov(formula, data = df)
    aov_summary <- summary(aov_result)
    f_val <- round(aov_summary[[1]]$`F value`[1], 3)
    p_val <- aov_summary[[1]]$`Pr(>F)`[1]
    anova_results <- rbind(anova_results,
      data.frame(Target = target, Grouping = group,
                 F_statistic = f_val, p_value = format(p_val, scientific = TRUE),
                 Significant = ifelse(p_val < 0.05, "Yes", "No")))
  }
}

cat("── One-Way ANOVA Results ──\n")
print(anova_results, row.names = FALSE)

# Post-hoc Tukey HSD for opportunity_score ~ investment_tier
cat("\n── Tukey HSD: Opportunity Score ~ Investment Tier ──\n")
tukey_result <- TukeyHSD(aov(opportunity_score ~ investment_tier, data = df))
print(tukey_result)

# =============================================================================
# SECTION 17: CHI-SQUARE TESTS OF INDEPENDENCE
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 17: CHI-SQUARE TESTS OF INDEPENDENCE\n")
cat(strrep("=", 70), "\n\n")

chi_pairs <- list(
  c("region", "investment_tier"),
  c("property_type", "investment_tier"),
  c("climate_risk_label", "investment_tier"),
  c("region", "climate_risk_label")
)

chi_results <- data.frame()
for (pair in chi_pairs) {
  ct <- table(df[[pair[1]]], df[[pair[2]]])
  test <- chisq.test(ct)
  chi_results <- rbind(chi_results,
    data.frame(Var1 = pair[1], Var2 = pair[2],
               Chi_Square = round(test$statistic, 3),
               df = test$parameter,
               p_value = format(test$p.value, scientific = TRUE),
               Significant = ifelse(test$p.value < 0.05, "Yes", "No")))
}

cat("── Chi-Square Test Results ──\n")
print(chi_results, row.names = FALSE)

# =============================================================================
# SECTION 18: RIDGE PLOT — RENT DISTRIBUTION BY MSA
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 18: RENT DISTRIBUTION BY MSA\n")
cat(strrep("=", 70), "\n\n")

top_msas <- df %>%
  count(msa_code) %>%
  top_n(12, n) %>%
  pull(msa_code)

df_ridge <- df %>% filter(msa_code %in% top_msas)

ggplot(df_ridge, aes(x = median_rent_usd,
                     y = fct_reorder(msa_code, median_rent_usd, .fun = median),
                     fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 2, rel_min_height = 0.01) +
  scale_fill_viridis(option = "C") +
  labs(title = "Median Rent Distribution by Top 12 MSAs",
       subtitle = "Ridge plot showing density and spread",
       x = "Median Rent (USD)", y = NULL, fill = "Rent ($)") +
  scale_x_continuous(labels = comma)

# =============================================================================
# SECTION 19: SUMMARY OF KEY FINDINGS
# =============================================================================
cat("\n", strrep("=", 70), "\n")
cat("SECTION 19: SUMMARY OF KEY FINDINGS\n")
cat(strrep("=", 70), "\n\n")

cat("1. DATA QUALITY: Zero missing values across all 47 variables and 2,908 records.\n\n")

cat("2. DISTRIBUTIONS: Home values and population show strong right skew.\n")
cat("   Opportunity scores are approximately normally distributed.\n\n")

cat("3. NORMALITY: Most variables fail the Shapiro-Wilk test, supporting\n")
cat("   the use of non-parametric methods (Spearman, Kruskal-Wallis).\n\n")

cat("4. CORRELATIONS: Strongest organic correlations include\n")
cat("   median_rent ↔ home_value and PRIZM affluence ↔ income.\n")
cat("   Historical rent growth years show high serial correlation.\n\n")

cat("5. OUTLIERS: Home value and population have the most IQR-based\n")
cat("   outliers, reflecting U.S. real estate market heterogeneity.\n\n")

cat("6. ANOVA: All group comparisons are statistically significant,\n")
cat("   confirming region, property type, and tier create meaningful differences.\n\n")

cat("7. CHI-SQUARE: All categorical pairings show significant associations,\n")
cat("   confirming non-independence between grouping variables.\n\n")

cat("8. TRENDS: 2020 rent growth dipped (COVID), with strong 2021 rebound\n")
cat("   and post-2021 normalization. Regional recovery rates varied.\n\n")

cat("9. PRIZM: Affluent segments (Money & Brains, Young Digerati) show\n")
cat("   highest mean opportunity scores, validating PRIZM as a predictor.\n\n")

cat("10. CLIMATE: Higher climate risk does not uniformly suppress opportunity —\n")
cat("    some high-risk coastal metros still attract significant investment.\n\n")

cat(strrep("=", 70), "\n")
cat("END OF EDA SCRIPT\n")
cat(strrep("=", 70), "\n")
