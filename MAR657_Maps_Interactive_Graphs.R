# ╔═══════════════════════════════════════════════════════════════════════════════╗
# ║  MAR657 — Maps and Interactive Graphs                                       ║
# ║  Real Estate Master Dataset v3                                              ║
# ║  Pace University | Lubin School of Business | Spring 2026                   ║
# ║  Author: Eisenhower Agyekum-Yamoah                                         ║
# ║  Instructor: Prof. Eunhee (Emily) Ko                                       ║
# ╚═══════════════════════════════════════════════════════════════════════════════╝
#
# Based on Module 8: Maps and Interactive Graphs
#
# STRUCTURE (follows lecture outline):
#   Part 1 — plotly Package Setup & Data Loading
#   Part 2 — Interactive Bar Plots
#   Part 3 — Interactive Scatter Plots
#   Part 4 — Interactive Line Plots (Time Series)
#   Part 5 — Map Plots (U.S. State & Point Maps)
#   Part 6 — 3D Charts
#   Part 7 — Animating Views
#   Part 8 — Bonus: Advanced Interactive Dashboards
#
# DELIVERABLES: All interactive plots saved as HTML files
# ─────────────────────────────────────────────────────────────────────────────────


# =============================================================================
# PART 1: PLOTLY PACKAGE SETUP & DATA LOADING
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 1: PLOTLY PACKAGE SETUP & DATA LOADING              ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── Install packages (run once — uncomment if needed) ────────────────────────
# install.packages(c("plotly", "dygraphs", "maps", "tidyverse",
#                     "htmlwidgets", "xts", "viridis", "sf",
#                     "RColorBrewer", "scales", "crosstalk",
#                     "leaflet", "DT"))

# ── Load libraries ───────────────────────────────────────────────────────────
library(plotly)        # Interactive plots (core of Module 8)
library(tidyverse)     # Data wrangling + ggplot2
library(dygraphs)      # Interactive time series
library(maps)          # Map data (state boundaries)
library(htmlwidgets)   # Save plots as HTML
library(xts)           # Time series objects
library(viridis)       # Color scales
library(RColorBrewer)  # Color palettes
library(scales)        # Number formatting
library(leaflet)       # Interactive map tiles
library(crosstalk)     # Linked brushing between widgets

cat("✓ All packages loaded successfully.\n\n")

# ── Load the Real Estate Master Dataset ──────────────────────────────────────
df <- read.csv("MAR657_Real_Estate_Master_Dataset_v3.csv", stringsAsFactors = FALSE)

# Convert categorical variables to factors
df$region             <- factor(df$region, levels = c("Northeast","South","Midwest","West"))
df$state              <- as.factor(df$state)
df$msa_code           <- as.factor(df$msa_code)
df$property_type      <- factor(df$property_type,
                                levels = c("Single-Family","Multifamily","Condo","Mixed-Use"))
df$investment_tier    <- factor(df$investment_tier, levels = c("A","B","C"), ordered = TRUE)
df$climate_risk_label <- factor(df$climate_risk_label,
                                levels = c("Low","Moderate","High","Very High"))

cat("Dataset loaded:", nrow(df), "rows x", ncol(df), "columns\n")
cat("Variables:", paste(names(df), collapse = ", "), "\n\n")

# ── Define output folder for HTML files ──────────────────────────────────────
output_dir <- "interactive_plots"
if (!dir.exists(output_dir)) dir.create(output_dir)
cat("HTML output folder:", output_dir, "\n\n")

# ── Helper function to save HTML widgets ─────────────────────────────────────
save_html <- function(widget, filename) {
  filepath <- file.path(output_dir, filename)
  htmlwidgets::saveWidget(widget, file = filepath, selfcontained = TRUE)
  cat("  ✓ Saved:", filepath, "\n")
}


# =============================================================================
# PART 2: INTERACTIVE BAR PLOTS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 2: INTERACTIVE BAR PLOTS                            ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 2.1 Bar plot with ONE categorical variable ───────────────────────────────
# Reference: Slide 10 — plot_ly(diamonds, x = ~cut)
cat("── 2.1 Bar Plot: Property Type Distribution ──\n")
bar1 <- plot_ly(df, x = ~property_type) %>%
  layout(title = "Distribution of Property Types",
         xaxis = list(title = "Property Type"),
         yaxis = list(title = "Count"))
bar1
save_html(bar1, "bar1_property_type.html")

# ── 2.2 Customized bar plot (color + outline) ────────────────────────────────
# Reference: Slide 11 — color = I("red"), stroke = I("black")
cat("── 2.2 Customized Bar Plot: Investment Tier ──\n")
bar2 <- plot_ly(df, x = ~investment_tier,
                color = I("#2e86ab"),
                stroke = I("#1a3a5c"),
                span = I(2)) %>%
  layout(title = "Investment Tier Distribution",
         xaxis = list(title = "Investment Tier"),
         yaxis = list(title = "Count"))
bar2
save_html(bar2, "bar2_tier_custom.html")

# ── 2.3 Bar plot with TWO categorical variables: Grouped Bar ─────────────────
# Reference: Slide 12 — plot_ly(diamonds, x = ~cut, color = ~clarity)
cat("── 2.3 Grouped Bar: Property Type by Investment Tier ──\n")
bar3 <- plot_ly(df, x = ~property_type, color = ~investment_tier,
                colors = c("#44bba4", "#2e86ab", "#c73e1d")) %>%
  layout(title = "Property Type Distribution by Investment Tier",
         xaxis = list(title = "Property Type"),
         yaxis = list(title = "Count"),
         barmode = "group")
bar3
save_html(bar3, "bar3_grouped.html")

# ── 2.4 Stacked bar with title ───────────────────────────────────────────────
# Reference: Slide 13 — layout(title = "My beautiful histogram")
cat("── 2.4 Stacked Bar: Region by Climate Risk ──\n")
bar4 <- plot_ly(df, x = ~region, color = ~climate_risk_label,
                colors = c("#44bba4", "#2e86ab", "#f18f01", "#c73e1d")) %>%
  layout(title = "Climate Risk Distribution by Region",
         xaxis = list(title = "Region"),
         yaxis = list(title = "Count"),
         barmode = "stack")
bar4
save_html(bar4, "bar4_stacked.html")

# ── 2.5 Bar plot with text labels ────────────────────────────────────────────
# Reference: Slide 14 — add_histogram() %>% add_text()
cat("── 2.5 Bar Plot with Text Labels: MSA Market Counts ──\n")
msa_counts <- df %>%
  count(msa_code) %>%
  arrange(desc(n))

bar5 <- msa_counts %>%
  plot_ly(x = ~reorder(msa_code, -n), y = ~n, type = "bar",
          marker = list(color = "#2e86ab",
                        line = list(color = "#1a3a5c", width = 1))) %>%
  add_text(text = ~n, y = ~n, textposition = "top middle",
           textfont = list(size = 9, color = "#1a3a5c")) %>%
  layout(title = "Number of ZIP Codes per MSA Market",
         xaxis = list(title = "MSA Code", tickangle = -45),
         yaxis = list(title = "Count"),
         showlegend = FALSE)
bar5
save_html(bar5, "bar5_msa_labels.html")

# ── 2.6 Horizontal bar: Mean Opportunity Score by PRIZM Segment ──────────────
cat("── 2.6 Horizontal Bar: PRIZM Segment Opportunity Scores ──\n")
prizm_opp <- df %>%
  group_by(prizm_segment_primary) %>%
  summarise(Avg_Score = round(mean(opportunity_score), 2), .groups = "drop") %>%
  arrange(Avg_Score)

bar6 <- plot_ly(prizm_opp,
                y = ~reorder(prizm_segment_primary, Avg_Score),
                x = ~Avg_Score, type = "bar", orientation = "h",
                marker = list(color = ~Avg_Score,
                              colorscale = "Viridis",
                              line = list(color = "white", width = 1)),
                text = ~paste0(Avg_Score), textposition = "outside") %>%
  layout(title = "Mean Opportunity Score by PRIZM Lifestyle Segment",
         xaxis = list(title = "Mean Opportunity Score"),
         yaxis = list(title = ""),
         shapes = list(
           list(type = "line", x0 = mean(df$opportunity_score),
                x1 = mean(df$opportunity_score),
                y0 = -0.5, y1 = nrow(prizm_opp) - 0.5,
                line = list(color = "red", dash = "dash", width = 2))
         ),
         showlegend = FALSE)
bar6
save_html(bar6, "bar6_prizm_opportunity.html")


# =============================================================================
# PART 3: INTERACTIVE SCATTER PLOTS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 3: INTERACTIVE SCATTER PLOTS                        ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 3.1 Scatter plot with TWO numerical variables ────────────────────────────
# Reference: Slide 16 — plot_ly(mpg, x = ~cty, y = ~hwy)
cat("── 3.1 Scatter: Home Value vs Median Rent ──\n")
scatter1 <- plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd) %>%
  layout(title = "Home Value vs. Median Rent",
         xaxis = list(title = "Home Value (USD)"),
         yaxis = list(title = "Median Rent (USD)"))
scatter1
save_html(scatter1, "scatter1_rent_vs_value.html")

# ── 3.2 Alpha blending for overplotting ──────────────────────────────────────
# Reference: Slide 17 — add_markers(alpha = 0.2)
cat("── 3.2 Scatter with Alpha Blending ──\n")
scatter2 <- plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd) %>%
  add_markers(alpha = 0.3) %>%
  layout(title = "Home Value vs. Median Rent (Alpha Blending)",
         xaxis = list(title = "Home Value (USD)"),
         yaxis = list(title = "Median Rent (USD)"))
scatter2
save_html(scatter2, "scatter2_alpha.html")

# ── 3.3 Present two plots together (subplot) ─────────────────────────────────
# Reference: Slide 18 — subplot()
cat("── 3.3 Subplot: Default vs Alpha Side by Side ──\n")
scatter3 <- subplot(
  plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd,
          name = "Default"),
  plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd) %>%
    add_markers(alpha = 0.2, name = "Alpha = 0.2"),
  shareY = TRUE
) %>%
  layout(title = "Comparison: Default vs. Alpha Blending")
scatter3
save_html(scatter3, "scatter3_subplot.html")

# ── 3.4 Add a THIRD numerical variable (color scale) ─────────────────────────
# Reference: Slide 19 — add_markers(p, color = ~cyl)
cat("── 3.4 Scatter + Third Variable: Opportunity Score ──\n")
p_base <- plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd, alpha = 0.5)
scatter4 <- add_markers(p_base, color = ~opportunity_score) %>%
  colorbar(title = "Opportunity\nScore") %>%
  layout(title = "Home Value vs. Rent — Colored by Opportunity Score",
         xaxis = list(title = "Home Value (USD)"),
         yaxis = list(title = "Median Rent (USD)"))
scatter4
save_html(scatter4, "scatter4_color_continuous.html")

# ── 3.5 Add a FACTOR variable (discrete legend) ─────────────────────────────
# Reference: Slide 21 — add_markers(p, color = ~factor(cyl))
cat("── 3.5 Scatter + Factor Variable: Investment Tier ──\n")
scatter5 <- plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd,
                    color = ~investment_tier,
                    colors = c("#44bba4", "#2e86ab", "#c73e1d"),
                    alpha = 0.4) %>%
  add_markers() %>%
  layout(title = "Home Value vs. Rent by Investment Tier",
         xaxis = list(title = "Home Value (USD)"),
         yaxis = list(title = "Median Rent (USD)"))
scatter5
save_html(scatter5, "scatter5_color_factor.html")

# ── 3.6 Present continuous vs factor side by side ────────────────────────────
# Reference: Slide 22 — subplot with colorbar + factor
cat("── 3.6 Subplot: Continuous vs Factor Color Encoding ──\n")
scatter6 <- subplot(
  add_markers(p_base, color = ~opportunity_score, showlegend = FALSE) %>%
    colorbar(title = "Score"),
  add_markers(p_base, color = ~investment_tier,
              colors = c("#44bba4", "#2e86ab", "#c73e1d"))
) %>%
  layout(title = "Color Encoding: Continuous (Score) vs Discrete (Tier)")
scatter6
save_html(scatter6, "scatter6_color_comparison.html")

# ── 3.7 Change shapes by groups ──────────────────────────────────────────────
# Reference: Slide 23 — add_markers(p, symbol = ~factor(cyl))
cat("── 3.7 Scatter: Shape by Property Type ──\n")
scatter7 <- plot_ly(df, x = ~walk_score, y = ~opportunity_score, alpha = 0.4) %>%
  add_markers(symbol = ~property_type, color = I("#1a3a5c")) %>%
  layout(title = "Walk Score vs. Opportunity — Shaped by Property Type",
         xaxis = list(title = "Walk Score"),
         yaxis = list(title = "Opportunity Score"))
scatter7
save_html(scatter7, "scatter7_shapes.html")

# ── 3.8 Change sizes by groups (bubble chart) ────────────────────────────────
# Reference: Slides 25-26 — add_markers(p, size = ~cyl)
cat("── 3.8 Bubble Chart: Sized by Population ──\n")
scatter8 <- plot_ly(df, x = ~median_hh_income_usd, y = ~opportunity_score,
                    size = ~population, color = ~region,
                    colors = c("#1a3a5c", "#2e86ab", "#a23b72", "#f18f01"),
                    sizes = c(5, 300), alpha = 0.5,
                    text = ~paste("MSA:", msa_code,
                                  "<br>State:", state,
                                  "<br>Pop:", scales::comma(population),
                                  "<br>Income: $", scales::comma(median_hh_income_usd),
                                  "<br>Opp Score:", opportunity_score),
                    hoverinfo = "text") %>%
  add_markers() %>%
  layout(title = "Income vs. Opportunity — Bubble Size = Population",
         xaxis = list(title = "Median Household Income (USD)"),
         yaxis = list(title = "Opportunity Score"))
scatter8
save_html(scatter8, "scatter8_bubble.html")

# ── 3.9 Multi-variable scatter with custom hover ─────────────────────────────
cat("── 3.9 Rich Scatter: Vacancy vs Opportunity with Full Hover ──\n")
scatter9 <- plot_ly(df,
                    x = ~vacancy_rate_pct, y = ~opportunity_score,
                    color = ~investment_tier,
                    colors = c("#44bba4", "#2e86ab", "#c73e1d"),
                    symbol = ~property_type,
                    size = ~median_rent_usd,
                    sizes = c(5, 200),
                    alpha = 0.5,
                    text = ~paste("ZIP:", zip_code,
                                  "<br>MSA:", msa_code,
                                  "<br>Tier:", investment_tier,
                                  "<br>Type:", property_type,
                                  "<br>Rent: $", scales::comma(median_rent_usd),
                                  "<br>Vacancy:", vacancy_rate_pct, "%",
                                  "<br>Opp:", opportunity_score),
                    hoverinfo = "text") %>%
  add_markers() %>%
  layout(title = "Vacancy Rate vs. Opportunity Score — Multi-Dimensional View",
         xaxis = list(title = "Vacancy Rate (%)"),
         yaxis = list(title = "Opportunity Score"))
scatter9
save_html(scatter9, "scatter9_multidim.html")


# =============================================================================
# PART 4: INTERACTIVE LINE PLOTS (TIME SERIES)
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 4: INTERACTIVE LINE PLOTS (TIME SERIES)             ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 4.1 Create time series data from rent growth columns ─────────────────────
# Reference: Slides 29-30 — xts for chronological order
cat("── 4.1 Prepare Rent Growth Time Series ──\n")

# National average rent growth per year
rent_trend <- data.frame(
  Year = as.Date(paste0(2018:2024, "-01-01")),
  Mean_Growth = sapply(paste0("rent_growth_", 2018:2024),
                       function(c) mean(df[[c]], na.rm = TRUE)),
  Median_Growth = sapply(paste0("rent_growth_", 2018:2024),
                         function(c) median(df[[c]], na.rm = TRUE))
)

# Convert to xts (Reference: Slide 30)
rent_xts <- xts(rent_trend[, c("Mean_Growth", "Median_Growth")],
                order.by = rent_trend$Year)
colnames(rent_xts) <- c("Mean Rent Growth (%)", "Median Rent Growth (%)")
head(rent_xts)

# ── 4.2 Basic dygraph ───────────────────────────────────────────────────────
# Reference: Slide 31 — dygraph(eco)
cat("── 4.2 Interactive Dygraph: National Rent Growth ──\n")
line1 <- dygraph(rent_xts,
                 main = "National Rent Growth Trend (2018–2024)") %>%
  dyAxis("y", label = "Rent Growth (%)") %>%
  dyOptions(colors = c("#2e86ab", "#c73e1d"),
            strokeWidth = 2, drawPoints = TRUE, pointSize = 4) %>%
  dyHighlight(highlightCircleSize = 6,
              highlightSeriesBackgroundAlpha = 0.3)
line1
save_html(line1, "line1_national_trend.html")

# ── 4.3 Dygraph with range selector ─────────────────────────────────────────
# Reference: Slide 32 — dyRangeSelector()
cat("── 4.3 Dygraph with Range Selector ──\n")
line2 <- dygraph(rent_xts,
                 main = "Rent Growth with Date Range Selector") %>%
  dyAxis("y", label = "Rent Growth (%)") %>%
  dyOptions(colors = c("#1a3a5c", "#f18f01"), strokeWidth = 2) %>%
  dyRangeSelector(height = 30, fillColor = "#D6E4F0",
                  strokeColor = "#2e86ab") %>%
  dyShading(from = "2019-07-01", to = "2020-07-01",
            color = "#FFE0E0") %>%
  dyAnnotation("2020-01-01", text = "COVID", tooltip = "COVID-19 Impact",
               width = 50)
line2
save_html(line2, "line2_range_selector.html")

# ── 4.4 Multi-series: Rent growth by region ──────────────────────────────────
# Reference: Slides 33-34 — cbind xts, multiple series
cat("── 4.4 Multi-Series: Regional Rent Growth ──\n")
regions <- c("Northeast", "South", "Midwest", "West")
rent_region_list <- lapply(regions, function(r) {
  rdf <- df[df$region == r, ]
  sapply(paste0("rent_growth_", 2018:2024), function(c) mean(rdf[[c]], na.rm = TRUE))
})
rent_region_df <- as.data.frame(do.call(cbind, rent_region_list))
colnames(rent_region_df) <- regions
rent_region_xts <- xts(rent_region_df,
                       order.by = as.Date(paste0(2018:2024, "-01-01")))

line3 <- dygraph(rent_region_xts,
                 main = "Rent Growth by Region (2018–2024)") %>%
  dyAxis("y", label = "Mean Rent Growth (%)") %>%
  dyOptions(strokeWidth = 2, drawPoints = TRUE, pointSize = 4) %>%
  dySeries("Northeast", color = "#1a3a5c") %>%
  dySeries("South",     color = "#a23b72") %>%
  dySeries("Midwest",   color = "#f18f01") %>%
  dySeries("West",      color = "#44bba4") %>%
  dyRangeSelector(height = 25) %>%
  dyHighlight(highlightCircleSize = 5,
              highlightSeriesOpts = list(strokeWidth = 3))
line3
save_html(line3, "line3_regional_trends.html")

# ── 4.5 Plotly interactive line chart ────────────────────────────────────────
cat("── 4.5 Plotly Line: MSA-Level Rent Trends ──\n")
top_msas <- df %>% count(msa_code) %>% top_n(6, n) %>% pull(msa_code)

msa_trend <- df %>%
  filter(msa_code %in% top_msas) %>%
  group_by(msa_code) %>%
  summarise(across(starts_with("rent_growth_20"),
                   ~mean(., na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(-msa_code, names_to = "year_col", values_to = "growth") %>%
  mutate(Year = as.integer(gsub("rent_growth_", "", year_col)))

line4 <- plot_ly(msa_trend, x = ~Year, y = ~growth,
                 color = ~msa_code, type = "scatter", mode = "lines+markers",
                 line = list(width = 2.5),
                 marker = list(size = 8)) %>%
  layout(title = "Rent Growth Trends — Top 6 MSA Markets",
         xaxis = list(title = "Year", dtick = 1),
         yaxis = list(title = "Mean Rent Growth (%)"),
         legend = list(title = list(text = "MSA")))
line4
save_html(line4, "line4_msa_trends.html")


# =============================================================================
# PART 5: MAP PLOTS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 5: MAP PLOTS                                        ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 5.1 Prepare state-level aggregates + map data ────────────────────────────
# Reference: Slides 36-39 — merge USArrests with map_data("state")
cat("── 5.1 Prepare State-Level Summary & Map Data ──\n")

# State-level summary (analogous to USArrests in lecture)
state_summary <- df %>%
  group_by(state) %>%
  summarise(
    Avg_Rent          = round(mean(median_rent_usd), 0),
    Avg_Home_Value    = round(mean(home_value_usd), 0),
    Avg_Vacancy       = round(mean(vacancy_rate_pct), 2),
    Avg_Opp_Score     = round(mean(opportunity_score), 2),
    Avg_Climate_Risk  = round(mean(climate_risk_score), 1),
    Avg_Walk_Score    = round(mean(walk_score), 1),
    Total_ZIPs        = n(),
    Pct_Tier_A        = round(mean(investment_tier == "A") * 100, 1),
    .groups = "drop"
  )

# State abbreviation to full name mapping
state_names <- data.frame(
  state = c("AZ","CA","CO","DC","FL","GA","IL","IN","MA","MN",
            "NC","NY","OH","OR","PA","TN","TX","WA"),
  state_full = tolower(c("arizona","california","colorado",
                         "district of columbia","florida","georgia",
                         "illinois","indiana","massachusetts","minnesota",
                         "north carolina","new york","ohio","oregon",
                         "pennsylvania","tennessee","texas","washington"))
)

state_summary <- merge(state_summary, state_names, by = "state")

# Get map data (Reference: Slide 37)
states_map <- map_data("state")

# Merge (Reference: Slide 38)
state_map <- merge(states_map, state_summary,
                   by.x = "region", by.y = "state_full", all.x = TRUE)

# Sort by group and order (Reference: Slide 39)
state_map <- arrange(state_map, group, order)

cat("  Map data prepared:", nrow(state_map), "polygon points\n")

# ── 5.2 Choropleth: Opportunity Score by State ───────────────────────────────
# Reference: Slide 40 — geom_polygon with fill
cat("── 5.2 Choropleth Map: Opportunity Score by State ──\n")
map1 <- ggplot(state_map, aes(x = long, y = lat, group = group,
                               fill = Avg_Opp_Score)) +
  geom_polygon(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_c(option = "D", na.value = "gray85",
                       name = "Avg Opportunity\nScore") +
  coord_fixed(1.3) +
  labs(title = "Average Opportunity Score by State",
       subtitle = "MAR657 Real Estate Master Dataset") +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray50"))
map1

# Convert ggplot to interactive plotly map
map1_interactive <- ggplotly(map1)
save_html(map1_interactive, "map1_opportunity_choropleth.html")

# ── 5.3 Choropleth: Average Rent by State ────────────────────────────────────
# Reference: Slide 41 — custom color gradient
cat("── 5.3 Choropleth Map: Average Rent ──\n")
map2 <- ggplot(state_map, aes(x = long, y = lat, group = group,
                               fill = Avg_Rent)) +
  geom_polygon(colour = "white", linewidth = 0.3) +
  scale_fill_gradient2(low = "#559999", mid = "grey90", high = "#BB650B",
                       midpoint = median(state_summary$Avg_Rent, na.rm = TRUE),
                       na.value = "gray85", name = "Avg Rent ($)") +
  coord_fixed(1.3) +
  labs(title = "Average Monthly Rent by State") +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
map2

map2_interactive <- ggplotly(map2)
save_html(map2_interactive, "map2_rent_choropleth.html")

# ── 5.4 Choropleth: Climate Risk by State ────────────────────────────────────
# Reference: Slide 42 — scale_fill_viridis_c()
cat("── 5.4 Choropleth Map: Climate Risk ──\n")
map3 <- ggplot(state_map, aes(x = long, y = lat, group = group,
                               fill = Avg_Climate_Risk)) +
  geom_polygon(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_c(option = "B", na.value = "gray85",
                       name = "Avg Climate\nRisk Score") +
  coord_fixed(1.3) +
  labs(title = "Average Climate Risk Score by State") +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
map3

map3_interactive <- ggplotly(map3)
save_html(map3_interactive, "map3_climate_choropleth.html")

# ── 5.5 Leaflet Interactive Point Map ────────────────────────────────────────
cat("── 5.5 Leaflet Interactive Map: All ZIP Codes ──\n")

# Color palette for investment tier
pal_tier <- colorFactor(c("#44bba4", "#2e86ab", "#c73e1d"),
                        levels = c("A", "B", "C"))

map4 <- leaflet(df) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~longitude, lat = ~latitude,
    radius = ~scales::rescale(opportunity_score, to = c(2, 8)),
    color = ~pal_tier(investment_tier),
    fillOpacity = 0.5, stroke = FALSE,
    popup = ~paste0(
      "<b>ZIP: ", zip_code, "</b><br>",
      "MSA: ", msa_code, "<br>",
      "Tier: <b>", investment_tier, "</b><br>",
      "Type: ", property_type, "<br>",
      "Rent: $", scales::comma(median_rent_usd), "<br>",
      "Home Value: $", scales::comma(home_value_usd), "<br>",
      "Opp Score: ", opportunity_score, "<br>",
      "Vacancy: ", vacancy_rate_pct, "%<br>",
      "Walk Score: ", walk_score
    ),
    label = ~paste0("ZIP ", zip_code, " | Tier ", investment_tier,
                    " | Score: ", opportunity_score)
  ) %>%
  addLegend("bottomright", pal = pal_tier,
            values = ~investment_tier, title = "Investment Tier",
            opacity = 0.8) %>%
  setView(lng = -96, lat = 38, zoom = 4)
map4
save_html(map4, "map4_leaflet_all_zips.html")

# ── 5.6 Leaflet with cluster markers ────────────────────────────────────────
cat("── 5.6 Leaflet Cluster Map: Tier A Markets Only ──\n")
tier_a <- df %>% filter(investment_tier == "A")

map5 <- leaflet(tier_a) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~longitude, lat = ~latitude,
    radius = 5, color = "#44bba4", fillOpacity = 0.7,
    clusterOptions = markerClusterOptions(),
    popup = ~paste0(
      "<b>ZIP: ", zip_code, " (Tier A)</b><br>",
      "MSA: ", msa_code, " | ", property_type, "<br>",
      "Opp Score: <b>", opportunity_score, "</b><br>",
      "Rent: $", scales::comma(median_rent_usd)
    )
  ) %>%
  setView(lng = -96, lat = 38, zoom = 4)
map5
save_html(map5, "map5_tier_a_clusters.html")

# ── 5.7 Plotly Geo Map: MSA Bubble Map ───────────────────────────────────────
cat("── 5.7 Plotly Geo: MSA Market Bubbles ──\n")
msa_geo <- df %>%
  group_by(msa_code) %>%
  summarise(
    lat = mean(latitude), lon = mean(longitude),
    Avg_Opp = round(mean(opportunity_score), 1),
    Avg_Rent = round(mean(median_rent_usd), 0),
    Total_Pop = sum(population),
    N = n(), .groups = "drop"
  )

map6 <- plot_geo(msa_geo, lat = ~lat, lon = ~lon) %>%
  add_markers(
    size = ~N, color = ~Avg_Opp,
    colors = "RdYlGn",
    text = ~paste0("MSA: ", msa_code,
                   "<br>Avg Opp Score: ", Avg_Opp,
                   "<br>Avg Rent: $", scales::comma(Avg_Rent),
                   "<br>ZIP Codes: ", N),
    hoverinfo = "text"
  ) %>%
  colorbar(title = "Avg Opp\nScore") %>%
  layout(
    title = "MSA Market Overview — Bubble Size = # ZIP Codes",
    geo = list(
      scope = "usa",
      projection = list(type = "albers usa"),
      showland = TRUE, landcolor = toRGB("gray92"),
      showlakes = TRUE, lakecolor = toRGB("white")
    )
  )
map6
save_html(map6, "map6_msa_bubbles.html")


# =============================================================================
# PART 6: 3D CHARTS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 6: 3D CHARTS                                        ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 6.1 3D Scatter Plot ──────────────────────────────────────────────────────
# Reference: Slide 48 — plot_ly(mpg, x = ~cty, y = ~hwy, z = ~cyl)
cat("── 6.1 3D Scatter: Income × Walk Score × Opportunity ──\n")
chart3d_1 <- plot_ly(df, x = ~median_hh_income_usd, y = ~walk_score,
                     z = ~opportunity_score) %>%
  add_markers(color = ~opportunity_score, colors = "Viridis",
              size = 2, alpha = 0.5) %>%
  colorbar(title = "Opp Score") %>%
  layout(
    title = "3D Scatter — Income × Walk Score × Opportunity",
    scene = list(
      xaxis = list(title = "Household Income ($)"),
      yaxis = list(title = "Walk Score"),
      zaxis = list(title = "Opportunity Score")
    )
  )
chart3d_1
save_html(chart3d_1, "3d_chart1_income_walk_opp.html")

# ── 6.2 3D Scatter with axis titles + color by tier ──────────────────────────
# Reference: Slide 49 — add axis titles via layout(scene = list(...))
cat("── 6.2 3D Scatter: Rent × Vacancy × Home Value ──\n")
chart3d_2 <- plot_ly(df, x = ~median_rent_usd, y = ~vacancy_rate_pct,
                     z = ~home_value_usd,
                     color = ~investment_tier,
                     colors = c("#44bba4", "#2e86ab", "#c73e1d"),
                     alpha = 0.4,
                     text = ~paste("ZIP:", zip_code,
                                   "<br>MSA:", msa_code,
                                   "<br>Tier:", investment_tier),
                     hoverinfo = "text") %>%
  add_markers(size = 2) %>%
  layout(
    title = "3D Scatter — Rent × Vacancy × Home Value by Tier",
    scene = list(
      xaxis = list(title = "Median Rent ($)"),
      yaxis = list(title = "Vacancy Rate (%)"),
      zaxis = list(title = "Home Value ($)")
    )
  )
chart3d_2
save_html(chart3d_2, "3d_chart2_rent_vacancy_value.html")

# ── 6.3 3D Surface: Rent by Income and Walk Score ────────────────────────────
cat("── 6.3 3D Scatter: Climate Risk × Affluence × Opportunity ──\n")
chart3d_3 <- plot_ly(df, x = ~climate_risk_score, y = ~prizm_affluence_score,
                     z = ~opportunity_score,
                     color = ~region,
                     colors = c("#1a3a5c", "#a23b72", "#f18f01", "#44bba4"),
                     alpha = 0.4) %>%
  add_markers(size = 2) %>%
  layout(
    title = "3D: Climate Risk × PRIZM Affluence × Opportunity by Region",
    scene = list(
      xaxis = list(title = "Climate Risk Score"),
      yaxis = list(title = "PRIZM Affluence Score"),
      zaxis = list(title = "Opportunity Score")
    )
  )
chart3d_3
save_html(chart3d_3, "3d_chart3_climate_affluence_opp.html")


# =============================================================================
# PART 7: ANIMATING VIEWS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 7: ANIMATING VIEWS                                  ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 7.1 Animated scatter: Rent growth by year (gapminder-style) ──────────────
# Reference: Slides 51-54 — gapminder animation with frame = year
cat("── 7.1 Animating View: Rent Growth Evolution (2018–2024) ──\n")

# Reshape data for animation: one row per ZIP per year
anim_data <- df %>%
  select(zip_code, msa_code, region, state, property_type, investment_tier,
         median_rent_usd, home_value_usd, population, median_hh_income_usd,
         opportunity_score, vacancy_rate_pct,
         starts_with("rent_growth_20")) %>%
  pivot_longer(cols = starts_with("rent_growth_20"),
               names_to = "year_col", values_to = "rent_growth") %>%
  mutate(Year = as.integer(gsub("rent_growth_", "", year_col)))

# Sample for performance (2000 ZIPs × 7 years = 14,000 points)
set.seed(42)
sample_zips <- sample(unique(anim_data$zip_code), 600)
anim_sample <- anim_data %>% filter(zip_code %in% sample_zips)

# ggplot + plotly animation (Reference: Slide 52)
anim_gg <- ggplot(anim_sample,
                  aes(x = median_hh_income_usd, y = rent_growth,
                      color = region, size = population,
                      frame = Year, ids = zip_code)) +
  geom_point(alpha = 0.4) +
  scale_color_manual(values = c("#1a3a5c", "#a23b72", "#f18f01", "#44bba4")) +
  scale_x_continuous(labels = comma) +
  labs(title = "Rent Growth by Income Level — Animated by Year",
       x = "Median Household Income ($)",
       y = "Rent Growth (%)",
       color = "Region", size = "Population")

anim1 <- ggplotly(anim_gg) %>%
  animation_opts(frame = 800, easing = "elastic", redraw = FALSE) %>%
  animation_button(x = 1, xanchor = "right", y = 0, yanchor = "bottom") %>%
  animation_slider(
    currentvalue = list(prefix = "YEAR ", font = list(color = "#c73e1d"))
  )
anim1
save_html(anim1, "anim1_rent_growth_years.html")

# ── 7.2 Animated scatter: Opportunity landscape by year ──────────────────────
# Reference: Slides 53-54 — Customized animation with plot_ly
cat("── 7.2 Animating View: Market Opportunity Landscape ──\n")

anim_sample2 <- anim_sample %>%
  mutate(
    hover_text = paste0("ZIP: ", zip_code,
                        "<br>MSA: ", msa_code,
                        "<br>Region: ", region,
                        "<br>Income: $", scales::comma(median_hh_income_usd),
                        "<br>Rent Growth: ", round(rent_growth, 1), "%",
                        "<br>Opp Score: ", opportunity_score)
  )

anim2 <- plot_ly(anim_sample2,
                 x = ~vacancy_rate_pct, y = ~rent_growth,
                 size = ~median_rent_usd, color = ~investment_tier,
                 colors = c("#44bba4", "#2e86ab", "#c73e1d"),
                 frame = ~Year, ids = ~zip_code,
                 text = ~hover_text, hoverinfo = "text",
                 alpha = 0.5, sizes = c(5, 200)) %>%
  add_markers() %>%
  animation_opts(frame = 1000, easing = "elastic", redraw = FALSE) %>%
  animation_button(x = 1, xanchor = "right", y = 0, yanchor = "bottom") %>%
  animation_slider(
    currentvalue = list(prefix = "YEAR ", font = list(color = "red", size = 14))
  ) %>%
  layout(title = "Vacancy Rate vs. Rent Growth — Animated by Year",
         xaxis = list(title = "Vacancy Rate (%)"),
         yaxis = list(title = "Rent Growth (%)"))
anim2
save_html(anim2, "anim2_vacancy_rent_animated.html")

# ── 7.3 Animated bar: Regional mean rent growth by year ──────────────────────
cat("── 7.3 Animating View: Regional Rent Growth Bar Race ──\n")

region_year <- anim_data %>%
  group_by(region, Year) %>%
  summarise(Avg_Growth = round(mean(rent_growth, na.rm = TRUE), 2),
            .groups = "drop")

anim3 <- plot_ly(region_year,
                 x = ~region, y = ~Avg_Growth,
                 color = ~region,
                 colors = c("#1a3a5c", "#a23b72", "#f18f01", "#44bba4"),
                 frame = ~Year,
                 type = "bar",
                 text = ~paste0(Avg_Growth, "%"),
                 textposition = "outside") %>%
  animation_opts(frame = 800, easing = "cubic-in-out", redraw = TRUE) %>%
  animation_slider(
    currentvalue = list(prefix = "Year: ", font = list(color = "#1a3a5c"))
  ) %>%
  layout(title = "Average Rent Growth by Region — Animated by Year",
         xaxis = list(title = ""),
         yaxis = list(title = "Mean Rent Growth (%)",
                      range = c(0, 14)),
         showlegend = FALSE)
anim3
save_html(anim3, "anim3_region_bar_race.html")


# =============================================================================
# PART 8: BONUS — ADVANCED INTERACTIVE DASHBOARDS
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  PART 8: ADVANCED INTERACTIVE DASHBOARDS                   ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

# ── 8.1 Multi-panel dashboard with subplot ───────────────────────────────────
cat("── 8.1 Four-Panel Dashboard ──\n")

p1 <- plot_ly(df, x = ~investment_tier,
              color = ~investment_tier,
              colors = c("#44bba4","#2e86ab","#c73e1d")) %>%
  layout(xaxis = list(title = "Tier"), yaxis = list(title = "Count"))

p2 <- plot_ly(df, x = ~home_value_usd, y = ~median_rent_usd,
              color = ~investment_tier,
              colors = c("#44bba4","#2e86ab","#c73e1d"),
              alpha = 0.3) %>%
  add_markers(size = 2) %>%
  layout(xaxis = list(title = "Home Value"), yaxis = list(title = "Rent"))

p3 <- plot_ly(df, x = ~opportunity_score, type = "histogram",
              marker = list(color = "#2e86ab")) %>%
  layout(xaxis = list(title = "Opportunity Score"), yaxis = list(title = "Count"))

p4 <- plot_ly(df, x = ~vacancy_rate_pct, y = ~opportunity_score,
              color = ~region,
              colors = c("#1a3a5c","#a23b72","#f18f01","#44bba4"),
              alpha = 0.3) %>%
  add_markers(size = 2) %>%
  layout(xaxis = list(title = "Vacancy (%)"), yaxis = list(title = "Opp Score"))

dashboard <- subplot(p1, p2, p3, p4, nrows = 2, shareX = FALSE, shareY = FALSE,
                     titleX = TRUE, titleY = TRUE) %>%
  layout(title = list(text = "MAR657 Real Estate — Interactive Dashboard",
                      font = list(size = 16)),
         showlegend = FALSE)
dashboard
save_html(dashboard, "dashboard_four_panel.html")

# ── 8.2 Linked brushing with crosstalk ───────────────────────────────────────
cat("── 8.2 Linked Brushing Dashboard ──\n")

set.seed(42)
linked_df <- df[sample(nrow(df), 800), ]
shared_data <- SharedData$new(linked_df)

linked_scatter <- plot_ly(shared_data,
                          x = ~home_value_usd, y = ~median_rent_usd,
                          color = ~investment_tier,
                          colors = c("#44bba4","#2e86ab","#c73e1d"),
                          alpha = 0.5) %>%
  add_markers() %>%
  layout(xaxis = list(title = "Home Value ($)"),
         yaxis = list(title = "Median Rent ($)"),
         dragmode = "select")

linked_bars <- plot_ly(shared_data, x = ~region) %>%
  layout(xaxis = list(title = "Region"),
         yaxis = list(title = "Count"))

linked_dashboard <- subplot(linked_scatter, linked_bars, nrows = 1,
                            widths = c(0.65, 0.35)) %>%
  layout(title = "Linked Brushing: Select Points to Filter",
         showlegend = FALSE) %>%
  highlight(on = "plotly_selected", off = "plotly_deselect",
            color = "#f18f01")
linked_dashboard
save_html(linked_dashboard, "dashboard_linked_brushing.html")


# =============================================================================
# SUMMARY: ALL HTML DELIVERABLES
# =============================================================================
cat("\n╔════════════════════════════════════════════════════════════╗")
cat("\n║  DELIVERABLES SUMMARY                                     ║")
cat("\n╚════════════════════════════════════════════════════════════╝\n\n")

html_files <- list.files(output_dir, pattern = "\\.html$", full.names = TRUE)
cat("Total interactive HTML files generated:", length(html_files), "\n\n")

cat("── INTERACTIVE BAR PLOTS ──\n")
cat("  1. bar1_property_type.html        — Single categorical variable\n")
cat("  2. bar2_tier_custom.html          — Customized color + outline\n")
cat("  3. bar3_grouped.html              — Two-variable grouped bar\n")
cat("  4. bar4_stacked.html              — Stacked bar by region\n")
cat("  5. bar5_msa_labels.html           — Bar with text labels\n")
cat("  6. bar6_prizm_opportunity.html    — Horizontal PRIZM bar\n\n")

cat("── INTERACTIVE SCATTER PLOTS ──\n")
cat("  7.  scatter1_rent_vs_value.html   — Two numerical variables\n")
cat("  8.  scatter2_alpha.html           — Alpha blending\n")
cat("  9.  scatter3_subplot.html         — Side-by-side subplot\n")
cat("  10. scatter4_color_continuous.html — Third continuous variable\n")
cat("  11. scatter5_color_factor.html    — Factor variable colors\n")
cat("  12. scatter6_color_comparison.html — Continuous vs factor\n")
cat("  13. scatter7_shapes.html          — Shape by property type\n")
cat("  14. scatter8_bubble.html          — Bubble chart (population)\n")
cat("  15. scatter9_multidim.html        — Multi-dimensional view\n\n")

cat("── INTERACTIVE LINE PLOTS ──\n")
cat("  16. line1_national_trend.html     — Dygraph: national trend\n")
cat("  17. line2_range_selector.html     — Dygraph: range selector\n")
cat("  18. line3_regional_trends.html    — Dygraph: regional trends\n")
cat("  19. line4_msa_trends.html         — Plotly: MSA line chart\n\n")

cat("── MAP PLOTS ──\n")
cat("  20. map1_opportunity_choropleth.html — State choropleth (opp)\n")
cat("  21. map2_rent_choropleth.html        — State choropleth (rent)\n")
cat("  22. map3_climate_choropleth.html     — State choropleth (risk)\n")
cat("  23. map4_leaflet_all_zips.html       — Leaflet point map\n")
cat("  24. map5_tier_a_clusters.html        — Leaflet cluster map\n")
cat("  25. map6_msa_bubbles.html            — Plotly geo bubble map\n\n")

cat("── 3D CHARTS ──\n")
cat("  26. 3d_chart1_income_walk_opp.html   — 3D: Income×Walk×Opp\n")
cat("  27. 3d_chart2_rent_vacancy_value.html — 3D: Rent×Vacancy×Value\n")
cat("  28. 3d_chart3_climate_affluence_opp.html — 3D: Climate×PRIZM×Opp\n\n")

cat("── ANIMATING VIEWS ──\n")
cat("  29. anim1_rent_growth_years.html     — Animated scatter by year\n")
cat("  30. anim2_vacancy_rent_animated.html — Animated vacancy×rent\n")
cat("  31. anim3_region_bar_race.html       — Animated bar by year\n\n")

cat("── DASHBOARDS ──\n")
cat("  32. dashboard_four_panel.html        — Four-panel subplot\n")
cat("  33. dashboard_linked_brushing.html   — Linked brushing\n\n")

cat("═══════════════════════════════════════════════════════════════\n")
cat("  Total: 33 interactive HTML visualizations\n")
cat("  All saved to:", output_dir, "/\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

cat("Session Info:\n")
sessionInfo()

cat("\n═══════════════════════════════════════════════════════════════\n")
cat("  END — MAR657 Maps & Interactive Graphs\n")
cat("  Pace University | Lubin School of Business | Spring 2026\n")
cat("═══════════════════════════════════════════════════════════════\n")
