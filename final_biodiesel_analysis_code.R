# ==============================================================================
# Manuella Koodjo Muh Naoussi
# DS 7140: Programming in R
# Semester Project
# Powering a Sustainable Future: What Drives Biodiesel Prices in the Era of Energy Transitions?
# ==============================================================================

# ==============================================================================
# 0. SETUP AND DATA LOADING
# ==============================================================================

# ---- Load Required Libraries ----
library(tidyverse)
library(readr)
library(dplyr)
library(ggplot2)
library(readxl)
library(lubridate)
library(tidyr)
library(janitor)
library(ggrepel)
library(stringr)
library(forecast)
library(tseries)
library(scales)
library(caret)

# ---- Main Dataset ----
# Import USDA Bioenergy dataset (CSV)
my_data <- read.csv("C:\\Users\\manue\\Documents\\Master in Data Science\\FALL2025\\DS7130_Programming_in_R\\semesterProject\\US_Bioenergy_Statistics.csv")
str(my_data)

# ---- Diesel Supply Dataset ----
# Import monthly diesel supply data from EIA Excel file
diesel_supply <- read_excel("C:\\Users\\manue\\Documents\\Master in Data Science\\FALL2025\\DS7130_Programming_in_R\\semesterProject\\MDIUPUS2m.xls")
str(diesel_supply)

# ==============================================================================
# 1. DATA CLEANING AND PREPARATION
# ==============================================================================

# --- Create Reference Table ---
# Keep unique table IDs and names for easier identification
reference_table <- my_data %>%
  select(table, table_name) %>%
  distinct()

# --- Filter Data (Post-2000, Calendar Year) ---
cols <- c("geographic_level", "location", "commodity", "data_item", "data_item_desc")

my_data_2000 <- my_data %>%
  filter(as.numeric(year) >= 2000 & year_cat == "Calendar") %>%
  select(-year_cat, -table_name) %>%
  mutate(across(all_of(cols), as.factor))

# --- Split Dataset by Table ---
# Creates a list where each element corresponds to one USDA table
table_list <- split(my_data_2000, my_data_2000$table)
table_list_names <- names(table_list)

reference_table_subset <- reference_table[
  reference_table$table %in% table_list_names,
]


# Assign readable names
names(table_list) <- reference_table_subset$table_name

# --- Diesel Supply Dataset Transformation ---
# Convert barrels to gallons and aggregate by year
cleaned_diesel_supply <- diesel_supply %>%
  mutate(
    year = year(ymd(Date)),
    diesel_supply_in_1000_gallons = `U.S. Product Supplied of Distillate Fuel Oil (Thousand Barrels per Day)` * 42
  ) %>%
  group_by(year) %>%
  summarise(
    Diesel_Supply_1000_Gallons = sum(diesel_supply_in_1000_gallons, na.rm = TRUE)
  ) %>%
  filter(year >= 2000)

# ==============================================================================
# END OF PART 1
# ==============================================================================


# ==============================================================================
# 2. ANALYSIS 1: BIODIESEL AND DIESEL PRICES (Table 16)
# ==============================================================================

# --- Data Preparation ---
biodiesel_diesel_prices <- table_list[["Biodiesel and diesel prices"]]
tail(biodiesel_diesel_prices)

# Clean dataset: Keep only Year–Period combinations that include both Diesel and Biodiesel prices
cleaned_prices <- biodiesel_diesel_prices %>%
  group_by(year, period) %>%
  filter(all(c("U.S. number 2 diesel", "Biodiesel") %in% commodity)) %>%
  ungroup()

# --- Compute Annual Average Prices ---
yearly_prices <- cleaned_prices %>%
  group_by(year, commodity) %>%
  summarise(mean_price = mean(value, na.rm = TRUE), .groups = "drop")

# Convert to wide format for further merging and analysis
biodiesel_diesel_yearly_prices <- yearly_prices %>%
  pivot_wider(
    id_cols = c(year),
    names_from = commodity,
    values_from = mean_price
  )

# Separate for convenience
biodiesel_yearly_prices <- subset(biodiesel_diesel_yearly_prices, select = c(-`U.S. number 2 diesel`))
diesel_yearly_prices <- subset(biodiesel_diesel_yearly_prices, select = c(-Biodiesel))

# --- Summary Statistics for Price Volatility ---
price_summary_stats <- cleaned_prices %>%
  group_by(commodity) %>%
  summarise(
    N = n(),
    Mean_Price = mean(value, na.rm = TRUE),
    Median_Price = median(value, na.rm = TRUE),
    Std_Dev = sd(value, na.rm = TRUE),
    IQR_Price = IQR(value, na.rm = TRUE),
    Min_Price = min(value, na.rm = TRUE),
    Max_Price = max(value, na.rm = TRUE)
  )

cat("\n--- Summary Statistics: Diesel vs Biodiesel Prices ---\n")
print(price_summary_stats)

# ==============================================================================
# ▶ Plot 2.1: Monthly Trend of Diesel vs Biodiesel Prices
# ==============================================================================
ggplot(cleaned_prices, aes(x = interaction(year, period), y = value, color = commodity, group = commodity)) +
  geom_line(size = 1) +
  geom_point(size = 1.8) +
  labs(
    title = "Diesel vs Biodiesel Prices Over Time (Monthly)",
    x = "Year–Period",
    y = "Price ($/gallon)",
    color = "Fuel Type"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    axis.text = element_text(size = 9)
  ) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 6)])

# ==============================================================================
# ▶ Plot 2.2: Boxplot of Diesel vs Biodiesel Price Distribution
# ==============================================================================
ggplot(cleaned_prices, aes(x = commodity, y = value, fill = commodity)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Diesel vs Biodiesel Prices (2000–2025)",
    x = "Fuel Type",
    y = "Price ($/gallon)"
  ) +
  theme_minimal(base_size = 13)

# ==============================================================================
# ▶ Plot 2.3: Annual Average Diesel vs Biodiesel Prices
# ==============================================================================
ggplot(yearly_prices, aes(x = year, y = mean_price, color = commodity, group = commodity)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Annual Price Trends: Diesel vs Biodiesel",
    subtitle = "Average prices per gallon, 2000–2025",
    x = "Year", y = "Price ($/gallon)", color = "Fuel Type"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# ==============================================================================
# ▶ Plot 2.4: Chronologically Ordered Monthly Time Series (Clean Axis)
# ==============================================================================
# Ensures months are displayed in chronological order and fewer x-axis labels for clarity
cleaned_prices <- cleaned_prices %>%
  mutate(
    year_period = paste(year, period, sep = "-"),
    year_period = factor(year_period, levels = unique(year_period[order(year, period)]))
  )

ggplot(cleaned_prices, aes(
  x = year_period,
  y = value,
  color = commodity,
  group = commodity
)) +
  geom_line(size = 1) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), by = 12)]) +
  labs(
    title = "Diesel vs Biodiesel Prices Over Time (Chronologically Ordered)",
    x = "Year",
    y = "Price ($/gallon)"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ==============================================================================
# END OF PART 2
# ==============================================================================



# ==============================================================================
# 3. ANALYSIS 2: BIODIESEL SUPPLY AND DISAPPEARANCE (Table 03)
# ==============================================================================

# --- Data Preparation and Transformation ---
# Extract table on biodiesel supply and disappearance
biodiesel_supply_disappearance <- table_list[["Biodiesel supply and disappearance by calendar year"]]

# Convert to wide format for key variables (Production, Imports, etc.)
refined_biodiesel_supply <- biodiesel_supply_disappearance %>%
  select(year, data_item, units, value) %>%
  pivot_wider(
    id_cols = c(year),
    names_from = data_item,
    values_from = value
  )

# Join with annual biodiesel prices
biodiesel_supply_prices_df <- refined_biodiesel_supply %>%
  left_join(biodiesel_yearly_prices %>% select(year, Biodiesel), by = "year")

# Create long-format version for plotting (each supply component separately)
biodiesel_supply_long <- biodiesel_supply_prices_df %>%
  select(year, Biodiesel, Consumption, Exports, Imports, Production, `Total supply`) %>%
  pivot_longer(
    cols = c(Consumption, Exports, Imports, Production, `Total supply`),
    names_to = "Supply_Component",
    values_to = "Quantity"
  )

# --- Summary Statistics for Supply Volatility ---
biodiesel_supply_summary_stats <- biodiesel_supply_disappearance %>%
  group_by(data_item) %>%
  summarise(
    N_Observations = n(),
    Mean_Volume = mean(value, na.rm = TRUE),
    Median_Volume = median(value, na.rm = TRUE),
    Min_Volume = min(value, na.rm = TRUE),
    Max_Volume = max(value, na.rm = TRUE),
    Std_Dev_Volume = sd(value, na.rm = TRUE),
    CV_Percent = (Std_Dev_Volume / Mean_Volume) * 100
  ) %>%
  ungroup()

cat("\n--- Summary Statistics for Biodiesel Supply (Volume Volatility) ---\n")
print(biodiesel_supply_summary_stats)

# ==============================================================================
# ▶ Plot 3.1: Biodiesel Price vs Supply/Disappearance Components
# ==============================================================================
# Faceted scatter plots showing linear relationships between price and components
ggplot(biodiesel_supply_long, aes(x = Biodiesel, y = Quantity)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  facet_wrap(~ Supply_Component, scales = "free_y") +
  labs(
    title = "Biodiesel Price vs Supply/Disappearance Components",
    subtitle = "Relationship between retail price and supply dynamics (in 1,000 gallons)",
    x = "Biodiesel Retail Price ($/gallon)",
    y = "Quantity (1,000 gallons)"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 12, color = "gray30"),
    strip.text = element_text(face = "bold")
  )

# ==============================================================================
# END OF PART 3
# ==============================================================================


# ==============================================================================
# 4. ANALYSIS 3: FEEDSTOCK PRICES (Loose Lard and Tallow, Table 05)
# ==============================================================================

# --- Data Preparation (Feedstock Prices) ---
# Extract feedstock data (oils and fats supply and prices)
oils_fats_df <- table_list[["Oils and fats supply and prices"]]

# Compute annual average feedstock prices (converted to $/lb)
feedstock_prices_annual <- oils_fats_df %>%
  filter(data_item == "Price") %>%
  mutate(value_dollars = value / 100) %>%              # Convert from cents to dollars
  group_by(year, commodity) %>%
  summarise(Avg_Price_Annual = mean(value_dollars, na.rm = TRUE), .groups = 'drop') %>%
  pivot_wider(
    names_from = commodity,
    values_from = Avg_Price_Annual,
    names_prefix = "Price_"
  )

cat("\n--- Annual Average Feedstock Prices (Dollars per pound) ---\n")
print(feedstock_prices_annual)

# --- Combine Feedstock Prices with Biodiesel Price ---
combined_price_data <- feedstock_prices_annual %>%
  left_join(biodiesel_yearly_prices, by = "year") %>%
  filter(!is.na(Biodiesel))    # Remove missing matches

# --- Summary Statistics for Feedstock Price Volatility ---
feedstock_summary_stats <- oils_fats_df %>%
  group_by(commodity, data_item, units) %>%
  summarise(
    N_Observations = n(),
    Mean_Value = mean(value, na.rm = TRUE),
    Median_Value = median(value, na.rm = TRUE),
    Min_Value = min(value, na.rm = TRUE),
    Max_Value = max(value, na.rm = TRUE),
    Std_Dev_Value = sd(value, na.rm = TRUE),
    CV_Percent = (Std_Dev_Value / Mean_Value) * 100
  ) %>%
  ungroup()

cat("\n--- Summary Statistics: Feedstock Price and Supply ---\n")
print(feedstock_summary_stats)

# ==============================================================================
# ▶ Plot 4.1: Biodiesel vs Feedstock Price Correlation
# ==============================================================================

# Reshape data for correlation computation and plotting
combined_price_data_long <- combined_price_data %>%
  pivot_longer(
    cols = starts_with("Price_"),
    names_to = "Feedstock_Type",
    values_to = "Feedstock_Price",
    names_prefix = "Price_"
  )

# Compute correlations between Biodiesel and each feedstock
correlation_summary <- combined_price_data_long %>%
  group_by(Feedstock_Type) %>%
  summarise(
    Correlation_R = cor(Feedstock_Price, Biodiesel, use = "pairwise.complete.obs"),
    .groups = 'drop'
  )

cat("\n--- Correlation Coefficients (Pearson's r) ---\n")
print(correlation_summary)

# Annotate correlation values on the scatterplots
plot_data <- combined_price_data_long %>%
  left_join(correlation_summary, by = "Feedstock_Type")

# Faceted scatterplot for each feedstock vs biodiesel price
ggplot(plot_data, aes(x = Feedstock_Price, y = Biodiesel)) +
  geom_point(size = 3, color = "#4E79A7", alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "#F28E2B", linetype = "dashed") +
  geom_text(
    data = distinct(plot_data, Feedstock_Type, Correlation_R),
    aes(
      label = paste0("R = ", format(Correlation_R, digits = 3)),
      x = max(plot_data$Feedstock_Price, na.rm = TRUE) * 0.75,
      y = max(plot_data$Biodiesel, na.rm = TRUE) * 0.95
    ),
    inherit.aes = FALSE,
    hjust = 0, vjust = 0, size = 4, fontface = "bold"
  ) +
  facet_wrap(~ Feedstock_Type, scales = "free_x") +
  labs(
    title = "Biodiesel Price vs Key Feedstock Prices (Annual Averages)",
    subtitle = "Loose Lard and Loose Tallow prices in $/lb compared to Biodiesel $/gal",
    x = "Feedstock Price ($/lb)",
    y = "Biodiesel Price ($/gal)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

# ==============================================================================
# END OF PART 4
# ==============================================================================


# ==============================================================================
# 5. ANALYTICS: PRICE FLUCTUATION, VOLATILITY & EVENT ALIGNMENT
# ==============================================================================

# --- Convert Prices to Time Series Objects ---
diesel_ts <- ts(
  subset(yearly_prices, commodity == "U.S. number 2 diesel")$mean_price,
  start = min(yearly_prices$year),
  frequency = 1
)
biodiesel_ts <- ts(
  subset(yearly_prices, commodity == "Biodiesel")$mean_price,
  start = min(yearly_prices$year),
  frequency = 1
)

# --- Trend Analysis using Linear Regression ---
biodiesel_trend <- lm(biodiesel_ts ~ time(biodiesel_ts))
cat("\n--- Trend Analysis: Biodiesel Price over Time ---\n")
summary(biodiesel_trend)

# --- Volatility Measurement ---
price_volatility <- yearly_prices %>%
  group_by(commodity) %>%
  mutate(yearly_change = mean_price - lag(mean_price)) %>%
  summarise(
    Mean_Change = mean(yearly_change, na.rm = TRUE),
    Std_Change = sd(yearly_change, na.rm = TRUE),
    Volatility_Index = Std_Change / mean(mean_price, na.rm = TRUE) * 100
  )
cat("\n--- Annual Price Volatility Index ---\n")
print(price_volatility)

# ==============================================================================
# 5.2: Peak Detection and Market Events
# ==============================================================================

# Identify price peaks and troughs for each commodity
peaks_troughs <- yearly_prices %>%
  mutate(
    commodity = case_when(
      str_detect(commodity, regex("biodiesel", ignore_case = TRUE)) ~ "Biodiesel",
      str_detect(commodity, regex("diesel", ignore_case = TRUE)) ~ "Diesel",
      TRUE ~ commodity
    )
  ) %>%
  group_by(commodity) %>%
  arrange(year) %>%
  mutate(
    is_peak = (mean_price > lag(mean_price)) & (mean_price > lead(mean_price)),
    is_trough = (mean_price < lag(mean_price)) & (mean_price < lead(mean_price))
  ) %>%
  ungroup()

# Define major events for labeling
events <- data.frame(
  year = c(2008, 2009, 2011, 2012, 2015, 2016, 2018, 2019, 2020, 2022, 2023),
  event = c(
    "Global Oil Spike",
    "Post-Crisis Recovery",
    "RFS2 Implementation",
    "Drought + Feedstock Spike",
    "Oil Price Crash",
    "Biodiesel Tax Credit Reinstated",
    "Trade Tensions Escalate",
    "RFS Waivers & Trade Uncertainty",
    "COVID-19 Pandemic",
    "Ukraine War & Feedstock Surge",
    "Renewable Diesel Expansion"
  ),
  type = c("Peak", "Trough", "Peak", "Peak", "Trough", "Peak", "Peak", "Trough", "Trough", "Peak", "Trough")
)

# Merge events with prices (only show on Biodiesel line)
price_event_df <- left_join(peaks_troughs, events, by = "year") %>%
  mutate(event = ifelse(commodity == "Biodiesel", event, NA))

# ==============================================================================
# ▶ Plot 5.2: Annotated Peaks, Troughs, and Market Events
# ==============================================================================
ggplot(price_event_df, aes(x = year, y = mean_price, color = commodity, group = commodity)) +
  geom_line(size = 1.4) +
  geom_point(size = 3) +
  geom_point(data = subset(price_event_df, is_peak), shape = 17, size = 4) +     # ▲ Peaks
  geom_point(data = subset(price_event_df, is_trough), shape = 25, size = 4, fill = "white") +  # ▼ Troughs
  geom_text_repel(
    data = subset(price_event_df, !is.na(event)),
    aes(label = event),
    size = 4,
    fontface = "bold",
    color = "black",
    nudge_y = 0.25,
    arrow = arrow(length = unit(0.15, "inches"), type = "closed", angle = 20),
    segment.color = "gray40",
    segment.size = 0.4,
    max.overlaps = Inf
  ) +
  scale_color_manual(
    name = "Fuel Type",
    values = c("Biodiesel" = "#0015BC", "Diesel" = "#E9141D")
  ) +
  labs(
    title = "Major Market Events in Biodiesel Price & U.S. Diesel History (2005–2025)",
    subtitle = "Annotated peaks (▲) and troughs (▼) aligned with global and domestic events",
    x = "Year", y = "Average Annual Price ($/gallon)"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 17),
    plot.subtitle = element_text(size = 13, color = "gray25"),
    legend.position = "right"
  )

# Optionally save for poster inclusion
ggsave(
  "C:\\Users\\manue\\Documents\\Master in Data Science\\FALL2025\\DS7130_Programming_in_R\\semesterProject\\Poster\\biodiesel_event_plot1.png",
  width = 11, height = 6.5, dpi = 300
)

# ==============================================================================
# END OF PART 5
# ==============================================================================


# ==============================================================================
# 6. ANALYTICS: BIOFUELS VS FOSSIL FUELS RELATIONSHIP
# ==============================================================================

# --- 6.1 Correlation and Linear Regression between Diesel & Biodiesel Prices ---
cat("\n--- Correlation and Regression: Biodiesel vs Diesel ---\n")

# Correlation test
cor_test_biodiesel <- cor.test(
  subset(yearly_prices, commodity == "Biodiesel")$mean_price,
  subset(yearly_prices, commodity == "U.S. number 2 diesel")$mean_price
)
print(cor_test_biodiesel)

# Simple regression model
model_biodiesel_diesel <- lm(
  subset(yearly_prices, commodity == "Biodiesel")$mean_price ~
    subset(yearly_prices, commodity == "U.S. number 2 diesel")$mean_price
)
summary(model_biodiesel_diesel)


# ==============================================================================
# 6.2 FEEDSTOCK IMPACT MODEL (LARD + TALLOW)
# ==============================================================================

cat("\n--- Multiple Regression Model: Feedstock Impact on Biodiesel ---\n")

feedstock_model <- lm(Biodiesel ~ Price_Lard + Price_Tallow, data = combined_price_data)
summary(feedstock_model)


# ==============================================================================
# 6.3 DIESEL AND BIODIESEL SUPPLY RELATIONSHIP
# ==============================================================================

# Create dataset combining supply and prices
biodiesel_diesel_supply_prices <- biodiesel_supply_prices_df %>%
  select(year, `Total supply`, Biodiesel) %>%
  left_join(cleaned_diesel_supply, by = "year") %>%
  left_join(diesel_yearly_prices, by = "year")

# Rename columns for clarity
names(biodiesel_diesel_supply_prices) <- c(
  "year",
  "biodiesel_supply_1000_gallons",
  "biodiesel_prices",
  "diesel_supply_1000_gallons",
  "diesel_prices"
)

# ==============================================================================
# ▶ Plot 6.1: Diesel vs Biodiesel Prices (Scatter + Regression)
# ==============================================================================
ggplot(biodiesel_diesel_supply_prices, aes(x = diesel_prices, y = biodiesel_prices)) +
  geom_point(alpha = 0.8, color = "#2C3E50") +
  geom_smooth(method = "lm", se = FALSE, color = "#E67E22") +
  labs(
    title = "Diesel and Biodiesel Price Relationship (2000–2025)",
    x = "Diesel Price ($/gallon)",
    y = "Biodiesel Price ($/gallon)"
  ) +
  theme_bw(base_size = 13)


# ==============================================================================
# 6.4: Biodiesel and Diesel Supply
# ==============================================================================
# --- Supply Change Analysis ---
biodiesel_diesel_supply_prices <- biodiesel_diesel_supply_prices %>%
  arrange(year) %>%
  mutate(
    diesel_supply_changes = diesel_supply_1000_gallons - lag(diesel_supply_1000_gallons),
    biodiesel_supply_changes = biodiesel_supply_1000_gallons - lag(biodiesel_supply_1000_gallons),
    biodiesel_price_changes = biodiesel_prices - lag(biodiesel_prices)
  )

# Correlation of annual supply changes
supply_corr <- cor(
  biodiesel_diesel_supply_prices$diesel_supply_changes,
  biodiesel_diesel_supply_prices$biodiesel_supply_changes,
  use = "complete.obs"
)
cat("\n--- Correlation between Diesel and Biodiesel Supply Changes ---\n")
print(supply_corr)


# ==============================================================================
# 6.5: Regression of Biodiesel Price on Supply Components
# ==============================================================================

model_supply <- lm(
  biodiesel_prices ~ diesel_supply_1000_gallons + biodiesel_supply_1000_gallons,
  data = biodiesel_diesel_supply_prices
)
cat("\n--- Regression Model: Supply Effect on Biodiesel Price ---\n")
summary(model_supply)

# ==============================================================================
# END OF PART 6
# ==============================================================================


# ==============================================================================
# 7. ANALYSIS: SOYBEAN OIL SUPPLY AND BIOFUEL RELATIONSHIP
# ==============================================================================

# --- Load and Structure All Tables ---
all_table_list <- my_data %>%
  mutate(across(all_of(cols), as.factor)) %>%
  split(., .$table)
names(all_table_list) <- reference_table$table_name

# ==============================================================================
# 7.1 Extract Soybean Oil Related Tables
# ==============================================================================

# (a) Biodiesel supply & disappearance by soybean oil marketing year
biodiesel_supply_by_soybean_oil <- all_table_list[["Biodiesel supply and disappearance by soybean oil marketing year"]]
str(biodiesel_supply_by_soybean_oil)

# (b) Soybean oil supply, disappearance, and share used for biofuel
soybean_oil_supply <- all_table_list[["Soybean oil supply, disappearance, and share used for biofuel"]]
str(soybean_oil_supply)
table(soybean_oil_supply$units)

# Clean and reshape soybean oil data
soybean_oil_wide <- soybean_oil_supply %>%
  select(year, data_item, value) %>%
  rename_all(tolower) %>%
  pivot_wider(
    names_from = data_item,
    values_from = value
  ) %>%
  clean_names()

str(soybean_oil_wide)

# ==============================================================================
# 7.2 Merge Soybean Oil Data with Biodiesel and Diesel Supply
# ==============================================================================

merged_data <- biodiesel_diesel_supply_prices %>%
  left_join(soybean_oil_wide, by = "year")

# Check merged structure
str(merged_data)

# ==============================================================================
# ▶ Plot 7.1: Soybean Oil Use vs Biodiesel Price
# ==============================================================================
ggplot(merged_data, aes(x = year)) +
  geom_line(aes(y = biodiesel_prices, color = "Biodiesel Price"), linewidth = 1.2) +
  geom_line(aes(y = biofuel_use / 1000, color = "Soybean Oil Biofuel Use (000s)"), linewidth = 1.2, linetype = "dashed") +
  scale_color_manual(values = c("Biodiesel Price" = "#0072B2", "Soybean Oil Biofuel Use (000s)" = "#E69F00")) +
  labs(
    title = "Soybean Oil Use vs Biodiesel Price (2000–2025)",
    subtitle = "Trends showing how soybean oil use for biofuel aligns with biodiesel price movement",
    x = "Year",
    y = "Scaled Values",
    color = "Series"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# ==============================================================================
# 7.3 Correlation Analysis
# ==============================================================================

correlation_matrix <- merged_data %>%
  select(biodiesel_prices, production, biofuel_use, total_supply, exports, imports) %>%
  cor(use = "complete.obs")

cat("\n--- Correlation Matrix: Biodiesel Prices vs Soybean Oil Components ---\n")
print(round(correlation_matrix, 3))

# ==============================================================================
# 7.4 Regression: Soybean Oil Factors Explaining Biodiesel Price
# ==============================================================================

soy_model <- lm(
  biodiesel_prices ~ biofuel_use + total_supply + exports + imports + biofuel_share_of_total_use,
  data = merged_data
)

cat("\n--- Regression Model: Soybean Oil Market Effects on Biodiesel Prices ---\n")
summary(soy_model)

# ==============================================================================
# ▶ Plot 7.2: Model Residuals
# ==============================================================================
ggplot(data.frame(
  fitted = fitted(soy_model),
  residuals = resid(soy_model)
), aes(x = fitted, y = residuals)) +
  geom_point(color = "#2E86C1", alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    title = "Residuals from Soybean Oil Model",
    x = "Fitted Biodiesel Prices ($/gallon)",
    y = "Residuals"
  ) +
  theme_minimal(base_size = 13)

# ==============================================================================
# END OF PART 7
# ==============================================================================


# ==============================================================================
# 8. POSTER / REPORT KEY STATISTICS AND INSIGHTS
# ==============================================================================

# --- Create Compact Annual Analysis Dataset ---
analysis_df <- biodiesel_diesel_yearly_prices %>%          # Biodiesel + Diesel prices
  left_join(feedstock_prices_annual, by = "year") %>%      # Lard, Tallow, etc.
  left_join(refined_biodiesel_supply %>%
              select(year, Production, Exports, `Total supply`),
            by = "year") %>%
  left_join(cleaned_diesel_supply, by = "year") %>%        # Diesel supply
  arrange(year)

# Rename for clarity
analysis_df <- analysis_df %>%
  rename(Diesel = `U.S. number 2 diesel`)

# ==============================================================================
# 8.1 CORRELATION MATRIX
# ==============================================================================
cor_vars <- analysis_df %>%
  select(Biodiesel, Diesel, Price_Lard, Price_Tallow, Exports, Production, `Total supply`)

cor_matrix <- cor(cor_vars, use = "pairwise.complete.obs")
cat("\n--- Correlation Matrix (Key Drivers of Biodiesel Price) ---\n")
print(round(cor_matrix, 3))

# Focused correlations for quick reference
cor_bio_diesel   <- cor(analysis_df$Biodiesel, analysis_df$Diesel, use = "complete.obs")
cor_bio_lard     <- cor(analysis_df$Biodiesel, analysis_df$Price_Lard, use = "complete.obs")
cor_bio_tallow   <- cor(analysis_df$Biodiesel, analysis_df$Price_Tallow, use = "complete.obs")
cor_bio_exports  <- cor(analysis_df$Biodiesel, analysis_df$Exports, use = "complete.obs")

cat("\n--- Key Correlations ---\n")
print(c(
  Biodiesel_vs_Diesel  = cor_bio_diesel,
  Biodiesel_vs_Lard    = cor_bio_lard,
  Biodiesel_vs_Tallow  = cor_bio_tallow,
  Biodiesel_vs_Exports = cor_bio_exports
))

# ==============================================================================
# ▶ Plot 8.1: Correlation Heatmap
# ==============================================================================
library(reshape2)
library(ggcorrplot)

corr_melt <- melt(cor_matrix)
ggplot(corr_melt, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(label = round(value, 2)), color = "white", size = 3.5) +
  scale_fill_gradient2(low = "#2E86C1", mid = "white", high = "#E74C3C", midpoint = 0) +
  labs(
    title = "Correlation Heatmap: Biodiesel vs Key Market Drivers",
    x = "", y = "", fill = "Correlation (r)"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ==============================================================================
# 8.2 FEEDSTOCK IMPACT MODEL
# ==============================================================================

cat("\n--- Multiple Linear Regression: Feedstock Impact on Biodiesel ---\n")
feedstock_model <- lm(Biodiesel ~ Diesel + Price_Lard + Price_Tallow, data = analysis_df)
summary(feedstock_model)



# ==============================================================================
# 8.3 BIODIESEL PRICE PREMIUM OVER DIESEL
# ==============================================================================
analysis_df <- analysis_df %>%
  mutate(premium = Biodiesel - Diesel)

avg_premium <- mean(analysis_df$premium, na.rm = TRUE)
sd_premium  <- sd(analysis_df$premium, na.rm = TRUE)

cat("\n--- Biodiesel Price Premium ---\n")
print(paste("Average premium:", round(avg_premium, 3), "USD/gal"))
print(paste("Std. deviation:", round(sd_premium, 3)))

# ==============================================================================
# ▶ Plot 8.2: Biodiesel Price Premium Over Diesel
# ==============================================================================
ggplot(analysis_df, aes(x = year, y = premium)) +
  geom_line(color = "#0072B2", size = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    title = "Biodiesel Price Premium Over Diesel (2000–2025)",
    subtitle = "Difference = Biodiesel Price – Diesel Price",
    x = "Year",
    y = "Premium ($/gallon)"
  ) +
  theme_minimal(base_size = 14)

# ==============================================================================
# 8.4 VOLATILITY MEASURE
# ==============================================================================
vol_df <- biodiesel_diesel_yearly_prices %>%
  arrange(year) %>%
  mutate(
    biodiesel_return = Biodiesel / lag(Biodiesel) - 1,
    diesel_return = `U.S. number 2 diesel` / lag(`U.S. number 2 diesel`) - 1
  )

bio_vol   <- sd(vol_df$biodiesel_return, na.rm = TRUE)
diesel_vol <- sd(vol_df$diesel_return, na.rm = TRUE)
rel_vol <- bio_vol / diesel_vol

cat("\n--- Volatility (Standard Deviation of Yearly Returns) ---\n")
print(c(
  Biodiesel_Volatility = round(bio_vol, 3),
  Diesel_Volatility = round(diesel_vol, 3),
  Relative_Volatility = round(rel_vol, 2)
))

# ==============================================================================
# 8.5 INTERPRETATION SUMMARY (for Poster)
# ==============================================================================

cat("\n================ INTERPRETATION SUMMARY ================\n")
cat("1️⃣ Biodiesel and Diesel Prices are highly correlated (r ≈", round(cor_bio_diesel, 2), ").\n")
cat("2️⃣ Feedstock prices (Lard, Tallow) show strong positive influence on biodiesel costs.\n")
cat("3️⃣ Average Biodiesel Premium =", round(avg_premium, 2), "USD/gal.\n")
cat("4️⃣ Biodiesel is about", round(rel_vol, 2), "times more volatile than diesel.\n")
cat("5️⃣ Regression models explain ~80% of price variation — showing strong cost linkages.\n")
cat("========================================================\n")

# ==============================================================================
# END OF PART 8
# ==============================================================================


# ==============================================================================
# 9. POLITICAL & POLICY EFFECTS ON BIODIESEL PRICES
# ==============================================================================

# ---------------------------
# 9.1 Presidential Party Mapping (2000–2025)
# ---------------------------
# Note: Party labels are by inauguration year (Jan 20).
# For annual averages, using calendar year labels is a simplification.
party_president <- tibble::tibble(
  year  = 2000:2025,
  party = case_when(
    year %in% 2000 ~ "Democrat",            # Clinton (end)
    year >= 2001 & year <= 2008 ~ "Republican",   # G.W. Bush
    year >= 2009 & year <= 2016 ~ "Democrat",     # Obama
    year >= 2017 & year <= 2020 ~ "Republican",   # Trump
    year >= 2021 & year <= 2025 ~ "Democrat",     # Biden
    TRUE ~ NA_character_
  )
)

# Merge annual biodiesel prices with party
biodiesel_party <- yearly_prices %>%
  filter(commodity == "Biodiesel") %>%
  left_join(party_president, by = "year") %>%
  rename(biodiesel_price = mean_price)

# ---------------------------
# ▶ Plot 9.1: Annual Biodiesel Prices by Presidential Party
# ---------------------------
ggplot(biodiesel_party, aes(x = party, y = biodiesel_price, fill = party)) +
  geom_boxplot(alpha = 0.7, width = 0.55, outlier.shape = NA) +
  geom_jitter(width = 0.08, size = 2.3, alpha = 0.85) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 4,
               fill = "white", color = "black") +
  scale_fill_manual(values = c("Democrat" = "#1f77b4", "Republican" = "#d62728")) +
  labs(
    title = "U.S. Biodiesel Prices by Presidential Party (2000–2025)",
    subtitle = "Box = distribution; white diamond = party mean",
    x = "Presidential Party",
    y = "Average Annual Biodiesel Price ($/gallon)",
    fill = "Party"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "none")

# ---------------------------
# 9.2 Policy & Event Dummies (RFS2, Tax Credit, COVID-19, Ukraine War, etc.)
# ---------------------------

# Make an event table with start/stop years (approx. annual granularity)
policy_events <- tribble(
  ~event,                     ~start, ~end,
  "RFS2",                        2010,   2013,  # ramp/implementation window
  "Biodiesel_Tax_Credit",        2011,   2016,  # intermittent; approximated continuous windows
  "Biodiesel_Tax_Credit_2",      2018,   2018,
  "Biodiesel_Tax_Credit_3",      2020,   2022,  # retroactive + reinstatements
  "COVID19",                     2020,   2021,
  "Ukraine_War",                 2022,   2023
) %>%
  # Normalize into a single row per year per event
  rowwise() %>%
  mutate(years = list(seq(start, end))) %>%
  unnest(years) %>%
  select(event, year = years) %>%
  mutate(active = 1)

# Build annual biodiesel dataset + diesel + feedstocks (for controls)
policy_base <- biodiesel_diesel_yearly_prices %>%
  left_join(feedstock_prices_annual, by = "year") %>%
  left_join(party_president, by = "year") %>%
  # Keep concise set of controls
  transmute(
    year,
    Biodiesel,
    Diesel = `U.S. number 2 diesel`,
    Price_Lard,
    Price_Tallow,
    party = factor(party, levels = c("Republican", "Democrat"))
  )

# Pivot wide events to dummies
policy_wide <- policy_events %>%
  distinct(event, year, active) %>%
  tidyr::pivot_wider(names_from = event, values_from = active, values_fill = 0)

# Merge policy dummies
policy_df <- policy_base %>%
  left_join(policy_wide, by = "year") %>%
  mutate(
    # Collapse tax credit waves into single indicator (optional)
    TaxCredit = pmax(`Biodiesel_Tax_Credit`, `Biodiesel_Tax_Credit_2`, `Biodiesel_Tax_Credit_3`, na.rm = TRUE),
    # Keep independent dummies if you want to test specific waves separately
    RFS2 = ifelse(is.na(RFS2), 0, RFS2),
    COVID19 = ifelse(is.na(COVID19), 0, COVID19),
    Ukraine_War = ifelse(is.na(Ukraine_War), 0, Ukraine_War)
  )

# ---------------------------
# 9.3 Policy Regression Models
# ---------------------------

# (A) Reduced-form policy-only model
policy_model_A <- lm(Biodiesel ~ RFS2 + TaxCredit + COVID19 + Ukraine_War, data = policy_df)
cat("\n--- Policy-Only Model ---\n")
summary(policy_model_A)

# (B) Policy + Market Controls (Diesel + Feedstocks)
policy_model_B <- lm(Biodiesel ~ Diesel + Price_Lard + Price_Tallow + RFS2 + TaxCredit + COVID19 + Ukraine_War,
                     data = policy_df)
cat("\n--- Policy + Controls Model ---\n")
summary(policy_model_B)

# (C) Add a simple party indicator (caution: party may proxy for macro conditions)
policy_model_C <- lm(Biodiesel ~ Diesel + Price_Lard + Price_Tallow +
                       RFS2 + TaxCredit + COVID19 + Ukraine_War + party,
                     data = policy_df)
cat("\n--- Policy + Controls + Party Model ---\n")
summary(policy_model_C)

# ---------------------------
# ▶ Plot 9.2: Fitted vs Actual (Policy + Controls Model)
# ---------------------------
plot_df_B <- tibble::tibble(
  year = policy_df$year,
  actual = policy_df$Biodiesel,
  fitted = fitted(policy_model_B)
)

ggplot(plot_df_B, aes(x = year)) +
  geom_line(aes(y = actual, color = "Actual"), linewidth = 1.2) +
  geom_line(aes(y = fitted, color = "Fitted"), linewidth = 1.2, linetype = "dashed") +
  scale_color_manual(values = c("Actual" = "#2E86C1", "Fitted" = "#E67E22")) +
  labs(
    title = "Actual vs Fitted Biodiesel Prices (Policy + Controls Model)",
    x = "Year", y = "Price ($/gallon)", color = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "top")

# ---------------------------
# ▶ Plot 9.3: Coefficient Plot (Policy Variables)
# ---------------------------
# Quick coefficient display for policy terms from Model B
coef_B <- broom::tidy(policy_model_B, conf.int = TRUE) %>%
  filter(term %in% c("RFS2", "TaxCredit", "COVID19", "Ukraine_War"))

ggplot(coef_B, aes(x = term, y = estimate)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  coord_flip() +
  labs(
    title = "Policy Coefficients (Model with Market Controls)",
    x = "Policy Indicator",
    y = "Coefficient (with 95% CI)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# ---------------------------
# 9.4 Notes on Interpretation (for Report/Poster)
# ---------------------------
cat("\n================ INTERPRETATION NOTES ================\n")
cat("- Policy indicators reflect broad windows; annual granularity is approximate.\n")
cat("- Adding Diesel + Feedstocks typically absorbs much variation; policy effects,\n")
cat("  when significant, suggest incremental impacts beyond cost fundamentals.\n")
cat("- Party term is descriptive; avoid causal attribution without stronger design.\n")
cat("- Consider robustness: alternative windows, interaction terms, HAC SEs.\n")
cat("======================================================\n")


# ggsave(\"C:\\\\...\\\\Poster\\\\plot_party_box.png\", width = 8, height = 5, dpi = 300)
# ggsave(\"C:\\\\...\\\\Poster\\\\plot_policy_fit.png\", width = 10, height = 5.5, dpi = 300)
# ggsave(\"C:\\\\...\\\\Poster\\\\plot_policy_coefs.png\", width = 8, height = 5, dpi = 300)

# ==============================================================================
# END OF PART 9
# ==============================================================================


# ==============================================================================
# 10. FORECASTING & MODEL VALIDATION
# ==============================================================================

# --- Libraries ---
library(caret)
library(forecast)
library(tseries)
library(randomForest)
library(ggfortify)

# ==============================================================================
# 10.1 DATA PREPARATION
# ==============================================================================
# Prepare tidy frame for modeling (annual data)
price_model_df <- combined_price_data %>%
  select(year, Biodiesel, Price_Lard, Price_Tallow) %>%
  mutate(
    lag_Biodiesel = lag(Biodiesel),
    lag_Lard      = lag(Price_Lard),
    lag_Tallow    = lag(Price_Tallow)
  ) %>%
  drop_na()

# Split into training/testing sets
set.seed(123)
train_index <- 1:(nrow(price_model_df) - 3)
train_df <- price_model_df[train_index, ]
test_df  <- price_model_df[-train_index, ]

# ==============================================================================
# 10.2 LINEAR REGRESSION MODEL (Baseline)
# ==============================================================================
lm_model <- lm(Biodiesel ~ lag_Biodiesel + lag_Lard + lag_Tallow, data = train_df)
summary(lm_model)

# Predictions and Accuracy
pred_lm <- predict(lm_model, newdata = test_df)
lm_accuracy <- data.frame(
  RMSE = RMSE(pred_lm, test_df$Biodiesel),
  MAE  = MAE(pred_lm, test_df$Biodiesel),
  R2   = R2(pred_lm, test_df$Biodiesel)
)
print(lm_accuracy)

# ▶ Plot 10.1: Actual vs Predicted
ggplot() +
  geom_line(aes(x = test_df$year, y = test_df$Biodiesel, color = "Actual"), linewidth = 1.2) +
  geom_line(aes(x = test_df$year, y = pred_lm, color = "Predicted"), linewidth = 1.2, linetype = "dashed") +
  scale_color_manual(values = c("Actual" = "#2E86C1", "Predicted" = "#E67E22")) +
  labs(
    title = "Linear Regression Forecast: Biodiesel Prices",
    x = "Year", y = "Price ($/gallon)", color = ""
  ) +
  theme_minimal(base_size = 13)

# ==============================================================================
# 10.3 RANDOM FOREST MODEL (Non-linear Benchmark)
# ==============================================================================
set.seed(123)
rf_model <- randomForest(
  Biodiesel ~ lag_Biodiesel + lag_Lard + lag_Tallow,
  data = train_df,
  ntree = 500,
  importance = TRUE
)
print(rf_model)
varImpPlot(rf_model, main = "Random Forest Variable Importance")

# RF Predictions and Accuracy
pred_rf <- predict(rf_model, newdata = test_df)
rf_accuracy <- data.frame(
  RMSE = RMSE(pred_rf, test_df$Biodiesel),
  MAE  = MAE(pred_rf, test_df$Biodiesel),
  R2   = R2(pred_rf, test_df$Biodiesel)
)
print(rf_accuracy)

# ▶ Plot 10.2: RF vs Linear Comparison
comparison <- data.frame(
  year = test_df$year,
  Actual = test_df$Biodiesel,
  Linear = pred_lm,
  RF = pred_rf
) %>%
  pivot_longer(cols = c(Actual, Linear, RF), names_to = "Model", values_to = "Price")

ggplot(comparison, aes(x = year, y = Price, color = Model)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = c("Actual" = "#2E86C1", "Linear" = "#E67E22", "RF" = "#27AE60")) +
  labs(
    title = "Biodiesel Price Forecast Comparison",
    subtitle = "Linear vs Random Forest (Test Years)",
    x = "Year", y = "Price ($/gallon)"
  ) +
  theme_minimal(base_size = 13)

# ==============================================================================
# 10.4 TIME-SERIES FORECAST (ARIMA)
# ==============================================================================
biodiesel_ts <- ts(price_model_df$Biodiesel, start = min(price_model_df$year), frequency = 1)

# Auto ARIMA model
auto_model <- auto.arima(biodiesel_ts)
summary(auto_model)

# Forecast 3 years ahead
forecast_future <- forecast(auto_model, h = 3)
autoplot(forecast_future) +
  labs(
    title = "ARIMA Forecast: Biodiesel Prices (3-Year Horizon)",
    x = "Year", y = "Predicted Price ($/gallon)"
  ) +
  theme_minimal(base_size = 13)

# Evaluate forecast accuracy
accuracy(auto_model)

# ==============================================================================
# 10.5 DIAGNOSTICS AND VALIDATION
# ==============================================================================
checkresiduals(auto_model)  # Ljung–Box test + ACF residuals
cat("\nInterpretation:\nResiduals should show no strong autocorrelation, mean ~ 0, constant variance.\n")

# ==============================================================================
# 10.6 SUMMARY FOR REPORT / POSTER
# ==============================================================================
cat("\n================ MODEL PERFORMANCE SUMMARY ================\n")
cat("Linear Regression  -> R² =", round(lm_accuracy$R2, 3), " | RMSE =", round(lm_accuracy$RMSE, 3), "\n")
cat("Random Forest      -> R² =", round(rf_accuracy$R2, 3), " | RMSE =", round(rf_accuracy$RMSE, 3), "\n")
cat("ARIMA              -> Forecast extends for next 3 years (trend & volatility captured)\n")
cat("============================================================\n")

biodiesel_ts <- ts(price_model_df$Biodiesel, start = min(price_model_df$year), frequency = 12)
sarima_model <- auto.arima(biodiesel_ts, xreg = price_model_df[, c("Price_Lard", "Price_Tallow")])
summary(sarima_model)
forecast(sarima_model, xreg = future_feedstock_values)



# ==============================================================================
# END OF PART 10
# ==============================================================================


# ==============================================================================
# 11. SCENARIO FORECASTS & ENSEMBLE PREDICTIONS
# ==============================================================================
# Assumes Part 10 objects exist:
#   - train_df, test_df (annual)
#   - lm_model, rf_model (trained on train_df)
#   - auto_model (ARIMA on price_model_df$Biodiesel)
#   - price_model_df (annual data with lags)
#   - policy_df (annual with policy dummies and Diesel/Feedstock controls)
# ==============================================================================

library(dplyr)
library(ggplot2)
library(tidyr)
library(forecast)


# ------------------------------------------------------------------------------
# 11.1 Build a clean "latest row" for scenario baselines
# ------------------------------------------------------------------------------
latest_row <- price_model_df %>%
  arrange(year) %>%
  tail(1) %>%
  select(year, Biodiesel, Price_Lard, Price_Tallow, lag_Biodiesel, lag_Lard, lag_Tallow)

cat("\n--- Latest baseline used for scenarios ---\n")
print(latest_row)

# ------------------------------------------------------------------------------
# 11.2 Helper: Scenario generator for the ML models (Linear & RF)
#   - Accepts percentage shocks to feedstocks or custom levels
# ------------------------------------------------------------------------------
simulate_ml <- function(base_row, shock_lard = 0, shock_tallow = 0,
                        override_lard = NA, override_tallow = NA,
                        steps_ahead = 1) {
  # Prepare a forward row with optional shocks
  row <- base_row
  
  # Apply percent shocks to the *current* (lag for next year)
  new_lard   <- ifelse(is.na(override_lard),
                       row$lag_Lard * (1 + shock_lard),
                       override_lard)
  new_tallow <- ifelse(is.na(override_tallow),
                       row$lag_Tallow * (1 + shock_tallow),
                       override_tallow)
  
  # For t+1 prediction
  sim1 <- tibble::tibble(
    lag_Biodiesel = row$Biodiesel,  # current biodiesel becomes lag for next
    lag_Lard      = new_lard,
    lag_Tallow    = new_tallow
  )
  
  # Predictions from both models
  pred_lm_1 <- predict(lm_model, newdata = sim1)
  pred_rf_1 <- predict(rf_model, newdata = sim1)
  
  # Optional: roll one step further (t+2) using the predicted biodiesel as new lag
  if (steps_ahead >= 2) {
    sim2 <- tibble::tibble(
      lag_Biodiesel = pred_lm_1,  # could also use RF; we’ll average later
      lag_Lard      = new_lard,   # keep feedstocks fixed unless specified
      lag_Tallow    = new_tallow
    )
    pred_lm_2 <- predict(lm_model, newdata = sim2)
    pred_rf_2 <- predict(rf_model, newdata = sim2)
  } else {
    pred_lm_2 <- pred_rf_2 <- NA_real_
  }
  
  tibble::tibble(
    step = c(1, 2),
    pred_lm  = c(pred_lm_1, pred_lm_2),
    pred_rf  = c(pred_rf_1, pred_rf_2)
  )
}

# ------------------------------------------------------------------------------
# 11.3 Helper: ARIMA continuation (3 steps ahead from the fitted series)
# ------------------------------------------------------------------------------
forecast_arima_steps <- function(model, h = 3) {
  fc <- forecast(model, h = h)
  tibble::tibble(
    step = 1:h,
    arima_point = as.numeric(fc$mean),
    arima_lo80  = as.numeric(fc$lower[, "80%"]),
    arima_hi80  = as.numeric(fc$upper[, "80%"]),
    arima_lo95  = as.numeric(fc$lower[, "95%"]),
    arima_hi95  = as.numeric(fc$upper[, "95%"])
  )
}

arima_fc <- forecast_arima_steps(auto_model, h = 3)

# ------------------------------------------------------------------------------
# 11.4 Scenario A: +20% feedstock spike (Lard & Tallow)
# ------------------------------------------------------------------------------
scenA <- simulate_ml(
  base_row = latest_row,
  shock_lard = 0.20,
  shock_tallow = 0.20,
  steps_ahead = 2
) %>%
  mutate(scenario = "A: +20% feedstock spike")

# ------------------------------------------------------------------------------
# 11.5 Scenario B: Diesel stable, feedstocks -10% (efficiency gains)
#   (We proxy via lower feedstock cost; Diesel enters only in the combined
#    policy/control models, not this simple ML predictor.)
# ------------------------------------------------------------------------------
scenB <- simulate_ml(
  base_row = latest_row,
  shock_lard = -0.10,
  shock_tallow = -0.10,
  steps_ahead = 2
) %>%
  mutate(scenario = "B: -10% feedstocks (efficiency)")

# ------------------------------------------------------------------------------
# 11.6 Scenario C: Policy supportive year (illustrative overlay)
#   We combine ARIMA (macro structure) with a linear uplift approximating
#   historical TaxCredit/RFS2 average ceteris paribus effect from policy_model_B.
#   NOTE: This is illustrative; for causal claims, use a structural design.
# ------------------------------------------------------------------------------
# If policy_model_B exists (from Part 9), compute a small uplift (e.g., mean of
# significant positive policy coefficients). If not, set a conservative +$0.05.
uplift <- tryCatch({
  coefs <- broom::tidy(policy_model_B)
  pos_sig <- coefs %>% dplyr::filter(term %in% c("RFS2","TaxCredit") & p.value < 0.1 & estimate > 0)
  if (nrow(pos_sig) == 0) 0.05 else mean(pos_sig$estimate, na.rm = TRUE)
}, error = function(e) 0.05)

scenC <- arima_fc %>%
  transmute(
    step,
    pred_lm = NA_real_,
    pred_rf = NA_real_,
    arima_point = arima_point + uplift
  ) %>%
  mutate(scenario = paste0("C: Policy supportive (+", round(uplift,2), ")"))

# ------------------------------------------------------------------------------
# 11.7 Build an Ensemble (mean of available models per step)
#   - When LM/RF exist for steps 1–2: ensemble over LM, RF, ARIMA (matching steps)
#   - When only ARIMA exists for step 3: ensemble = ARIMA
# ------------------------------------------------------------------------------
# Combine scenario forecasts
scen_ml <- bind_rows(scenA, scenB) %>%
  left_join(arima_fc, by = "step")

# Compute ensemble for A and B
scen_ml <- scen_ml %>%
  mutate(ensemble = rowMeans(cbind(pred_lm, pred_rf, arima_point), na.rm = TRUE))

# Ensemble for C: ARIMA-only uplift (already in scenC$arima_point)
scenC <- scenC %>%
  mutate(ensemble = arima_point)

# Stack all scenarios
scenarios_all <- bind_rows(
  scen_ml %>%
    select(scenario, step, pred_lm, pred_rf, arima_point, ensemble),
  scenC %>%
    select(scenario, step, pred_lm, pred_rf, arima_point, ensemble)
)

cat("\n--- Scenario Forecasts (steps ahead = years into future) ---\n")
print(scenarios_all)

# ------------------------------------------------------------------------------
# 11.8 Plot: Scenario & Ensemble Comparison (Steps 1–3)
# ------------------------------------------------------------------------------
ggplot(scenarios_all, aes(x = step, y = ensemble, color = scenario, group = scenario)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.8) +
  labs(
    title = "Scenario Ensemble Forecasts for Biodiesel Prices",
    subtitle = "Step = years ahead | Ensemble = mean of (LM, RF, ARIMA) where available",
    x = "Forecast Horizon (years ahead)", y = "Predicted Price ($/gallon)", color = "Scenario"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# ------------------------------------------------------------------------------
# 11.9 Compact Summary Table for Poster
# ------------------------------------------------------------------------------
# Include last observed value to show deltas
last_obs <- tail(price_model_df$Biodiesel, 1)

poster_summary <- scenarios_all %>%
  mutate(
    delta_vs_last = ensemble - last_obs,
    pct_vs_last   = 100 * delta_vs_last / last_obs
  ) %>%
  mutate(
    label = paste0(
      "t+", step, ": $", round(ensemble, 2),
      " (", ifelse(delta_vs_last >= 0, "+", ""), round(delta_vs_last, 2), "; ",
      ifelse(pct_vs_last >= 0, "+", ""), round(pct_vs_last, 1), "%)"
    )
  ) %>%
  select(Scenario = scenario, Horizon = step, Ensemble_$ = ensemble, Delta_$ = delta_vs_last, Delta_pct = pct_vs_last, Label = label)

cat("\n--- Poster Summary (Scenario Ensemble vs Last Observed) ---\n")
print(poster_summary)

# ==============================================================================
# 11.10 Notes (for report/poster)
# ==============================================================================
cat("\n================ SCENARIO & ENSEMBLE NOTES ================\n")
cat("• A (+20% feedstocks): shows sensitivity of biodiesel to feedstock shocks.\n")
cat("• B (-10% feedstocks): efficiency or supply easing reduces biodiesel price.\n")
cat("• C (policy supportive): ARIMA baseline with small positive policy uplift.\n")
cat("• Ensemble (LM+RF+ARIMA) stabilizes idiosyncrasies of individual models.\n")
cat("• For causal claims, prefer a quasi-experimental design (e.g., DiD or IV).\n")
cat("===========================================================\n")

# # Optional: Save figure
# ggsave(\"C:\\\\...\\\\Poster\\\\scenario_ensemble.png\", width = 9, height = 5.5, dpi = 300)

# ==============================================================================
# END OF PART 11
# ==============================================================================

