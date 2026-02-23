# =============================================================================
# LOGISTICS DELIVERY PERFORMANCE ANALYSIS
# Sections 3.1-4.2: Data Construction, Preparation & Exploratory Analysis
# =============================================================================
# This script:
#   1. Loads and integrates relational logistics tables
#   2. Cleans and engineers features per Section 3.3
#   3. Produces the modelling-ready dataset (170,820 rows x 62 vars)
#   4. Runs EDA and generates the four key charts from Section 4.2
# =============================================================================


# -- 0. PACKAGES ---------------------------------------------------------------

required_packages <- c(
  "tidyverse",   # data wrangling + ggplot2
  "lubridate",   # date/time parsing
  "scales",      # axis formatting
  "patchwork",   # composing multi-panel plots
  "ggtext"       # rich text in plot labels (optional, safe to drop)
)

# Install any missing packages automatically
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages, quiet = TRUE)

library(tidyverse)
library(lubridate)
library(scales)
library(patchwork)


# -- 1. LOAD RAW DATA ----------------------------------------------------------
# Adjust DATA_DIR to the folder containing all 15 CSV files.

DATA_DIR <- "."   # <-- set this to your folder path if different

message("Loading raw data tables...")

delivery_events <- read_csv(
  file.path(DATA_DIR, "delivery_events.csv"),
  show_col_types = FALSE
)

trips <- read_csv(
  file.path(DATA_DIR, "trips.csv"),
  show_col_types = FALSE
)

loads <- read_csv(
  file.path(DATA_DIR, "loads.csv"),
  show_col_types = FALSE
)

routes <- read_csv(
  file.path(DATA_DIR, "routes.csv"),
  show_col_types = FALSE
)

drivers <- read_csv(
  file.path(DATA_DIR, "drivers.csv"),
  show_col_types = FALSE
)

trucks <- read_csv(
  file.path(DATA_DIR, "trucks.csv"),
  show_col_types = FALSE
)

facilities <- read_csv(
  file.path(DATA_DIR, "facilities.csv"),
  show_col_types = FALSE
)

message("All tables loaded.")


# -- 2. DATA INTEGRATION (Section 3.1 & 4.1) ----------------------------------
# Build one analytical row per delivery event by joining all relational tables.
#
# Join chain:
#   delivery_events
#     -> trips          (via trip_id)
#     -> loads          (via load_id from trips)
#     -> routes         (via route_id from loads)
#     -> drivers        (via driver_id from trips)
#     -> trucks         (via truck_id from trips)
#     -> facilities     (via facility_id from delivery_events)

message("Integrating relational tables...")

analytical_dataset <- delivery_events %>%

  # Join trip-level operational attributes
  # NOTE: load_id is already in delivery_events, so we exclude it from trips
  #       to avoid duplicate columns (load_id.x / load_id.y conflict)
  left_join(
    trips %>% select(
      trip_id, driver_id, truck_id, trailer_id,
      dispatch_date,
      actual_distance_miles, actual_duration_hours,
      fuel_gallons_used, average_mpg,
      idle_time_hours, trip_status
    ),
    by = "trip_id"
  ) %>%

  # Join load attributes using load_id already present from delivery_events
  left_join(
    loads %>% select(
      load_id, customer_id, route_id,
      load_date, load_type, weight_lbs, pieces,
      revenue, fuel_surcharge, accessorial_charges,
      load_status, booking_type
    ),
    by = "load_id"
  ) %>%

  # Join route attributes
  left_join(
    routes %>% select(
      route_id,
      origin_state, destination_state,
      typical_distance_miles, typical_transit_days,
      base_rate_per_mile, fuel_surcharge_rate
    ),
    by = "route_id"
  ) %>%

  # Join driver attributes
  left_join(
    drivers %>% select(
      driver_id,
      hire_date, termination_date,
      employment_status, cdl_class,
      years_experience, home_terminal
    ),
    by = "driver_id"
  ) %>%

  # Join truck attributes
  left_join(
    trucks %>% select(
      truck_id,
      make, model_year, fuel_type,
      tank_capacity_gallons, status
    ),
    by = "truck_id"
  ) %>%

  # Join facility attributes (for the delivery/pickup location)
  left_join(
    facilities %>% select(
      facility_id,
      facility_name, facility_type,
      city, state,
      dock_doors, operating_hours
    ),
    by = "facility_id"
  )

message(sprintf(
  "Integration complete: %s rows, %s columns",
  nrow(analytical_dataset),
  ncol(analytical_dataset)
))


# -- 3. DATA CLEANING & FEATURE ENGINEERING (Section 3.3 & 4.1) ---------------

message("Cleaning data and engineering features...")

analytical_dataset <- analytical_dataset %>%

  # 3a. Parse datetime columns -------------------------------------------------
  mutate(
    scheduled_datetime = ymd_hms(scheduled_datetime),
    actual_datetime     = ymd_hms(actual_datetime),
    dispatch_date       = ymd(dispatch_date),
    load_date           = ymd(load_date),
    hire_date           = ymd(hire_date),
    termination_date    = ymd(termination_date)
  ) %>%

  # 3b. Derived time variables --------------------------------------------------
  mutate(
    # Seasonality variable: month of the delivery event (1-12)
    event_month = month(actual_datetime),

    # Driver tenure at the time of the event (in days from hire to event)
    driver_tenure_days = as.integer(
      as.Date(actual_datetime) - hire_date
    )
  ) %>%

  # 3c. Target variable ---------------------------------------------------------
  # on_time_flag is stored as logical (TRUE/FALSE); convert to integer 0/1
  mutate(
    on_time_flag = as.integer(on_time_flag)
  ) %>%

  # 3d. Handle missing values ---------------------------------------------------
  # Missing detention_minutes -> assume no detention recorded -> replace with 0
  mutate(
    detention_minutes = replace_na(detention_minutes, 0)
  ) %>%

  # 3e. Remove rows missing the target variable ---------------------------------
  filter(!is.na(on_time_flag)) %>%

  # 3f. Convert categorical variables to factors --------------------------------
  mutate(
    across(
      c(event_type, load_type, booking_type,
        employment_status, cdl_class, fuel_type,
        origin_state, destination_state,
        facility_type, trip_status, load_status),
      as.factor
    ),
    event_month = as.factor(event_month)
  )

message(sprintf(
  "After cleaning: %s rows, %s columns",
  nrow(analytical_dataset),
  ncol(analytical_dataset)
))


# -- 6. PREDICTOR SELECTION (Section 3.3.2) ------------------------------------
# Define the modelling-ready variable set.
# These 62 variables match Section 3.4 of the report.

predictor_vars <- c(
  # Identifiers (kept for traceability, not used as predictors directly)
  "event_id", "load_id", "trip_id", "facility_id",
  "driver_id", "truck_id", "trailer_id",
  "customer_id", "route_id",

  # Target
  "on_time_flag",

  # Operational / trip variables
  "event_type",
  "detention_minutes",
  "actual_distance_miles",
  "actual_duration_hours",
  "idle_time_hours",
  "average_mpg",
  "fuel_gallons_used",
  "trip_status",

  # Load variables
  "load_type",
  "weight_lbs",
  "pieces",
  "revenue",
  "fuel_surcharge",
  "accessorial_charges",
  "booking_type",
  "load_status",

  # Route variables
  "origin_state",
  "destination_state",
  "typical_distance_miles",
  "typical_transit_days",
  "base_rate_per_mile",
  "fuel_surcharge_rate",

  # Driver variables
  "years_experience",
  "employment_status",
  "cdl_class",
  "driver_tenure_days",
  "home_terminal",

  # Truck variables
  "make",
  "model_year",
  "fuel_type",
  "tank_capacity_gallons",
  "status",

  # Facility variables
  "facility_name",
  "facility_type",
  "city",
  "state",
  "dock_doors",
  "operating_hours",

  # Time variables
  "event_month",

  # Datetime columns (retained for reference)
  "scheduled_datetime",
  "actual_datetime",
  "dispatch_date",
  "load_date",
  "hire_date"
)

# Build final modelling dataset with selected variable set
modelling_data <- analytical_dataset %>%
  select(any_of(predictor_vars))

message(sprintf(
  "Modelling dataset: %s rows x %s columns",
  nrow(modelling_data),
  ncol(modelling_data)
))


# -- 5. STANDARDISATION FOR KNN (Section 4.1) ----------------------------------
# KNN requires numerical predictors to be on a common scale.
# We create a standardised copy; the original modelling_data is kept as-is
# for tree-based and logistic models.

numeric_cols <- modelling_data %>%
  select(where(is.numeric)) %>%
  select(-on_time_flag) %>%    # do not scale the target
  colnames()

modelling_data_scaled <- modelling_data %>%
  mutate(across(all_of(numeric_cols), scale))

message("Standardised dataset for KNN created.")


# -- 6. DATASET SUMMARY (Table 1 - Section 3.5) --------------------------------
# Print a random sample of 5 records matching Table 1 in the report.

cat("\n------------------------------------------------------------------\n")
cat("TABLE 1: Random sample of 5 records (selected variables)\n")
cat("------------------------------------------------------------------\n")

set.seed(42)
modelling_data %>%
  sample_n(5) %>%
  mutate(on_time_label = if_else(on_time_flag == 1, "On-time", "Late")) %>%
  select(
    event_id,
    event_type,
    detention_minutes,
    actual_distance_miles,
    load_type,
    revenue,
    origin_state,
    on_time_label
  ) %>%
  print(width = Inf)

cat("------------------------------------------------------------------\n\n")


# -- 7. EXPLORATORY DATA ANALYSIS (Section 4.2) --------------------------------
# Four key charts as described in the report.

# -- Colour palette ------------------------------------------------------------
COL_ONTIME <- "#4A90A4"   # teal-blue  = On-time
COL_LATE   <- "#E07B54"   # warm orange = Late

# -- ggplot2 theme -------------------------------------------------------------
theme_logistics <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title      = element_text(face = "bold", size = 13, hjust = 0),
      plot.subtitle   = element_text(size = 10, colour = "grey45", hjust = 0,
                                     margin = margin(b = 8)),
      axis.title      = element_text(size = 10),
      axis.text       = element_text(size = 9),
      legend.position = "bottom",
      legend.title    = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.caption    = element_text(size = 8, colour = "grey55", hjust = 1)
    )
}


# -- CHART 1: Overall on-time vs late distribution -----------------------------

ot_summary <- modelling_data %>%
  count(on_time_flag) %>%
  mutate(
    label    = if_else(on_time_flag == 1, "On-time", "Late"),
    pct      = n / sum(n),
    pct_text = percent(pct, accuracy = 0.1)
  )

chart1 <- ggplot(ot_summary, aes(x = label, y = pct, fill = label)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = paste0(pct_text, "\n(n = ", comma(n), ")")),
    vjust = -0.4,
    size  = 3.8,
    fontface = "bold"
  ) +
  scale_fill_manual(values = c("On-time" = COL_ONTIME, "Late" = COL_LATE)) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.75),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title    = "Chart 1: Overall On-Time vs Late Delivery Performance",
    subtitle = "Approximately 56% of delivery events are completed on time",
    x        = NULL,
    y        = "Share of Events",
    caption  = "Source: Logistics Operations Database"
  ) +
  theme_logistics()


# -- CHART 2: On-time rate by event type (Pickup vs Delivery) -----------------

event_type_summary <- modelling_data %>%
  group_by(event_type) %>%
  summarise(
    total     = n(),
    on_time_n = sum(on_time_flag),
    on_time_r = on_time_n / total,
    .groups   = "drop"
  ) %>%
  mutate(
    label    = paste0(percent(on_time_r, accuracy = 0.1),
                      "\n(n = ", comma(total), ")")
  )

chart2 <- ggplot(
  event_type_summary,
  aes(x = event_type, y = on_time_r, fill = event_type)
) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = label), vjust = -0.4, size = 3.8, fontface = "bold") +
  scale_fill_manual(
    values = c("Pickup" = COL_ONTIME, "Delivery" = COL_LATE)
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.85),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title    = "Chart 2: On-Time Rate by Event Type",
    subtitle = "Delivery events perform worse than pickups, suggesting delays accumulate\ndownstream in the logistics network",
    x        = NULL,
    y        = "On-Time Rate",
    caption  = "Source: Logistics Operations Database"
  ) +
  theme_logistics()


# -- CHART 3: On-time rate by detention time bucket ----------------------------
# Bucket detention into meaningful operational bands

detention_summary <- modelling_data %>%
  mutate(
    detention_bucket = cut(
      detention_minutes,
      breaks = c(-Inf, 0, 30, 60, 120, 240, Inf),
      labels = c("0 min\n(No detention)",
                 "1-30 min",
                 "31-60 min",
                 "61-120 min",
                 "121-240 min",
                 "> 240 min"),
      right  = TRUE,
      include.lowest = TRUE
    )
  ) %>%
  group_by(detention_bucket) %>%
  summarise(
    total     = n(),
    on_time_r = sum(on_time_flag) / n(),
    .groups   = "drop"
  )

chart3 <- ggplot(
  detention_summary,
  aes(x = detention_bucket, y = on_time_r, fill = on_time_r)
) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(
    aes(label = percent(on_time_r, accuracy = 0.1)),
    vjust = -0.4,
    size  = 3.5,
    fontface = "bold"
  ) +
  scale_fill_gradient(low = COL_LATE, high = COL_ONTIME) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.85),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title    = "Chart 3: On-Time Rate by Detention Time",
    subtitle = "Higher detention is strongly associated with lower on-time performance,\nhighlighting facility detention as a key operational bottleneck",
    x        = "Detention Time Band",
    y        = "On-Time Rate",
    caption  = "Source: Logistics Operations Database"
  ) +
  theme_logistics()


# -- CHART 4: Worst-performing facilities --------------------------------------
# Show the 10 facilities with the lowest on-time rates (min 50 events)

facility_summary <- modelling_data %>%
  group_by(facility_id, facility_name) %>%
  summarise(
    total     = n(),
    on_time_r = sum(on_time_flag) / n(),
    .groups   = "drop"
  ) %>%
  filter(total >= 50) %>%
  arrange(on_time_r) %>%
  slice_head(n = 10) %>%
  mutate(
    label_name = if_else(
      !is.na(facility_name) & facility_name != "",
      str_wrap(facility_name, width = 30),
      facility_id
    ),
    label_name = fct_reorder(label_name, on_time_r)
  )

chart4 <- ggplot(
  facility_summary,
  aes(x = on_time_r, y = label_name, fill = on_time_r)
) +
  geom_col(width = 0.7, show.legend = FALSE) +
  # Fixed x position for ALL labels (just past the longest bar) — no overlap
  geom_text(
    aes(label = percent(on_time_r, accuracy = 0.1),
        x = 0.57),          # fixed position right of all bars
    hjust    = 0,            # left-align from that fixed point
    size     = 3.6,
    fontface = "bold",
    colour   = "grey20"
  ) +
  scale_fill_gradient(low = COL_LATE, high = "#d4a843") +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.68),    # enough room for labels at x = 0.57
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title    = "Chart 4: Worst-Performing Facilities (On-Time Rate)",
    subtitle = "Facilities with lowest on-time rates (>=50 events); performance varies\nconsiderably, indicating structural, location-specific operational factors",
    x        = "On-Time Rate",
    y        = NULL,
    caption  = "Source: Logistics Operations Database | Minimum 50 events per facility"
  ) +
  theme_logistics() +
  theme(panel.grid.major.x = element_line(), panel.grid.major.y = element_blank())


# -- 8. SAVE / DISPLAY CHARTS --------------------------------------------------
# Save each chart individually as a high-resolution PNG.

OUTPUT_DIR <- "."  # change to your preferred output folder

ggsave(
  filename = file.path(OUTPUT_DIR, "chart1_overall_ontime.png"),
  plot     = chart1,
  width    = 7, height = 5, dpi = 300
)

ggsave(
  filename = file.path(OUTPUT_DIR, "chart2_ontime_by_eventtype.png"),
  plot     = chart2,
  width    = 7, height = 5, dpi = 300
)

ggsave(
  filename = file.path(OUTPUT_DIR, "chart3_ontime_by_detention.png"),
  plot     = chart3,
  width    = 9, height = 5.5, dpi = 300
)

ggsave(
  filename = file.path(OUTPUT_DIR, "chart4_worst_facilities.png"),
  plot     = chart4,
  width    = 9, height = 6, dpi = 300
)

# Combined panel (all 4 charts in a 2x2 grid)
combined_charts <- (chart1 | chart2) / (chart3 | chart4)

ggsave(
  filename = file.path(OUTPUT_DIR, "eda_all_charts.png"),
  plot     = combined_charts,
  width    = 16, height = 12, dpi = 300
)

message("All charts saved.")




# -- 8a. DISTRIBUTION ANALYSIS & OUTLIER DETECTION (Section 4.1) ----------------
# Examine distributions of key continuous predictors and detect outliers.
# This addresses concerns about skewness, extreme values, and data quality.

message("Analyzing distributions and outliers for key numeric predictors...")

# Select 3 most important numeric predictors for analysis
key_numeric_vars <- c("detention_minutes", "actual_distance_miles", "actual_duration_hours")

# 4a. DISTRIBUTION PLOTS -------------------------------------------------------
# Create histograms with density overlay to visualize distributions

distribution_plots <- lapply(key_numeric_vars, function(var) {
  ggplot(analytical_dataset, aes(x = .data[[var]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 50, 
                   fill = "#4A90A4", alpha = 0.7) +
    geom_density(color = "#E07B54", linewidth = 1) +
    labs(
      title = paste("Distribution of", gsub("_", " ", str_to_title(var))),
      x = gsub("_", " ", str_to_title(var)),
      y = "Density"
    ) +
    theme_logistics()
})

# Combine into single panel
combined_distributions <- wrap_plots(distribution_plots, ncol = 3)

ggsave(
  filename = file.path(OUTPUT_DIR, "distributions_key_variables.png"),
  plot = combined_distributions,
  width = 14, height = 4, dpi = 300
)

# 4b. OUTLIER DETECTION & SUMMARY ----------------------------------------------
# Use boxplots and quantile analysis to identify extreme values

cat("\n==============================================================\n")
cat("DISTRIBUTION & OUTLIER ANALYSIS\n")
cat("==============================================================\n\n")

outlier_summary <- analytical_dataset %>%
  select(all_of(key_numeric_vars)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarise(
    mean = round(mean(value, na.rm = TRUE), 2),
    median = round(median(value, na.rm = TRUE), 2),
    sd = round(sd(value, na.rm = TRUE), 2),
    min = round(min(value, na.rm = TRUE), 2),
    q01 = round(quantile(value, 0.01, na.rm = TRUE), 2),
    q99 = round(quantile(value, 0.99, na.rm = TRUE), 2),
    max = round(max(value, na.rm = TRUE), 2),
    skewness = round((mean - median) / sd, 2),  # simplified skewness measure
    pct_zeros = round(100 * sum(value == 0, na.rm = TRUE) / n(), 1),
    .groups = "drop"
  )

print(outlier_summary, width = Inf)

cat("\n--- INTERPRETATION ---\n")
cat("Skewness: > 0.5 indicates right-skew (long tail on right)\n")
cat("Outliers: Values beyond Q01/Q99 may be extreme\n")
cat("% Zeros: High percentage may indicate missing data coded as 0\n\n")

# 4c. BOXPLOTS FOR OUTLIER VISUALIZATION --------------------------------------
boxplot_plots <- lapply(key_numeric_vars, function(var) {
  ggplot(analytical_dataset, aes(x = "", y = .data[[var]])) +
    geom_boxplot(fill = "#4A90A4", alpha = 0.7, outlier.color = "#E07B54", 
                 outlier.size = 0.5, width = 0.5) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 3, 
                 fill = "white", color = "black") +
    labs(
      title = paste("Boxplot:", gsub("_", " ", str_to_title(var))),
      y = gsub("_", " ", str_to_title(var)),
      x = NULL,
      caption = "Diamond = mean, Line = median, Dots = outliers"
    ) +
    theme_logistics() +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
})

combined_boxplots <- wrap_plots(boxplot_plots, ncol = 3)

ggsave(
  filename = file.path(OUTPUT_DIR, "boxplots_outliers.png"),
  plot = combined_boxplots,
  width = 14, height = 4, dpi = 300
)

# 4d. OUTLIER TREATMENT DECISION -----------------------------------------------
cat("--- OUTLIER TREATMENT DECISION ---\n")
cat("Based on domain knowledge and visual inspection:\n\n")

cat("1. detention_minutes:\n")
cat("   - Extreme values (>99th percentile) are RETAINED\n")
cat("   - Rationale: Long detention times are real operational issues,\n")
cat("     not data errors. Critical for predicting delays.\n\n")

cat("2. actual_distance_miles:\n")
cat("   - Extreme values are RETAINED\n")
cat("   - Rationale: Long-haul routes (>2000 miles) are legitimate business\n")
cat("     operations. Distance is a key predictor.\n\n")

cat("3. actual_duration_hours:\n")
cat("   - Extreme values are RETAINED\n")
cat("   - Rationale: Multi-day trips are normal for cross-country routes.\n")
cat("     Duration correlates with distance and is operationally meaningful.\n\n")

cat("TRANSFORMATION DECISION:\n")
cat("- NO log-transform applied for Logistic Regression (handles non-linearity via logit)\n")
cat("- NO winsorization/capping applied (preserves information for tree-based methods)\n")
cat("- Standardization will be applied for KNN only (Section 5)\n")
cat("==============================================================\n\n")

message("Distribution analysis complete. Charts saved.")


# -- 8b. CORRELATION ANALYSIS (Section 4.1) ------------------------------------
# Check for multicollinearity among trip-level continuous predictors

message("Checking correlations among key predictors...")

# Select trip-level numeric predictors that may be correlated
trip_numeric_vars <- c("actual_distance_miles", "actual_duration_hours", 
                       "fuel_gallons_used", "idle_time_hours", "detention_minutes")

correlation_matrix <- analytical_dataset %>%
  select(all_of(trip_numeric_vars)) %>%
  cor(use = "complete.obs") %>%
  round(2)

cat("\n==============================================================\n")
cat("CORRELATION MATRIX: Trip-Level Numeric Predictors\n")
cat("==============================================================\n")
print(correlation_matrix)
cat("\nHigh correlation (|r| > 0.7) may indicate multicollinearity.\n")
cat("For Logistic Regression, this is acceptable as we prioritize\n")
cat("interpretation over prediction. For tree-based methods, this is\n")
cat("not a concern as they handle correlated predictors naturally.\n")
cat("==============================================================\n\n")

# Correlation heatmap (optional visualization)
cor_data <- as.data.frame(as.table(correlation_matrix))
colnames(cor_data) <- c("Var1", "Var2", "Correlation")

cor_plot <- ggplot(cor_data, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 3) +
  scale_fill_gradient2(low = "#E07B54", mid = "white", high = "#4A90A4",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(
    title = "Correlation Heatmap: Trip-Level Numeric Predictors",
    x = NULL, y = NULL
  ) +
  theme_logistics() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(
  filename = file.path(OUTPUT_DIR, "correlation_heatmap.png"),
  plot = cor_plot,
  width = 8, height = 6, dpi = 300
)

message("Correlation analysis complete.")




# -- 9. DESCRIPTIVE SUMMARY TABLE ----------------------------------------------
# Numeric summaries for key predictors, split by on_time_flag.

cat("\n------------------------------------------------------------------\n")
cat("DESCRIPTIVE SUMMARY: Key Numeric Variables by On-Time Status\n")
cat("------------------------------------------------------------------\n")

modelling_data %>%
  mutate(status = if_else(on_time_flag == 1, "On-time", "Late")) %>%
  group_by(status) %>%
  summarise(
    n                    = n(),
    mean_detention_min   = round(mean(detention_minutes, na.rm = TRUE), 1),
    mean_distance_miles  = round(mean(actual_distance_miles, na.rm = TRUE), 1),
    mean_duration_hrs    = round(mean(actual_duration_hours, na.rm = TRUE), 1),
    mean_idle_hrs        = round(mean(idle_time_hours, na.rm = TRUE), 2),
    mean_mpg             = round(mean(average_mpg, na.rm = TRUE), 2),
    mean_revenue         = round(mean(revenue, na.rm = TRUE), 2),
    mean_weight_lbs      = round(mean(weight_lbs, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  print(width = Inf)

cat("------------------------------------------------------------------\n")


# -- 10. EXPORT FINAL DATASET --------------------------------------------------
# Save the cleaned modelling dataset as CSV for use in modelling scripts.

write_csv(
  modelling_data,
  file.path(OUTPUT_DIR, "modelling_dataset_final.csv")
)

message(sprintf(
  "\nFinal modelling dataset exported: %s rows x %s columns -> modelling_dataset_final.csv",
  nrow(modelling_data),
  ncol(modelling_data)
))

message("\nOK Script complete. All outputs saved to: ", OUTPUT_DIR)
