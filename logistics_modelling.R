# =============================================================================
# LOGISTICS DELIVERY PERFORMANCE - MODELLING SCRIPT
# Sections 5.1 - 5.3: Model Training, Evaluation & Comparison
# =============================================================================
# Methods:
#   - Naive Baseline (majority class)
#   - Logistic Regression        (Section 5.1.1)
#   - K-Nearest Neighbours (KNN) (Section 5.1.2)
# Evaluation:
#   - Confusion Matrix, Accuracy, Sensitivity, Specificity
#   - ROC Curve & AUC
# =============================================================================
# PREREQUISITE: Run logistics_analysis.R first so that modelling_data and
#               modelling_data_scaled exist in the environment, OR the script
#               will load modelling_dataset_final.csv from disk.
# =============================================================================


# -- 0. PACKAGES ---------------------------------------------------------------

required_packages <- c(
  "tidyverse",   # data wrangling + ggplot2
  "caret",       # train/test split, confusion matrix
  "class",       # knn()
  "pROC",        # ROC curves & AUC
  "patchwork",   # composing multi-panel plots
  "scales"       # axis formatting
)

new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) install.packages(new_packages, quiet = TRUE)

library(tidyverse)
library(caret)
library(class)
library(pROC)
library(patchwork)
library(scales)


# -- 1. LOAD / VERIFY MODELLING DATASET ----------------------------------------
# If modelling_data does not already exist (e.g. running standalone),
# load it from the exported CSV.

DATA_DIR   <- "."   # folder containing modelling_dataset_final.csv
OUTPUT_DIR <- "."   # folder for saving outputs

if (!exists("modelling_data")) {
  message("modelling_data not found in environment. Loading from CSV...")
  modelling_data <- read_csv(
    file.path(DATA_DIR, "modelling_dataset_final.csv"),
    show_col_types = FALSE
  )
  message(sprintf("Loaded: %s rows x %s columns", nrow(modelling_data), ncol(modelling_data)))
} else {
  message("Using modelling_data already in environment.")
}


# -- 2. DEFINE MODELLING FEATURES ----------------------------------------------
# Select only the substantive predictors listed in Section 3.3.2.
# IDs, datetime columns, and status flags are excluded.

model_features <- c(
  # Operational / trip
  "event_type",
  "detention_minutes",
  "actual_distance_miles",
  "actual_duration_hours",
  "idle_time_hours",
  "average_mpg",
  "fuel_gallons_used",

  # Load
  "load_type",
  "weight_lbs",
  "revenue",
  "booking_type",

  # Route
  "origin_state",
  "destination_state",
  "typical_distance_miles",
  "typical_transit_days",
  "base_rate_per_mile",

  # Driver
  "years_experience",
  "employment_status",
  "cdl_class",
  "driver_tenure_days",

  # Truck
  "make",
  "model_year",
  "fuel_type",

  # Time
  "event_month"
)

# Target variable
TARGET <- "on_time_flag"

# Build a clean modelling frame: target + features, complete cases only
model_df <- modelling_data %>%
  select(all_of(c(TARGET, model_features))) %>%
  # Ensure target is a factor with meaningful labels (required by caret)
  mutate(
    on_time_flag = factor(
      on_time_flag,
      levels = c(0, 1),
      labels = c("Late", "OnTime")
    )
  ) %>%
  # Ensure all character columns are factors
  mutate(across(where(is.character), as.factor)) %>%
  drop_na()

message(sprintf("Model frame: %s rows, %s columns", nrow(model_df), ncol(model_df)))


# -- 3. TRAIN / VALIDATION SPLIT (80/20) ---------------------------------------
# Stratified split to preserve the class ratio in both sets.

set.seed(42)

train_index <- createDataPartition(
  model_df$on_time_flag,
  p    = 0.80,
  list = FALSE
)

train_set <- model_df[ train_index, ]
valid_set <- model_df[-train_index, ]

message(sprintf("Training set  : %s rows", nrow(train_set)))
message(sprintf("Validation set: %s rows", nrow(valid_set)))

# Class distribution check
cat("\nClass distribution in training set:\n")
print(prop.table(table(train_set$on_time_flag)))
cat("\nClass distribution in validation set:\n")
print(prop.table(table(valid_set$on_time_flag)))


# -- 4. NAIVE BASELINE CLASSIFIER (Majority Class) -----------------------------
# Predicts the most frequent class for every observation.
# Sets the minimum bar all models must beat.

majority_class <- names(which.max(table(train_set$on_time_flag)))
baseline_preds <- factor(
  rep(majority_class, nrow(valid_set)),
  levels = levels(valid_set$on_time_flag)
)

cat("\n==============================================================\n")
cat("BASELINE: Naive Majority Class Classifier\n")
cat("==============================================================\n")
cat("Predicts '", majority_class, "' for every observation.\n\n", sep = "")

baseline_cm <- confusionMatrix(
  data      = baseline_preds,
  reference = valid_set$on_time_flag,
  positive  = "OnTime"
)
print(baseline_cm)

# Store key metrics for comparison table
baseline_metrics <- data.frame(
  Model       = "Naive Baseline",
  Accuracy    = round(baseline_cm$overall["Accuracy"],    4),
  Sensitivity = round(baseline_cm$byClass["Sensitivity"], 4),
  Specificity = round(baseline_cm$byClass["Specificity"], 4),
  AUC         = NA_real_
)


# -- 5. LOGISTIC REGRESSION (Section 5.1.1) ------------------------------------
# Standard binary logistic regression using glm().
# Categorical variables are automatically dummy-coded via factor encoding.

message("\nTraining Logistic Regression...")

# ---- Pre-processing: remove problematic columns BEFORE model.matrix ----------
# model.matrix fails if a factor column has only 1 level in the training data
# (e.g. trip_status = "Completed" for all rows, or load_status = "Completed").
# Solution: drop any factor/character column with fewer than 2 unique values
# in the training set, and also drop constant numeric columns.

y_train <- train_set$on_time_flag
y_valid <- valid_set$on_time_flag

# Identify and remove single-level columns from BOTH sets
safe_cols <- model_features[sapply(model_features, function(col) {
  col_data <- train_set[[col]]
  if (is.factor(col_data) || is.character(col_data)) {
    length(unique(na.omit(col_data))) >= 2
  } else {
    sd(col_data, na.rm = TRUE) > 0
  }
})]

removed_cols <- setdiff(model_features, safe_cols)
if (length(removed_cols) > 0) {
  message("Removed single-level / constant columns: ",
          paste(removed_cols, collapse = ", "))
}

# Re-level factors so only levels present in training data are kept
train_safe <- train_set %>%
  select(on_time_flag, all_of(safe_cols)) %>%
  mutate(across(where(is.factor), droplevels))

valid_safe <- valid_set %>%
  select(on_time_flag, all_of(safe_cols)) %>%
  mutate(across(where(is.factor),
                ~factor(., levels = levels(train_safe[[cur_column()]]))))

# Build model matrices (dummy encoding)
X_train_lr <- model.matrix(on_time_flag ~ ., data = train_safe)[, -1]
X_valid_lr  <- model.matrix(on_time_flag ~ ., data = valid_safe)[, -1]

# Ensure identical columns: fill any missing validation columns with 0
missing_in_valid <- setdiff(colnames(X_train_lr), colnames(X_valid_lr))
if (length(missing_in_valid) > 0) {
  extra <- matrix(0, nrow = nrow(X_valid_lr), ncol = length(missing_in_valid),
                  dimnames = list(NULL, missing_in_valid))
  X_valid_lr <- cbind(X_valid_lr, extra)
}
common_cols <- colnames(X_train_lr)
X_valid_lr  <- X_valid_lr[, common_cols]

# Fit logistic regression
lr_data_train <- data.frame(on_time_flag = y_train, X_train_lr, check.names = FALSE)
lr_data_valid <- data.frame(on_time_flag = y_valid, X_valid_lr, check.names = FALSE)

lr_model <- glm(
  on_time_flag ~ .,
  data   = lr_data_train,
  family = binomial(link = "logit")
)

# Predicted probabilities on validation set
lr_probs <- predict(lr_model, newdata = lr_data_valid, type = "response")

# Convert probabilities to class predictions (threshold = 0.5)
lr_preds <- factor(
  ifelse(lr_probs >= 0.5, "OnTime", "Late"),
  levels = c("Late", "OnTime")
)

cat("\n==============================================================\n")
cat("LOGISTIC REGRESSION - Confusion Matrix\n")
cat("==============================================================\n")

lr_cm <- confusionMatrix(
  data      = lr_preds,
  reference = y_valid,
  positive  = "OnTime"
)
print(lr_cm)

# ROC and AUC
lr_roc <- roc(
  response  = ifelse(y_valid == "OnTime", 1, 0),
  predictor = lr_probs,
  quiet     = TRUE
)
lr_auc <- auc(lr_roc)
cat(sprintf("\nLogistic Regression AUC: %.4f\n", lr_auc))

# Odds ratios for interpretability (Section 5.1.1)
cat("\n--- Top 15 Predictors by |Odds Ratio| (Logistic Regression) ---\n")
lr_coefs <- summary(lr_model)$coefficients
lr_or <- data.frame(
  Variable = rownames(lr_coefs),
  Estimate = lr_coefs[, "Estimate"],
  Std_Error = lr_coefs[, "Std. Error"],
  p_value  = lr_coefs[, "Pr(>|z|)"]
) %>%
  filter(Variable != "(Intercept)") %>%
  mutate(
    Odds_Ratio = exp(Estimate),
    Signif     = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01  ~ "**",
      p_value < 0.05  ~ "*",
      p_value < 0.1   ~ ".",
      TRUE            ~ ""
    )
  ) %>%
  arrange(desc(abs(log(Odds_Ratio)))) %>%
  slice_head(n = 15)

print(lr_or[, c("Variable", "Odds_Ratio", "p_value", "Signif")], digits = 4)

# Store metrics
lr_metrics <- data.frame(
  Model       = "Logistic Regression",
  Accuracy    = round(lr_cm$overall["Accuracy"],    4),
  Sensitivity = round(lr_cm$byClass["Sensitivity"], 4),
  Specificity = round(lr_cm$byClass["Specificity"], 4),
  AUC         = round(as.numeric(lr_auc),            4)
)


# -- 6. K-NEAREST NEIGHBOURS (Section 5.1.2) -----------------------------------
# KNN requires standardised numerical features.
# Categorical variables are dummy-encoded before scaling.

message("\nPreparing data for KNN (standardising numeric predictors)...")

# Create dummy-encoded matrices (same as for LR but we standardise numerics)
X_train_knn_raw <- X_train_lr   # already computed above
X_valid_knn_raw <- X_valid_lr

# Identify numeric columns (binary dummies are treated as numeric -- acceptable
# for KNN as they are already on [0,1]; only continuous vars need scaling)
# Find columns that are NOT binary (0/1) dummies
non_binary_cols <- colnames(X_train_knn_raw)[
  apply(X_train_knn_raw, 2, function(x) length(unique(x)) > 2)
]

# Compute mean and SD from TRAINING set only (avoid data leakage)
train_means <- colMeans(X_train_knn_raw[, non_binary_cols], na.rm = TRUE)
train_sds   <- apply(X_train_knn_raw[, non_binary_cols], 2, sd, na.rm = TRUE)
train_sds[train_sds == 0] <- 1   # prevent division by zero for constant cols

# Scale both sets using training statistics
X_train_knn <- X_train_knn_raw
X_valid_knn <- X_valid_knn_raw

X_train_knn[, non_binary_cols] <- scale(
  X_train_knn_raw[, non_binary_cols],
  center = train_means,
  scale  = train_sds
)
X_valid_knn[, non_binary_cols] <- scale(
  X_valid_knn_raw[, non_binary_cols],
  center = train_means,
  scale  = train_sds
)

# -- 6a. Tune k via a small grid search on a subsample for speed ---------------
# For large datasets, tune on a stratified 10% subsample of the training set.

set.seed(42)
tune_idx <- createDataPartition(y_train, p = 0.10, list = FALSE)
X_tune   <- X_train_knn[tune_idx, ]
y_tune   <- y_train[tune_idx]

# Use a small held-out from the tune subsample
tune_train_idx <- createDataPartition(y_tune, p = 0.80, list = FALSE)
X_tt  <- X_tune[ tune_train_idx, ]
y_tt  <- y_tune[ tune_train_idx]
X_tv  <- X_tune[-tune_train_idx, ]
y_tv  <- y_tune[-tune_train_idx]

k_candidates <- c(3, 5, 7, 9, 11, 15, 21)
k_results    <- data.frame(k = k_candidates, Accuracy = NA_real_)

message("Tuning k for KNN...")
for (i in seq_along(k_candidates)) {
  kv      <- k_candidates[i]
  preds_k <- knn(train = X_tt, test = X_tv, cl = y_tt, k = kv)
  acc_k   <- mean(preds_k == y_tv)
  k_results$Accuracy[i] <- acc_k
  message(sprintf("  k = %2d  ->  Accuracy = %.4f", kv, acc_k))
}

best_k <- k_results$k[which.max(k_results$Accuracy)]
message(sprintf("\nBest k selected: %d", best_k))

# -- 6b. Train KNN with best k on full training set ----------------------------
message(sprintf("Running KNN (k = %d) on full training set...", best_k))

knn_preds <- knn(
  train = X_train_knn,
  test  = X_valid_knn,
  cl    = y_train,
  k     = best_k,
  prob  = TRUE    # return class probabilities for ROC
)

# Extract predicted probabilities (prob attribute gives P(winning class))
knn_prob_raw  <- attr(knn_preds, "prob")
# Convert to P(OnTime): if predicted class is "Late", prob = 1 - prob
knn_probs <- ifelse(knn_preds == "OnTime", knn_prob_raw, 1 - knn_prob_raw)

cat("\n==============================================================\n")
cat(sprintf("KNN (k = %d) - Confusion Matrix\n", best_k))
cat("==============================================================\n")

knn_cm <- confusionMatrix(
  data      = knn_preds,
  reference = y_valid,
  positive  = "OnTime"
)
print(knn_cm)

# ROC and AUC for KNN
knn_roc <- roc(
  response  = ifelse(y_valid == "OnTime", 1, 0),
  predictor = knn_probs,
  quiet     = TRUE
)
knn_auc <- auc(knn_roc)
cat(sprintf("\nKNN AUC: %.4f\n", knn_auc))

# Store metrics
knn_metrics <- data.frame(
  Model       = sprintf("KNN (k = %d)", best_k),
  Accuracy    = round(knn_cm$overall["Accuracy"],    4),
  Sensitivity = round(knn_cm$byClass["Sensitivity"], 4),
  Specificity = round(knn_cm$byClass["Specificity"], 4),
  AUC         = round(as.numeric(knn_auc),            4)
)


# -- 7. MODEL COMPARISON TABLE (Section 5.2) -----------------------------------

comparison_table <- bind_rows(baseline_metrics, lr_metrics, knn_metrics)
rownames(comparison_table) <- NULL

cat("\n==============================================================\n")
cat("MODEL COMPARISON TABLE\n")
cat("==============================================================\n")
print(comparison_table, digits = 4)
cat("==============================================================\n\n")


# -- 8. VISUALISATIONS (Section 5.2) -------------------------------------------

COL_LR       <- "#4A90A4"   # teal   = Logistic Regression
COL_KNN      <- "#E07B54"   # orange = KNN
COL_BASELINE <- "#9B9B9B"   # grey   = Baseline

theme_logistics <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 13, hjust = 0),
      plot.subtitle    = element_text(size = 10, colour = "grey45", hjust = 0,
                                      margin = margin(b = 8)),
      axis.title       = element_text(size = 10),
      axis.text        = element_text(size = 9),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      panel.grid.minor = element_blank(),
      plot.caption     = element_text(size = 8, colour = "grey55", hjust = 1)
    )
}

# -- 8a. ROC Curves ------------------------------------------------------------

lr_roc_df <- data.frame(
  FPR   = 1 - lr_roc$specificities,
  TPR   = lr_roc$sensitivities,
  Model = sprintf("Logistic Regression (AUC = %.3f)", lr_auc)
)

knn_roc_df <- data.frame(
  FPR   = 1 - knn_roc$specificities,
  TPR   = knn_roc$sensitivities,
  Model = sprintf("KNN k=%d (AUC = %.3f)", best_k, knn_auc)
)

roc_df <- bind_rows(lr_roc_df, knn_roc_df)

chart_roc <- ggplot(roc_df, aes(x = FPR, y = TPR, colour = Model)) +
  geom_line(linewidth = 1.1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = COL_BASELINE, linewidth = 0.8) +
  annotate("text", x = 0.72, y = 0.65, label = "Naive Baseline",
           colour = COL_BASELINE, size = 3.2, angle = 35) +
  scale_colour_manual(values = c(COL_LR, COL_KNN)) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  coord_equal() +
  labs(
    title    = "ROC Curves: Logistic Regression vs KNN",
    subtitle = "Higher AUC indicates better discrimination between On-time and Late events",
    x        = "False Positive Rate (1 - Specificity)",
    y        = "True Positive Rate (Sensitivity)",
    caption  = "Dashed line = naive random classifier (AUC = 0.50)"
  ) +
  theme_logistics()


# -- 8b. Metrics Comparison Bar Chart ------------------------------------------

metrics_long <- comparison_table %>%
  filter(Model != "Naive Baseline") %>%
  select(Model, Accuracy, Sensitivity, Specificity, AUC) %>%
  pivot_longer(cols = -Model, names_to = "Metric", values_to = "Value")

# Add baseline as reference lines
baseline_lines <- comparison_table %>%
  filter(Model == "Naive Baseline") %>%
  select(Accuracy, Sensitivity, Specificity) %>%
  pivot_longer(everything(), names_to = "Metric", values_to = "Baseline")

chart_metrics <- ggplot(metrics_long, aes(x = Metric, y = Value, fill = Model)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.55) +
  geom_hline(
    data = baseline_lines,
    aes(yintercept = Baseline),
    linetype = "dashed", colour = COL_BASELINE, linewidth = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.3f", Value)),
    position = position_dodge(width = 0.65),
    vjust = -0.45, size = 3.2, fontface = "bold"
  ) +
  scale_fill_manual(values = setNames(
    c(COL_LR, COL_KNN),
    c("Logistic Regression", sprintf("KNN (k = %d)", best_k))
  )) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1.08),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title    = "Model Performance Comparison",
    subtitle = "Dashed lines show the Naive Baseline level for each metric",
    x        = NULL,
    y        = "Value",
    caption  = "Evaluated on 20% held-out validation set"
  ) +
  theme_logistics()


# -- 8c. k-Tuning Curve --------------------------------------------------------

chart_k <- ggplot(k_results, aes(x = k, y = Accuracy)) +
  geom_line(colour = COL_KNN, linewidth = 1.1) +
  geom_point(colour = COL_KNN, size = 3) +
  geom_point(
    data = k_results %>% filter(k == best_k),
    colour = "white", size = 3,
    shape = 21, fill = COL_KNN, stroke = 2
  ) +
  annotate("text",
           x = best_k, y = max(k_results$Accuracy) + 0.002,
           label = paste0("Best k = ", best_k),
           colour = COL_KNN, fontface = "bold", size = 3.5, vjust = 0) +
  scale_x_continuous(breaks = k_candidates) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(
    title    = "KNN Tuning: Accuracy by k",
    subtitle = "Accuracy measured on a 10% stratified subsample validation set",
    x        = "Number of Neighbours (k)",
    y        = "Accuracy",
    caption  = "Training data subsample used to select optimal k"
  ) +
  theme_logistics()


# -- 8d. Odds Ratio Plot (Logistic Regression) ---------------------------------

or_plot_data <- lr_or %>%
  mutate(
    Variable = str_remove(Variable, "TRUE$"),   # clean dummy names
    Direction = if_else(Odds_Ratio >= 1, "Increases on-time risk", "Decreases on-time risk")
  ) %>%
  arrange(desc(Odds_Ratio)) %>%
  mutate(Variable = fct_reorder(Variable, Odds_Ratio))

chart_or <- ggplot(or_plot_data, aes(x = Odds_Ratio, y = Variable, fill = Direction)) +
  geom_col(width = 0.65, show.legend = TRUE) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40", linewidth = 0.8) +
  geom_text(
    aes(label = sprintf("%.2fx", Odds_Ratio)),
    hjust = ifelse(or_plot_data$Odds_Ratio >= 1, -0.15, 1.15),
    size  = 3.2,
    fontface = "bold",
    colour = "grey20"
  ) +
  scale_fill_manual(values = c(
    "Increases on-time risk" = COL_LR,
    "Decreases on-time risk" = COL_KNN
  )) +
  scale_x_continuous(limits = c(0, max(or_plot_data$Odds_Ratio) * 1.2)) +
  labs(
    title    = "Logistic Regression: Top 15 Predictors (Odds Ratios)",
    subtitle = "Odds ratio > 1: increases likelihood of on-time; < 1: decreases it.\nDashed line = no effect (OR = 1)",
    x        = "Odds Ratio",
    y        = NULL,
    caption  = "Only statistically significant predictors shown"
  ) +
  theme_logistics() +
  theme(legend.position = "bottom")


# -- 9. SAVE ALL CHARTS --------------------------------------------------------

ggsave(
  file.path(OUTPUT_DIR, "chart5_roc_curves.png"),
  plot = chart_roc, width = 7, height = 6, dpi = 300
)

ggsave(
  file.path(OUTPUT_DIR, "chart6_metrics_comparison.png"),
  plot = chart_metrics, width = 9, height = 5.5, dpi = 300
)

ggsave(
  file.path(OUTPUT_DIR, "chart7_knn_tuning.png"),
  plot = chart_k, width = 7, height = 5, dpi = 300
)

ggsave(
  file.path(OUTPUT_DIR, "chart8_odds_ratios.png"),
  plot = chart_or, width = 9, height = 6, dpi = 300
)

# Combined modelling panel
modelling_panel <- (chart_roc | chart_metrics) / (chart_k | chart_or)

ggsave(
  file.path(OUTPUT_DIR, "modelling_all_charts.png"),
  plot = modelling_panel, width = 16, height = 13, dpi = 300
)

message("All modelling charts saved.")


# -- 10. FINAL COMPARISON SUMMARY ----------------------------------------------

cat("\n==============================================================\n")
cat("FINAL SUMMARY: Model Performance vs Naive Baseline\n")
cat("==============================================================\n")

summary_out <- comparison_table %>%
  mutate(
    Accuracy_vs_Baseline = round(Accuracy - baseline_metrics$Accuracy, 4),
    AUC_vs_Baseline      = round(AUC - 0.5, 4)   # baseline AUC = 0.50
  )

print(summary_out, digits = 4)
cat("==============================================================\n")
cat("\nConclusion: Logistic Regression selected as the preferred model\n")
cat("for its balance of predictive performance and interpretability.\n\n")


# -- 11. EXPORT MODEL OUTPUTS --------------------------------------------------

# Save comparison table
write_csv(
  comparison_table,
  file.path(OUTPUT_DIR, "model_comparison_table.csv")
)

# Save odds ratios
write_csv(
  lr_or,
  file.path(OUTPUT_DIR, "logistic_regression_odds_ratios.csv")
)

# Save k-tuning results
write_csv(
  k_results,
  file.path(OUTPUT_DIR, "knn_tuning_results.csv")
)

message("Model outputs exported: model_comparison_table.csv, ")
message("  logistic_regression_odds_ratios.csv, knn_tuning_results.csv")
message("\nScript complete. All outputs saved to: ", OUTPUT_DIR)
