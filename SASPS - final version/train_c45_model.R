# ============================================================
# TRAIN C4.5 DECISION TREE MODEL FOR STUDENT PREDICTION
# Generate training and test datasets with model predictions
# ============================================================

library(tidyverse)
library(RWeka) # For J48 (C4.5 implementation)
library(caret)

# ============================================================
# 1. LOAD GENERATED STUDENT DATA
# ============================================================

cat("\n📂 Loading student data from CSV files...\n")

# Load all semesters across 4 academic years
csv_files <- list.files(pattern = "^student_data_(1st|2nd)_20[0-9]{2}\\.csv$", full.names = TRUE)
if (length(csv_files) == 0) stop("No student data CSV files found. Run generate_longitudinal_data.R first.")

all_data <- bind_rows(lapply(csv_files, read.csv, stringsAsFactors = FALSE))

cat("✅ Loaded", nrow(all_data), "student records from", length(csv_files), "CSV files\n")

# ============================================================
# 2. PREPARE DATA FOR TRAINING
# ============================================================

cat("\n🔧 Preparing data for C4.5 model training...\n")

# Select features and target variable (7 features + target)
training_data <- all_data %>%
    select(
        gwa,
        shs_grade,
        family_income,
        admission_test_result,
        attendance_rate,
        failed_subjects,
        gwa_trend,
        academic_success
    ) %>%
    mutate(
        # Convert target to factor (required for classification)
        academic_success = factor(academic_success, levels = c("pass", "fail")),
        # Ensure numeric features are numeric
        gwa = as.numeric(gwa),
        shs_grade = as.numeric(shs_grade),
        family_income = as.numeric(family_income),
        admission_test_result = as.numeric(admission_test_result),
        attendance_rate = as.numeric(attendance_rate),
        failed_subjects = as.numeric(failed_subjects),
        # gwa_trend is categorical
        gwa_trend = factor(gwa_trend, levels = c("improving", "stable", "declining"))
    ) %>%
    # Remove any NA values
    na.omit()

cat("✅ Prepared", nrow(training_data), "records for training\n")
cat("   Features: gwa, shs_grade, family_income, admission_test_result, attendance_rate, failed_subjects, gwa_trend\n")
cat("   Target: academic_success (pass / fail)\n")

# ============================================================
# 3. SPLIT DATA INTO TRAINING AND TEST SETS
# ============================================================

cat("\n📊 Splitting data into training (70%) and test (30%) sets...\n")

set.seed(42)
split_index <- createDataPartition(training_data$academic_success,
    p = 0.7,
    list = FALSE
)

training_set <- training_data[split_index, ]
test_set <- training_data[-split_index, ]

cat("✅ Training set:", nrow(training_set), "records\n")
cat("✅ Test set:", nrow(test_set), "records\n")

# ============================================================
# 4. TRAIN C4.5 (J48) DECISION TREE MODEL
# ============================================================

cat("\n🌳 Training C4.5 Decision Tree Model...\n")

# Train J48 (C4.5 implementation in R)
c45_model <- J48(
    academic_success ~ gwa + shs_grade + family_income + admission_test_result +
        attendance_rate + failed_subjects + gwa_trend,
    data = training_set,
    control = Weka_control(
        C = 0.25, # Confidence factor for pruning
        M = 2 # Minimum instances per leaf
    )
)

cat("✅ Model trained successfully\n")

# Display model summary
cat("\n📋 Model Summary:\n")
print(c45_model)

# ============================================================
# 5. MAKE PREDICTIONS ON TEST SET
# ============================================================

cat("\n🔮 Making predictions on test set...\n")

# Get predictions
test_predictions <- predict(c45_model, test_set)

# Create predictions dataframe
predictions_df <- test_set %>%
    mutate(
        predicted_class = test_predictions,
        actual_class = academic_success,
        match = if_else(predicted_class == actual_class, "✓", "✗")
    )

cat("✅ Made predictions for", nrow(predictions_df), "test records\n")

# ============================================================
# 6. CALCULATE MODEL PERFORMANCE METRICS
# ============================================================

cat("\n📈 Calculating model performance metrics...\n")

# Confusion matrix
confusion <- table(
    Predicted = predictions_df$predicted_class,
    Actual = predictions_df$actual_class
)

cat("\nConfusion Matrix:\n")
print(confusion)

# Accuracy
accuracy <- sum(predictions_df$match == "✓") / nrow(predictions_df)
cat("\n✅ Accuracy:", round(accuracy * 100, 2), "%\n")

# Precision, Recall, F1 for fail class
TP <- sum(predictions_df$predicted_class == "fail" & predictions_df$actual_class == "fail")
FP <- sum(predictions_df$predicted_class == "fail" & predictions_df$actual_class == "pass")
FN <- sum(predictions_df$predicted_class == "pass" & predictions_df$actual_class == "fail")

precision <- if ((TP + FP) > 0) TP / (TP + FP) else 0
recall <- if ((TP + FN) > 0) TP / (TP + FN) else 0
f1 <- if ((precision + recall) > 0) 2 * (precision * recall) / (precision + recall) else 0

cat("Precision (fail):", round(precision, 4), "\n")
cat("Recall (fail):", round(recall, 4), "\n")
cat("F1-Score (fail):", round(f1, 4), "\n")

# ============================================================
# 7. GENERATE TRAINING DATASET CSV
# ============================================================

cat("\n📁 Generating training dataset CSV...\n")

timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

# Create a combined training dataset CSV with features and target
training_csv_full <- training_data %>%
    arrange(gwa)

training_csv_filename <- paste0("training_dataset_c45_", timestamp, ".csv")
write.csv(training_csv_full, training_csv_filename, row.names = FALSE)
cat("✅ Exported:", training_csv_filename, "\n")

# Create balanced training dataset (stratified)
# Useful for imbalanced classification problems
training_csv_balanced <- training_data %>%
    group_by(academic_success) %>%
    sample_n(size = min(table(training_data$academic_success))) %>%
    ungroup() %>%
    arrange(gwa)

training_csv_balanced_filename <- paste0("training_dataset_c45_balanced_", timestamp, ".csv")
write.csv(training_csv_balanced, training_csv_balanced_filename, row.names = FALSE)
cat("✅ Exported:", training_csv_balanced_filename, "\n")

# ============================================================
# 8. GENERATE PREDICTIONS CSV (FOR DEPLOYMENT)
# ============================================================

cat("\n📁 Generating predictions CSV for deployment...\n")

# Make predictions on entire dataset
all_predictions <- predict(c45_model, training_data)

pred_probs <- predict(c45_model, training_data, type = "probability")
deployment_predictions <- training_data %>%
    mutate(
        predicted_class = all_predictions,
        probability_pass = pred_probs[, "pass"],
        probability_fail = pred_probs[, "fail"]
    ) %>%
    select(
        gwa, shs_grade, family_income, admission_test_result,
        attendance_rate, failed_subjects, gwa_trend,
        actual_status = academic_success,
        predicted_status = predicted_class,
        probability_pass, probability_fail
    )

predictions_csv_filename <- paste0("c45_predictions_", timestamp, ".csv")
write.csv(deployment_predictions, predictions_csv_filename, row.names = FALSE)
cat("✅ Exported:", predictions_csv_filename, "\n")

# ============================================================
# 9. GENERATE MODEL METADATA CSV
# ============================================================

cat("\n📁 Generating model metadata...\n")

model_metadata <- data.frame(
    model_type = "C4.5 Decision Tree",
    algorithm = "J48",
    features = "gwa, shs_grade, family_income, admission_test_result, attendance_rate, failed_subjects, gwa_trend",
    target_variable = "academic_success (pass / fail)",
    training_records = nrow(training_set),
    test_records = nrow(test_set),
    total_records = nrow(training_data),
    accuracy = round(accuracy, 4),
    precision = round(precision, 4),
    recall = round(recall, 4),
    f1_score = round(f1, 4),
    confidence_factor = 0.25,
    min_leaf_instances = 2,
    generated_at = Sys.time(),
    stringsAsFactors = FALSE
)

metadata_filename <- paste0("c45_model_metadata_", timestamp, ".csv")
write.csv(model_metadata, metadata_filename, row.names = FALSE)
cat("✅ Exported:", metadata_filename, "\n")

# ============================================================
# 10. SUMMARY
# ============================================================

cat("\n📊 SUMMARY\n")
cat("=====================================\n")
cat("Total Records Processed:", nrow(training_data), "\n")
cat("Training Set Size:", nrow(training_set), "\n")
cat("Test Set Size:", nrow(test_set), "\n")
cat("\nModel Performance:\n")
cat("  Accuracy:", round(accuracy * 100, 2), "%\n")
cat("  Precision:", round(precision, 4), "\n")
cat("  Recall:", round(recall, 4), "\n")
cat("  F1-Score:", round(f1, 4), "\n")

cat("\nGenerated Files:\n")
cat("  1.", training_csv_filename, "\n")
cat("  2.", training_csv_balanced_filename, "\n")
cat("  3.", predictions_csv_filename, "\n")
cat("  4.", metadata_filename, "\n")

cat("\n🎉 C4.5 Model Training Complete!\n")
cat("=====================================\n")
