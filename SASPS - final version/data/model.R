# ======================================================================
# TRAIN C4.5 (J48) MODEL — FINAL VERSION FOR NEW DATASET STRUCTURE
# Saves: model_c45.rds, model_metadata.json
# ======================================================================

library(RWeka)
library(caret)
library(dplyr)
library(jsonlite)

cat("\n=== SASPS MODEL TRAINING — NEW DATA STRUCTURE ===\n")

# ----------------------------------------------------------------------
# 1. LOAD DATASET
# ----------------------------------------------------------------------
file_path <- "training_dataset.csv"   # <-- change if needed

if (!file.exists(file_path)) {
  stop(paste("ERROR: Training dataset not found:", file_path))
}

cat("Loading:", file_path, "\n")
data <- read.csv(file_path, stringsAsFactors = FALSE)

# ----------------------------------------------------------------------
# 2. EXPECTED COLUMNS
# ----------------------------------------------------------------------
required_cols <- c(
  "student_id",
  "age",
  "gender",
  "program",
  "shs_gpa",
  "pre_admission_score",
  "household_income",
  "yearlevel",
  "academic_status"
)

missing <- setdiff(required_cols, names(data))
if (length(missing) > 0) {
  stop(paste("ERROR: Missing columns:", paste(missing, collapse = ", ")))
}

# ----------------------------------------------------------------------
# 3. CLEAN COLUMN NAMES
# ----------------------------------------------------------------------
names(data) <- gsub("\\s+", "_", tolower(names(data)))

# ----------------------------------------------------------------------
# 4. REMOVE NON-PREDICTIVE IDENTIFIERS
# ----------------------------------------------------------------------
if ("student_id" %in% names(data)) {
  data$student_id <- NULL
}

# ----------------------------------------------------------------------
# 5. CLEAN CHARACTER COLUMNS → FACTORS
# ----------------------------------------------------------------------
clean_factor <- function(x) {
  if (is.character(x)) {
    x <- trimws(x)
    x <- gsub(" ", "_", x)
    return(factor(x))
  }
  return(x)
}

cat("Cleaning character variables → factors...\n")
data[] <- lapply(data, clean_factor)

# ----------------------------------------------------------------------
# 6. CREATE BINARY TARGET: academic_status → Dropout / Pass
# ----------------------------------------------------------------------
cat("Mapping academic_status → Dropout...\n")

data$Dropout <- factor(
  ifelse(tolower(as.character(data$academic_status)) == "success",
         "Pass", "Dropout"),
  levels = c("Pass", "Dropout")
)

data$academic_status <- NULL  # remove original column

# ----------------------------------------------------------------------
# 7. REMOVE NA ROWS
# ----------------------------------------------------------------------
before <- nrow(data)
data <- na.omit(data)
cat("Removed", before - nrow(data), "rows with NA\n")

# ----------------------------------------------------------------------
# 8. REMOVE CONSTANT COLUMNS
# ----------------------------------------------------------------------
constant_cols <- names(data)[sapply(data, function(x) length(unique(x)) <= 1)]
if (length(constant_cols) > 0) {
  cat("Dropping constant columns:", paste(constant_cols, collapse=", "), "\n")
  data <- data[, !(names(data) %in% constant_cols)]
}

# ----------------------------------------------------------------------
# 9. SPLIT TRAIN/TEST (70/30)
# ----------------------------------------------------------------------
set.seed(123)
cat("Splitting dataset 70/30...\n")

idx <- caret::createDataPartition(data$Dropout, p = 0.7, list = FALSE)
train <- data[idx, ]
test  <- data[-idx, ]

cat("Train rows:", nrow(train), "\n")
cat("Test  rows:", nrow(test), "\n")

# ----------------------------------------------------------------------
# 10. TRAIN J48 MODEL
# ----------------------------------------------------------------------
cat("\nTraining J48 model...\n")

model_c45 <- RWeka::J48(Dropout ~ ., data = train)

if (is.null(model_c45$classifier)) {
  stop("FATAL ERROR: J48 returned NULL — RWeka Java failure.")
}

cat("\n=== DECISION TREE ===\n")
print(model_c45)

# ----------------------------------------------------------------------
# 11. EVALUATE
# ----------------------------------------------------------------------
cat("\nEvaluating model...\n")

pred <- predict(model_c45, test)
cm <- caret::confusionMatrix(pred, test$Dropout)
accuracy <- cm$overall["Accuracy"]

cat("\nAccuracy:", accuracy, "\n")

# ----------------------------------------------------------------------
# 12. SAVE MODEL (RDS, SAFE FOR SHINY)
# ----------------------------------------------------------------------
saveRDS(model_c45, "model_c45.rds")
saveRDS(cm, "model_confusion_matrix.rds")
saveRDS(accuracy, "model_accuracy.rds")

cat("✔ Saved: model_c45.rds\n")

# ----------------------------------------------------------------------
# 13. SAVE METADATA (to match Shiny loader)
# ----------------------------------------------------------------------
metadata <- list(
  features = setdiff(names(train), "Dropout"),
  factor_levels = lapply(train, function(col) {
    if (is.factor(col)) levels(col) else NULL
  }),
  algorithm = "J48",
  target = "Dropout",
  train_split = 0.7
)

write(
  jsonlite::toJSON(metadata, pretty = TRUE, auto_unbox = TRUE),
  "model_metadata.json"
)

cat("✔ Saved: model_metadata.json\n")

cat("\n=== MODEL READY FOR SHINY ===\n")
