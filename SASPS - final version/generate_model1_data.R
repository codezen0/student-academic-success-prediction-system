# ====================================================================
# Generate Synthetic Data for Model 1 (Incoming Students - NO GWA)
# Features: shs_grade, family_income, admission_test_result
# ====================================================================

library(tidyverse)

set.seed(42)

NUM_STUDENTS <- 500
PROGRAMS <- c("bsed", "bit", "btled", "bsce", "bscome", "bscrim", "bsee", "bsme", "bsft", "bshm", "bstm", "bsit")

# Generate unique student IDs
id_pool <- sprintf("%06d-%d", 100000:999999, rep(1:3, length.out = 900000))
unique_ids <- sample(id_pool, NUM_STUDENTS, replace = FALSE)

# Create 1st year incoming students (1st semester only - they're just entering)
incoming_students <- tibble(
    student_id = unique_ids,
    program = sample(PROGRAMS, NUM_STUDENTS, replace = TRUE),
    gender = sample(c("male", "female"), NUM_STUDENTS, replace = TRUE),
    age = rnorm(NUM_STUDENTS, mean = 18, sd = 1.5) %>% round() %>% pmax(17) %>% pmin(25),

    # MODEL 1 FEATURES (NO GWA - they're incoming!)
    # Convert to categorical for database storage
    shs_grade_numeric = rnorm(NUM_STUDENTS, mean = 80, sd = 12) %>% round() %>% pmax(50) %>% pmin(100),
    family_income_numeric = sample(c(5000, 15000, 35000), NUM_STUDENTS, replace = TRUE, prob = c(0.3, 0.5, 0.2)),
    admission_test_result_numeric = rnorm(NUM_STUDENTS, mean = 70, sd = 15) %>% round() %>% pmax(40) %>% pmin(100),

    # Convert to categorical categories for database
    shs_grade = case_when(
        shs_grade_numeric >= 90 ~ "excellent",
        shs_grade_numeric >= 85 ~ "average",
        TRUE ~ "poor"
    ),
    family_income = case_when(
        family_income_numeric < 10000 ~ "low",
        family_income_numeric >= 10000 & family_income_numeric < 25000 ~ "medium",
        TRUE ~ "high"
    ),
    admission_test_result = case_when(
        admission_test_result_numeric >= 80 ~ "excellent",
        admission_test_result_numeric >= 70 ~ "average",
        TRUE ~ "poor"
    ),

    # Target variable - based on business logic
    academic_success = case_when(
        shs_grade_numeric >= 80 & admission_test_result_numeric >= 75 ~ "pass",
        shs_grade_numeric < 70 | admission_test_result_numeric < 60 ~ "fail",
        TRUE ~ sample(c("pass", "fail"), 1)
    ) %>% rep(length.out = NUM_STUDENTS),
    semester = 1,
    year_level = 1,
    academic_year = 2022
) %>%
    select(-ends_with("_numeric")) # Remove numeric versions, keep only categorical

# Write to CSV
write.csv(incoming_students, "model1_incoming_students_2022_sem1.csv", row.names = FALSE)
message("✓ Created: model1_incoming_students_2022_sem1.csv (500 students)")
message("  - Features: shs_grade, family_income, admission_test_result")
message("  - No GWA column (these are incoming students)")

# Show summary
cat("\n=== DATASET SUMMARY ===\n")
cat("Total Students:", nrow(incoming_students), "\n")
cat("PASS:", sum(incoming_students$academic_success == "pass"), "\n")
cat("FAIL:", sum(incoming_students$academic_success == "fail"), "\n")
cat("\nSample (first 10 rows):\n")
print(head(incoming_students, 10))
