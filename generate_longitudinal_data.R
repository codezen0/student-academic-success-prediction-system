# ============================================================
# GENERATE LONGITUDINAL STUDENT DATA (AY 2022-2025)
# 500 unique students tracked from 1st to 3rd year
# with realistic progression and new attributes
# ============================================================

library(tidyverse)

# ============================================================
# CONFIGURATION
# ============================================================

set.seed(42)

NUM_STUDENTS <- 1000
ACADEMIC_YEARS <- c(2022, 2023, 2024, 2025)
SEMESTERS <- c(1, 2)

PROGRAMS <- c(
    "bsed", "bit", "btled", "bsce", "bscome", "bscrim",
    "bsee", "bsme", "bsft", "bshm", "bstm", "bsit"
)

# Output directory for organization
EXPORT_DIR <- "sasps_data_export"
if (!dir.exists(EXPORT_DIR)) dir.create(EXPORT_DIR)

# ============================================================
# HELPER: Generate unique student IDs
# ============================================================

id_pool <- sprintf(
    "%06d-%d",
    100000:999999,
    rep(1:3, length.out = 900000)
)
unique_ids <- sample(id_pool, NUM_STUDENTS, replace = FALSE)

# ============================================================
# CREATE MASTER STUDENT RECORDS (STATIC ATTRIBUTES)
# These stay CONSTANT across all semesters for each student
# ============================================================

cat("\n📊 Generating", NUM_STUDENTS, "students with longitudinal data...\n")

students_master <- data.frame(
    student_id = unique_ids,
    program = sample(PROGRAMS, NUM_STUDENTS, replace = TRUE),
    gender = sample(c("male", "female"), NUM_STUDENTS, replace = TRUE),
    age_at_entry = sample(17:21, NUM_STUDENTS, replace = TRUE, prob = c(0.1, 0.4, 0.3, 0.15, 0.05)),
    # Add a few students with significantly lower shs_grade to simulate entry risk
    shs_grade = c(
        round(runif(NUM_STUDENTS - 50, 80, 98), 2),
        round(runif(50, 68, 78), 2)
    ),
    family_income = sample(c(8000, 12000, 18000, 25000, 35000, 50000), NUM_STUDENTS, replace = TRUE, prob = c(0.15, 0.25, 0.25, 0.2, 0.1, 0.05)),
    admission_test_result = c(
        sample(65:100, NUM_STUDENTS - 50, replace = TRUE),
        sample(40:65, 50, replace = TRUE)
    ),
    study_load = sample(c("full_time", "part_time"), NUM_STUDENTS, replace = TRUE, prob = c(0.85, 0.15)),
    scholarship_status = sample(c("scholar", "non_scholar"), NUM_STUDENTS, replace = TRUE, prob = c(0.3, 0.7)),
    # Ensure everyone enters in 2022 so they have FULL history by 2025
    # This makes Model 1 and Model 2 counts consistent (1000 each)
    entry_year = 2022,
    # Assign a GWA trend tendency (hidden driver for realistic progression)
    gwa_tendency = sample(c("improving", "declining", "stable", "volatile"), NUM_STUDENTS, replace = TRUE, prob = c(0.25, 0.20, 0.35, 0.20)),

    # --- NEW ATTRIBUTES ---
    shs_strand = sample(c("STEM", "ABM", "HUMSS", "GAS", "TVL"), NUM_STUDENTS, replace = TRUE),
    shs_type = sample(c("Public", "Private"), NUM_STUDENTS, replace = TRUE, prob = c(0.7, 0.3)),
    parent_education = sample(c("Elementary", "High School", "College Graduate", "Post-Graduate"), NUM_STUDENTS, replace = TRUE, prob = c(0.2, 0.4, 0.3, 0.1)),
    commute_distance = sample(c("Near", "Moderate", "Far"), NUM_STUDENTS, replace = TRUE, prob = c(0.4, 0.4, 0.2)),
    is_first_gen = sample(c("Yes", "No"), NUM_STUDENTS, replace = TRUE, prob = c(0.4, 0.6)),
    stringsAsFactors = FALSE
)

# Initial GWA is influenced by SHS grade + admission test + profile
students_master$initial_gwa <- with(students_master, {
    # Base calculation
    base <- 4.5 - (shs_grade / 100) * 2.2 - (admission_test_result / 100) * 0.6

    # SHS Type bonus (Private school prep)
    base <- base - ifelse(shs_type == "Private", 0.1, 0)

    # STEM alignment for Engineering (BSCE, BSEE, BSME, BSCOME) and IT (BSIT)
    is_stem_program <- program %in% c("bsce", "bsee", "bsme", "bscome", "bsit")
    base <- base - ifelse(is_stem_program & shs_strand == "STEM", 0.15, 0)

    # GAS/TVL penalty for specialized programs
    base <- base + ifelse(is_stem_program & shs_strand %in% c("GAS", "TVL"), 0.1, 0)

    noise <- runif(NUM_STUDENTS, -0.1, 0.4) # Skew noise worse
    pmax(1.0, pmin(3.0, base + noise))
})

cat("✅ Generated", nrow(students_master), "unique students\n")

# ============================================================
# GENERATE SEMESTER-BY-SEMESTER DATA
# Each student appears in semesters based on their entry year
# Year level progresses: 1st → 2nd → 3rd (max 3 years = 6 semesters)
# ============================================================

cat("\n📁 Generating semester data with realistic progression...\n")

all_records <- list()
record_count <- 0

# Track cumulative state per student
student_state <- list()
for (i in 1:NUM_STUDENTS) {
    student_state[[i]] <- list(
        prev_gwa = students_master$initial_gwa[i],
        cumulative_failures = 0,
        is_irregular = "no",
        current_year_level = 1, # Start at 1st year
        semesters_in_current_level = 0
    )
}

for (year in ACADEMIC_YEARS) {
    for (sem in SEMESTERS) {
        semester_records <- list()

        for (i in 1:NUM_STUDENTS) {
            s <- students_master[i, ]
            state <- student_state[[i]]

            # Only generate data if student has already entered
            if (year < s$entry_year) next

            # --- IRREGULAR STOP-OUT LOGIC ---
            # If irregular, 15% chance to miss a semester (Stop-out)
            # This creates the "inconsistent years" / gaps in history requested
            if (state$is_irregular == "yes" && runif(1) < 0.15) next

            # --- YEAR LEVEL PROGRESSION LOGIC ---
            # Students progress after 2 semesters in a level,
            # UNLESS they have too many cumulative failures (Irregularity)
            year_level <- state$current_year_level

            # Max 4th year in this simulation (though mostly 1st-3rd)
            if (year_level > 4) next

            # ---- DYNAMIC ATTRIBUTES (evolve each semester) ----
            # ... (keep GWA/Attendance logic similar but stable)
            prev_gwa <- state$prev_gwa
            gwa_change <- switch(s$gwa_tendency,
                "improving" = runif(1, 0.02, 0.12),
                "declining" = runif(1, -0.15, -0.03),
                "stable" = runif(1, -0.05, 0.05),
                "volatile" = runif(1, -0.20, 0.20)
            )

            if (state$cumulative_failures >= 3) gwa_change <- gwa_change - runif(1, 0.05, 0.10)

            current_gwa <- max(1.0, min(3.0, prev_gwa + gwa_change))

            # Attendance rate - correlated with GWA and failures
            base_attendance <- runif(1, 80, 99)
            if (current_gwa > 2.5) base_attendance <- base_attendance - runif(1, 10, 20)
            attendance_rate <- max(40, min(100, round(base_attendance, 1)))

            # Failed subjects - correlated with low GWA
            fail_prob <- 0.05
            if (current_gwa > 2.2) fail_prob <- fail_prob + 0.20
            if (current_gwa > 2.7) fail_prob <- fail_prob + 0.40

            failed_subjects <- 0
            if (runif(1) < fail_prob) {
                failed_subjects <- sample(1:4, 1, prob = c(0.5, 0.3, 0.15, 0.05))
            }

            # Update cumulative state
            new_cumulative <- state$cumulative_failures + failed_subjects
            is_irregular <- if (new_cumulative >= 3 || state$is_irregular == "yes") "yes" else "no"

            # Determine success
            academic_success <- if (current_gwa < 2.4 && failed_subjects == 0) "pass" else "fail"

            # Years since entry for age calculation
            years_since_entry <- year - s$entry_year
            current_age <- s$age_at_entry + years_since_entry

            # Build record
            record_count <- record_count + 1
            semester_records[[length(semester_records) + 1]] <- data.frame(
                student_id = s$student_id,
                academic_year = year,
                semester = sem,
                year_level = year_level,
                program = s$program,
                age = current_age,
                gender = s$gender,
                gwa = round(current_gwa, 2),
                shs_grade = s$shs_grade,
                family_income = s$family_income,
                admission_test_result = s$admission_test_result,
                attendance_rate = attendance_rate,
                failed_subjects = failed_subjects,
                cumulative_failures = new_cumulative,
                gwa_trend = if (current_gwa < prev_gwa) "improving" else if (current_gwa > prev_gwa) "declining" else "stable",
                study_load = s$study_load,
                is_irregular = is_irregular,
                scholarship_status = s$scholarship_status,
                shs_strand = s$shs_strand,
                shs_type = s$shs_type,
                parent_education = s$parent_education,
                commute_distance = s$commute_distance,
                is_first_gen = s$is_first_gen,
                academic_success = academic_success,
                stringsAsFactors = FALSE
            )

            # --- UPDATE STATE FOR NEXT SEMESTER ---
            student_state[[i]]$prev_gwa <- current_gwa
            student_state[[i]]$cumulative_failures <- new_cumulative
            student_state[[i]]$is_irregular <- is_irregular

            # Progress year level every 2 semesters
            student_state[[i]]$semesters_in_current_level <- state$semesters_in_current_level + 1
            if (student_state[[i]]$semesters_in_current_level >= 2) {
                # Stricter progression check for irregular students
                fail_threshold <- if (is_irregular == "yes") 4 else 6

                if (new_cumulative < fail_threshold) {
                    student_state[[i]]$current_year_level <- state$current_year_level + 1
                    student_state[[i]]$semesters_in_current_level <- 0
                } else {
                    # Stay in same level for another 2 semesters (Repeating)
                    student_state[[i]]$semesters_in_current_level <- 0
                }
            }
        }

        if (length(semester_records) > 0) {
            semester_df <- bind_rows(semester_records)
            all_records[[length(all_records) + 1]] <- semester_df

            # Export STRIPPED CSV for longitudinal dashboard (Model 2)
            # This follows the user request to remove Model 1 (SHS) attributes from Model 2 data
            stripped_df <- semester_df %>%
                select(
                    student_id, academic_year, semester, year_level, program, gender, age,
                    gwa, attendance_rate, failed_subjects, cumulative_failures,
                    gwa_trend, study_load, is_irregular, scholarship_status
                )

            csv_filename <- paste0(
                "student_data_",
                ifelse(sem == 1, "1st", "2nd"),
                "_", year, ".csv"
            )
            write.csv(stripped_df, file.path(EXPORT_DIR, csv_filename), row.names = FALSE)
            cat("✅ Exported:", file.path(EXPORT_DIR, csv_filename), "-", nrow(stripped_df), "records\n")
        }
    }
}

# ============================================================
# COMBINED DATASETS
# ============================================================

cat("\n📦 Creating combined datasets...\n")
combined_df <- bind_rows(all_records)

# 1. Full history (for dashboard simulation)
write.csv(combined_df, file.path(EXPORT_DIR, "student_data_history_combined.csv"), row.names = FALSE)
cat("✅ Exported:", file.path(EXPORT_DIR, "student_data_history_combined.csv"), "(Full history)\n")

# 2. Clean training dataset — Model 2 (Continuing - Includes GWA)
# Strictly excludes entry-only attributes (covered in Model 1)
training_model2 <- combined_df %>%
    select(
        # student_id,
        program,
        gender,
        age,
        # academic_year,
        year_level,
        semester,
        gwa,
        attendance_rate,
        failed_subjects,
        cumulative_failures,
        gwa_trend,
        study_load,
        is_irregular,
        scholarship_status,
        academic_success
    )

write.csv(training_model2, file.path(EXPORT_DIR, "student_training_clean_model2.csv"), row.names = FALSE)
cat("✅ Exported:", file.path(EXPORT_DIR, "student_training_clean_model2.csv"), "(Model 2 features)\n")

# 3. Clean training dataset — Model 1 (Incoming - No GWA)
# Only uses attributes available AT ENTRY
training_model1 <- combined_df %>%
    filter(year_level == 1, semester == 1) %>%
    group_by(student_id) %>%
    slice(1) %>%
    ungroup() %>%
    select(
        student_id,
        academic_year,
        semester,
        program,
        gender,
        age,
        shs_grade,
        family_income,
        admission_test_result,
        shs_strand,
        shs_type,
        parent_education,
        commute_distance,
        is_first_gen,
        academic_success
    )

# Export clean training data (Exclude IDs for Model Training)
write.csv(training_model1 %>% select(-student_id, -academic_year),
    file.path(EXPORT_DIR, "student_model1_training_clean.csv"),
    row.names = FALSE
)
cat("✅ Exported:", file.path(EXPORT_DIR, "student_model1_training_clean.csv"), "(Model 1 features)\n")
cat("   Distribution:\n")
print(table(training_model1$academic_success))

# 4. Sample Prediction File for Model 1
# Use the UNIQUE student population to ensure consistency with Model 2
set.seed(123)
model1_prediction_sample <- training_model1

# Shuffle the sample
model1_prediction_sample <- model1_prediction_sample[sample(nrow(model1_prediction_sample)), ]

model1_prediction_sample <- model1_prediction_sample %>%
    mutate(
        academic_year = 2026,
        semester = 1
    ) %>%
    select(
        student_id, academic_year, semester, program, gender, age,
        shs_grade, family_income, admission_test_result,
        shs_strand, shs_type, parent_education, commute_distance, is_first_gen
    )

write.csv(model1_prediction_sample, file.path(EXPORT_DIR, "student_model1_sample.csv"), row.names = FALSE)
cat("✅ Exported:", file.path(EXPORT_DIR, "student_model1_sample.csv"), "(Full cohort of", nrow(model1_prediction_sample), "students)\n")


# ============================================================
# SUMMARY
# ============================================================

cat("\n📊 SUMMARY STATISTICS\n")
cat("=====================================\n")
cat("Total Unique Students:", NUM_STUDENTS, "\n")
cat("Academic Years: 2022-2025\n")
cat("Semesters per Year: 2 (1st & 2nd)\n")
cat("Year Level Range: 1st to 4th\n")
cat("Total CSV Files Created: 12 (8 yearly + 2 training + 1 history + 1 sample)\n")
cat("\nNew attributes added:\n")
cat("  - attendance_rate (40-100%)\n")
cat("  - failed_subjects (0-4 per semester)\n")
cat("  - cumulative_failures (running total)\n")
cat("  - gwa_trend (improving/stable/declining)\n")
cat("  - gwa_change (numeric difference)\n")
cat("  - study_load (full_time/part_time)\n")
cat("  - is_irregular (yes/no)\n")
cat("  - scholarship_status (scholar/non_scholar)\n")
cat("\nAll students are tracked consistently across semesters.\n")
cat("Static attributes (program, gender, shs_grade, etc.) remain constant.\n")
cat("Dynamic attributes (gwa, attendance, failures) evolve realistically.\n")
