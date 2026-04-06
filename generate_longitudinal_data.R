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

NUM_STUDENTS <- 1500
ACADEMIC_YEARS <- c(2022, 2023, 2024, 2025)
SEMESTERS <- c(1, 2)

PROGRAMS <- c(
    "bsed", "bit", "btled", "bsce", "bscome", "bscrim",
    "bsee", "bsme", "bsft", "bshm", "bstm", "bsit"
)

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
    # Each student enters in a specific year → progresses 1st → 2nd → 3rd
    entry_year = sample(ACADEMIC_YEARS, NUM_STUDENTS, replace = TRUE, prob = c(0.25, 0.25, 0.25, 0.25)),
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
        is_irregular = "no"
    )
}

for (year in ACADEMIC_YEARS) {
    for (sem in SEMESTERS) {
        semester_records <- list()

        for (i in 1:NUM_STUDENTS) {
            s <- students_master[i, ]
            state <- student_state[[i]]

            # Calculate current year level based on entry year
            years_since_entry <- year - s$entry_year
            year_level <- years_since_entry + 1

            # Only generate data for students in Year 1-3 range
            if (year_level < 1 || year_level > 3) next

            # ---- DYNAMIC ATTRIBUTES (evolve each semester) ----

            # GWA progression based on tendency
            prev_gwa <- state$prev_gwa
            gwa_change <- switch(s$gwa_tendency,
                "improving" = runif(1, 0.02, 0.12),
                "declining" = runif(1, -0.15, -0.03),
                "stable" = runif(1, -0.05, 0.05),
                "volatile" = runif(1, -0.20, 0.20)
            )

            # Extra penalty for students with many failures
            if (state$cumulative_failures >= 3) {
                gwa_change <- gwa_change - runif(1, 0.02, 0.08)
            }

            # Part-time students have slightly worse trajectory
            if (s$study_load == "part_time") {
                gwa_change <- gwa_change - runif(1, 0.01, 0.05)
            }

            current_gwa <- max(1.0, min(3.0, prev_gwa + gwa_change))

            # GWA trend (compared to previous semester)
            actual_change <- current_gwa - prev_gwa
            gwa_trend <- if (actual_change > 0.05) {
                "declining" # Higher GWA number = worse in Philippine system
            } else if (actual_change < -0.05) {
                "improving"
            } else {
                "stable"
            }

            # Attendance rate — correlated with GWA and failures
            base_attendance <- runif(1, 78, 98)
            if (current_gwa > 2.4) base_attendance <- base_attendance - runif(1, 10, 25)
            if (s$shs_grade < 75) base_attendance <- base_attendance - runif(1, 5, 15)
            if (s$study_load == "part_time") base_attendance <- base_attendance - runif(1, 3, 10)
            if (s$commute_distance == "Far") base_attendance <- base_attendance - runif(1, 8, 20)
            if (state$cumulative_failures >= 2) base_attendance <- base_attendance - runif(1, 3, 8)
            attendance_rate <- max(35, min(100, round(base_attendance, 1)))

            # Failed subjects — correlated with low GWA and attendance
            fail_prob <- 0
            if (current_gwa > 2.0) fail_prob <- fail_prob + 0.15
            if (current_gwa > 2.4) fail_prob <- fail_prob + 0.30
            if (current_gwa > 2.7) fail_prob <- fail_prob + 0.25
            if (attendance_rate < 80) fail_prob <- fail_prob + 0.20
            if (attendance_rate < 65) fail_prob <- fail_prob + 0.20

            # Direct entry risk (Model 1 factors)
            if (year_level == 1 && s$shs_grade < 75) fail_prob <- fail_prob + 0.25
            if (year_level == 1 && s$admission_test_result < 60) fail_prob <- fail_prob + 0.15

            if (s$family_income <= 12000) fail_prob <- fail_prob + 0.05

            # Generate number of failed subjects (0-5)
            if (runif(1) < fail_prob) {
                failed_subjects <- sample(1:5, 1, prob = c(0.40, 0.30, 0.15, 0.10, 0.05))
            } else {
                # Small chance of failure even without high risk
                failed_subjects <- if (runif(1) < 0.05) 1 else 0
            }

            # Update cumulative failures
            new_cumulative <- state$cumulative_failures + failed_subjects

            # Is irregular? (if they have cumulative failures >= 3, or became irregular before)
            is_irregular <- if (new_cumulative >= 3 || state$is_irregular == "yes") "yes" else "no"

            # Adjust GWA change based on parent education (High education -> more stability)
            stability_bonus <- if (s$parent_education %in% c("College Graduate", "Post-Graduate")) 0.02 else 0
            if (s$is_first_gen == "Yes") stability_bonus <- stability_bonus - 0.02

            # Determine academic success for this semester
            # A student fails if they have ANY failures OR GWA > 2.4 (at-risk)
            academic_success <- if (current_gwa < 2.4 && failed_subjects == 0) "pass" else "fail"

            # Age = entry age + years since entry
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
                gwa_trend = gwa_trend,
                gwa_change = round(actual_change, 3),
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

            # Update state for next semester
            student_state[[i]]$prev_gwa <- current_gwa
            student_state[[i]]$cumulative_failures <- new_cumulative
            student_state[[i]]$is_irregular <- is_irregular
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
            write.csv(stripped_df, csv_filename, row.names = FALSE)
            cat("✅ Exported:", csv_filename, "-", nrow(stripped_df), "records\n")
        }
    }
}

# ============================================================
# COMBINED DATASETS
# ============================================================

cat("\n📦 Creating combined datasets...\n")
combined_df <- bind_rows(all_records)

# 1. Full history (for dashboard simulation)
write.csv(combined_df, "student_data_history_combined.csv", row.names = FALSE)
cat("✅ Exported: student_data_history_combined.csv (Full history)\n")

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

write.csv(training_model2, "student_training_clean_model2.csv", row.names = FALSE)
cat("✅ Exported: student_training_clean_model2.csv (Model 2 features)\n")

# 3. Clean training dataset — Model 1 (Incoming - No GWA)
# Only uses attributes available AT ENTRY
training_model1 <- combined_df %>%
    filter(year_level == 1, semester == 1) %>% # Use 1st-year, 1st-sem records
    select(
        # student_id,
        # academic_year,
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

write.csv(training_model1, "student_model1_training_clean.csv", row.names = FALSE)
cat("✅ Exported: student_model1_training_clean.csv (Model 1 features)\n")
cat("   Distribution:\n")
print(table(training_model1$academic_success))

# 4. Sample Prediction File for Model 1 (No target, No GWA)
# ENSURE A MIX OF PASS AND FAIL CASES (Stratified sampling)
fails <- training_model1[training_model1$academic_success == "fail", ]
passes <- training_model1[training_model1$academic_success == "pass", ]

num_fails <- min(nrow(fails), 200) # 20% risk ratio for testing
num_passes <- 1000 - num_fails

set.seed(123)
model1_prediction_sample <- bind_rows(
    fails[sample(nrow(fails), num_fails), ],
    passes[sample(nrow(passes), num_passes), ]
)

# Shuffle the sample
model1_prediction_sample <- model1_prediction_sample[sample(nrow(model1_prediction_sample)), ]

model1_prediction_sample <- model1_prediction_sample %>%
    mutate(
        academic_year = 2026,
        semester = 1
    ) %>%
    select(
        student_id, academic_year, semester, program, gender, age,
        shs_grade, admission_test_result, family_income,
        shs_strand, shs_type, parent_education, commute_distance, is_first_gen
    )

# Re-assign student IDs from the pool but keep them unique within the sample
# Ensure they are realistic and consistent with the master list format
model1_prediction_sample$student_id <- sample(unique_ids, 1000)

write.csv(model1_prediction_sample, "student_model1_incoming_sample.csv", row.names = FALSE)
cat("✅ Exported: student_model1_incoming_sample.csv (Balanced mix: ", num_fails, " risky cases in 1000 rows)\n")


# ============================================================
# SUMMARY
# ============================================================

cat("\n📊 SUMMARY STATISTICS\n")
cat("=====================================\n")
cat("Total Unique Students:", NUM_STUDENTS, "\n")
cat("Academic Years: 2022-2025\n")
cat("Semesters per Year: 2 (1st & 2nd)\n")
cat("Year Level Range: 1st to 3rd\n")
cat("Total CSV Files Created: 8 (2 per year)\n")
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
