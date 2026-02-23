# ============================================================
# SYNTHETIC DATA: SAME STUDENTS, MULTIPLE YEARS (1st, 2nd, 3rd)
# Use this to test year-level tracking in the SASPS dashboard.
# ============================================================
# Run in R: source("generate_synthetic_year_level_data.R")
# Then upload the generated CSV(s) via Admin > Upload CSV (Model 2).
# ============================================================

library(dplyr)

set.seed(123)

# ---------------------------------------------------------------------------
# CONFIG
# ---------------------------------------------------------------------------
NUM_STUDENTS   <- 200L   # Same students appear in 2022, 2023, 2024
ACADEMIC_YEARS <- c(2022, 2023, 2024)   # 1st year, 2nd year, 3rd year
PROGRAMS       <- c(
  "bsed", "bit", "btled", "bsce", "bscome", "bscrim",
  "bsee", "bsme", "bsft", "bshm", "bstm", "bsit"
)
OUT_DIR        <- "synthetic_year_level_data"
COMBINED_CSV   <- file.path(OUT_DIR, "synthetic_same_students_2022_2023_2024.csv")

# ---------------------------------------------------------------------------
# MASTER STUDENT LIST (same IDs for all years)
# ---------------------------------------------------------------------------
id_pool <- sprintf("%06d-%d", 100000:(100000 + NUM_STUDENTS - 1), rep(1:3, length.out = NUM_STUDENTS))
student_ids <- sample(unique(id_pool), NUM_STUDENTS, replace = FALSE)

students_master <- data.frame(
  student_id = student_ids,
  program    = sample(PROGRAMS, NUM_STUDENTS, replace = TRUE),
  age        = sample(18:22, NUM_STUDENTS, replace = TRUE),
  gender     = sample(c("male", "female"), NUM_STUDENTS, replace = TRUE),
  shs_grade  = round(runif(NUM_STUDENTS, 75, 95), 2),
  family_income = sample(c(8000, 12000, 18000, 25000, 35000), NUM_STUDENTS, replace = TRUE),
  admission_test_result = sample(50:100, NUM_STUDENTS, replace = TRUE),
  stringsAsFactors = FALSE
)

# Per-student GWA trend (so same student has slightly varying GWA across years)
students_master$gwa_trend <- sample(c("improving", "stable", "declining"), NUM_STUDENTS, replace = TRUE)
students_master$base_gwa <- runif(NUM_STUDENTS, 1.5, 3.0)

cat("Generated", nrow(students_master), "unique students.\n")

# ---------------------------------------------------------------------------
# BUILD ONE ROW PER (student, academic_year, semester) WITH CORRECT year_level
# ---------------------------------------------------------------------------
rows_list <- list()
row_idx <- 0L

for (y in seq_along(ACADEMIC_YEARS)) {
  ay    <- ACADEMIC_YEARS[y]
  yl    <- y   # year_level 1, 2, 3

  for (sem in c(1, 2)) {
    for (i in seq_len(NUM_STUDENTS)) {
      row_idx <- row_idx + 1L
      prog    <- students_master$program[i]
      base    <- students_master$base_gwa[i]
      trend   <- students_master$gwa_trend[i]
      # Slight GWA change by year/semester
      delta   <- switch(trend,
        "improving" = runif(1, 0.02, 0.12),
        "declining" = runif(1, -0.12, -0.02),
        runif(1, -0.06, 0.06)
      )
      gwa <- max(1.0, min(3.0, base + (y - 1) * 0.05 + (sem - 1) * 0.02 + delta))

      rows_list[[row_idx]] <- data.frame(
        student_id            = students_master$student_id[i],
        academic_year         = ay,
        semester              = sem,
        year_level            = yl,
        program               = prog,
        age                   = students_master$age[i] + (y - 1),
        gender                = students_master$gender[i],
        gwa                   = round(gwa, 2),
        shs_grade             = students_master$shs_grade[i],
        family_income         = students_master$family_income[i],
        admission_test_result = students_master$admission_test_result[i],
        stringsAsFactors      = FALSE
      )
    }
  }
}

df_all <- bind_rows(rows_list)

# ---------------------------------------------------------------------------
# WRITE OUTPUT
# ---------------------------------------------------------------------------
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)

# 1) Single combined CSV (upload once to see 1st/2nd/3rd mix)
write.csv(df_all, COMBINED_CSV, row.names = FALSE)
cat("Written:", COMBINED_CSV, "(", nrow(df_all), "rows )\n")

# 2) Optional: one CSV per academic year (upload 2022, then 2023, then 2024 to test progression)
for (ay in ACADEMIC_YEARS) {
  fname <- file.path(OUT_DIR, sprintf("synthetic_year_level_%d.csv", ay))
  write.csv(df_all %>% filter(academic_year == ay), fname, row.names = FALSE)
  cat("Written:", fname, "\n")
}

# ---------------------------------------------------------------------------
# SUMMARY
# ---------------------------------------------------------------------------
cat("\n--- Summary ---\n")
cat("Unique students:", n_distinct(df_all$student_id), "\n")
cat("Academic years:", paste(ACADEMIC_YEARS, collapse = ", "), "\n")
cat("Year levels in data: 1st, 2nd, 3rd (one per year)\n")
cat("Rows per year:", nrow(df_all) / length(ACADEMIC_YEARS), "(2 semesters ×", NUM_STUDENTS, "students)\n")
cat("\nTo test in SASPS:\n")
cat("  1. Admin > Upload CSV > choose", basename(COMBINED_CSV), "\n")
cat("  2. Load Model 2, run Predict, Save to DB.\n")
cat("  3. Open Model 2 Prediction Results and filter by Academic Year (2022 / 2023 / 2024).\n")
cat("  4. You should see 1st year in 2022, 2nd in 2023, 3rd in 2024 for the same students.\n")
