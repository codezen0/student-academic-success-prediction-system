library(DBI)
library(RMariaDB)

# ==========================================================
# 1. CONNECT TO DATABASE
# ==========================================================

con <- dbConnect(
  MariaDB(),
  user     = "root",
  password = "root",
  dbname   = "student_prediction_db",
  host     = "localhost",
  port     = 3306
)

# ==========================================================
# 2. FETCH EXISTING STUDENT IDS (CONTINUING STUDENTS)
# ==========================================================

student_ids <- dbGetQuery(
  con,
  "
  SELECT DISTINCT student_id
  FROM students
  ORDER BY student_id
  "
)$student_id

if (length(student_ids) == 0) {
  stop("❌ No existing students found. Cannot generate continuing-student data.")
}

N <- length(student_ids)

cat("Reusing existing student IDs:", N, "\n")

# ==========================================================
# 3. FIXED ACADEMIC CONTEXT
# ==========================================================

set.seed(2023)

ACADEMIC_YEAR <- 2023
SEMESTER      <- 2

# ==========================================================
# 4. PROGRAM LIST
# ==========================================================

programs <- c(
  "BSED","BIT","BTLED","BSCE","BSCOME","BSCRIM",
  "BSEE","BSME","BSFT","BSHM","BSTM","BSIT"
)

program_assign <- rep(programs, length.out = N)

# ==========================================================
# 5. REALISTIC RANDOM GENERATORS
# ==========================================================

random_gender <- function(n) sample(c("male","female"), n, replace = TRUE)

# Continuing students should be 2nd–4th year
random_yearlevel <- function(n) sample(2:4, n, replace = TRUE)

random_age <- function(n) sample(18:25, n, replace = TRUE)

# MAIN VARIABLE (WITH GWA)
random_gwa <- function(n) round(runif(n, 1.50, 3.00), 2)

# ==========================================================
# 6. GENERATE NUMERIC VALUES
# ==========================================================

gwa_val <- random_gwa(N)
age_val <- random_age(N)

# ==========================================================
# 7. OPTIONAL: REALISTIC PASS / FAIL (NOT USED FOR TRAINING)
# ==========================================================

gwa_factor <- (3.3 - gwa_val) * 40
age_factor <- ifelse(age_val <= 20, 5, -2)

risk_score <- gwa_factor + age_factor
threshold  <- median(risk_score)

academic_success <- ifelse(risk_score > threshold, "pass", "fail")

# NOTE:
# academic_success is NOT included in CSV
# because this file is for PREDICTION, not training

# ==========================================================
# 8. FINAL DATAFRAME (UPLOAD-READY)
# ==========================================================

df <- data.frame(
  student_id    = student_ids,               # ✅ reused identity
  academic_year = rep(ACADEMIC_YEAR, N),      # ✅ fixed year
  semester      = rep(SEMESTER, N),            # ✅ fixed semester
  year_level    = random_yearlevel(N),
  age           = age_val,
  gender        = random_gender(N),
  program       = program_assign,
  gwa           = gwa_val,
  stringsAsFactors = FALSE
)

# Shuffle rows (optional, cosmetic)
df <- df[sample(nrow(df)), ]

# ==========================================================
# 9. WRITE CSV
# ==========================================================

output_name <- "prediction_with_gwa_second_semester_2023.csv"
write.csv(df, output_name, row.names = FALSE)

cat("✅ CSV generated:", output_name, "\n")

# ==========================================================
# 10. CLOSE CONNECTION
# ==========================================================

dbDisconnect(con)
