library(DBI)
library(RMariaDB)

# ==========================================================
# 1. CONNECT TO DATABASE
# ==========================================================

con <- dbConnect(
  MariaDB(),
  user = "root",
  password = "root",
  dbname = "student_prediction_db",
  host = "localhost",
  port = 3306
)

# ==========================================================
# 2. FETCH EXISTING STUDENT IDs (avoid duplicates)
# ==========================================================

existing_ids <- dbGetQuery(con, "SELECT student_id FROM students")$student_id
existing_ids <- unique(existing_ids)

cat("Existing student IDs in DB:", length(existing_ids), "\n")


# ==========================================================
# 3. UNIQUE STUDENT ID GENERATOR
# ==========================================================

generate_new_unique_ids <- function(n, existing_ids) {
  
  new_ids <- c()
  
  while (length(new_ids) < n) {
    
    candidate_ids <- sprintf(
      "%06d-%d",
      sample(200000:999999, n * 2, replace = FALSE),
      sample(1:3, n * 2, replace = TRUE)
    )
    
    candidate_ids <- setdiff(candidate_ids, existing_ids)
    candidate_ids <- setdiff(candidate_ids, new_ids)
    
    new_ids <- c(new_ids, head(candidate_ids, n - length(new_ids)))
  }
  
  return(new_ids)
}


# ==========================================================
# 4. REALISTIC RANDOMIZED GENERATORS
# ==========================================================

# ==========================================================
# 4. REALISTIC RANDOMIZED GENERATORS (INCOMING – AY 2021)
# ==========================================================

set.seed(2022)

ACADEMIC_YEAR <- 2022

programs <- c(
  "BSED","BIT","BTLED","BSCE","BSCOME","BSCRIM",
  "BSEE","BSME","BSFT","BSHM","BSTM","BSIT"
)

N <- 500
program_assign <- rep(programs, length.out = N)

random_gender <- function(n) sample(c("male","female"), n, replace = TRUE)
random_level  <- function(n) rep(1, n)          # incoming = 1st year
random_sem    <- function(n) rep(1, n)          # first semester
random_age    <- function(n) sample(18:22, n, replace = TRUE)

random_income_numeric  <- function(n) sample(c(8000, 12000, 18000, 25000, 35000), n, replace = TRUE)
random_shs_grade       <- function(n) round(runif(n, 80, 95), 1)
random_admission_score <- function(n) sample(60:100, n, replace = TRUE)



# ==========================================================
# 5. GENERATE NEW UNIQUE IDS
# ==========================================================

new_ids <- generate_new_unique_ids(N, existing_ids)
cat("Generated NEW unique IDs:", length(new_ids), "\n")


# ==========================================================
# 6. BUILD THE RAW DATASET
# ==========================================================

shs_grade  <- random_shs_grade(N)
admission  <- random_admission_score(N)
income_num <- random_income_numeric(N)

income_factor <- ifelse(income_num < 12000, -5,
                        ifelse(income_num < 20000, 0, 5))

risk_score <- (shs_grade * 0.45) +
  (admission * 0.45) +
  income_factor

# ==========================================================
# 7. AUTO-CALIBRATE THRESHOLD (Balanced PASS/FAIL)
# ==========================================================

threshold <- median(risk_score)
cat("Auto-calibrated threshold:", threshold, "\n")

academic_success <- ifelse(risk_score > threshold, "pass", "fail")

# ==========================================================
# 8. FINAL DATAFRAME
# ==========================================================

# ==========================================================
# 8. FINAL DATAFRAME — SYNTHETIC (AY 2021, NO GWA)
# ==========================================================

df <- data.frame(
  student_id            = new_ids,
  academic_year         = rep(ACADEMIC_YEAR, N),  # 🔒 FIXED
  year_level            = random_level(N),
  semester              = random_sem(N),
  age                   = random_age(N),
  gender                = random_gender(N),
  program               = program_assign,
  family_income         = income_num,
  shs_grade             = shs_grade,
  admission_test_result = admission,
  #academic_success      = academic_success,
  stringsAsFactors = FALSE
)

df <- df[sample(nrow(df)), ]


# ==========================================================
# 9. WRITE OUTPUT CSV
# ==========================================================

output_name <- "prediction_no_gwa_second_semester_2022.csv"
write.csv(df, output_name, row.names = FALSE)

cat("CSV generated:", output_name, "\n")


# ==========================================================
# 10. CLOSE DB CONNECTION
# ==========================================================

dbDisconnect(con)
