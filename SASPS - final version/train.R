library(dplyr)

set.seed(2025)

# ============================================================
# Helper Functions
# ============================================================

pick <- function(values, n, prob = NULL) sample(values, n, replace = TRUE, prob = prob)

generate_fail_cases <- function(n, with_gwa = FALSE) {
  
  programs <- c(
    "BSED","BIT","BTLED","BSCE","BSCOME","BSCRIM",
    "BSEE","BSME","BSFT","BSHM","BSTM","BSIT"
  )
  
  # Weighted fail-prone programs
  program_fail_prob <- c(
    BSED=0.05, BIT=0.05, BTLED=0.05, BSCE=0.07,
    BSCOME=0.05, BSCRIM=0.18, BSEE=0.07,
    BSME=0.07, BSFT=0.04, BSHM=0.1, BSTM=0.05, BSIT=0.17
  )
  
  df <- data.frame(
    student_id = sprintf("%06d-%d",
                         sample(200000:999999, n),
                         sample(1:3, n, replace=TRUE)),
    
    academic_year = pick(2020:2025, n),
    year_level    = pick(1:4, n, prob=c(0.55,0.25,0.15,0.05)),
    semester      = pick(1:2, n),
    
    age           = pick(18:25, n, prob=c(0.35,0.25,0.2,0.1,0.05,0.03,0.02,0.00)),
    gender        = pick(c("male","female"), n),
    
    program       = sample(names(program_fail_prob),
                           n,
                           replace=TRUE,
                           prob=program_fail_prob),
    
    # FAIL SIGNALS
    family_income = pick(c(8000,12000,18000,25000,35000), n,
                         prob=c(0.60,0.20,0.15,0.04,0.01)),
    
    shs_grade = round(runif(n, 75, 85), 1),  # poor → average range
    
    admission_test_result = pick(60:85, n, prob=c(rep(0.02,10),rep(0.05,10),rep(0.10,6))),
    
    academic_success = "fail",
    
    stringsAsFactors = FALSE
  )
  
  if (with_gwa) {
    df$gwa <- round(runif(n, 2.4, 5.0), 1) # poor range
  }
  
  df
}

generate_pass_cases <- function(n, with_gwa = FALSE) {
  
  programs <- c(
    "BSED","BIT","BTLED","BSCE","BSCOME","BSCRIM",
    "BSEE","BSME","BSFT","BSHM","BSTM","BSIT"
  )
  
  df <- data.frame(
    student_id = sprintf("%06d-%d",
                         sample(200000:999999, n),
                         sample(1:3, n, replace=TRUE)),
    
    academic_year = pick(2020:2025, n),
    year_level    = pick(1:4, n, prob=c(0.50,0.30,0.15,0.05)),
    semester      = pick(1:2, n),
    
    age           = pick(18:25, n, prob=c(0.10,0.20,0.30,0.20,0.10,0.05,0.03,0.02)),
    gender        = pick(c("male","female"), n),
    
    program       = pick(programs, n),
    
    family_income = pick(c(8000,12000,18000,25000,35000), n,
                         prob=c(0.05,0.20,0.40,0.25,0.10)),
    
    shs_grade = round(runif(n, 85, 96), 1),  # avg→excellent
    
    admission_test_result = pick(75:100, n,
                                 prob=c(rep(0.03,10),rep(0.05,10),rep(0.10,6))),
    
    academic_success = "pass",
    
    stringsAsFactors = FALSE
  )
  
  if (with_gwa) {
    df$gwa <- round(runif(n, 1.0, 2.0), 1) # excellent or average
  }
  
  df
}

# ============================================================
# Generate NO GWA dataset (Model 1)
# ============================================================

fail_no_gwa  <- generate_fail_cases(250, with_gwa=FALSE)
pass_no_gwa  <- generate_pass_cases(250, with_gwa=FALSE)

training_no_gwa <- rbind(fail_no_gwa, pass_no_gwa) %>%
  sample_frac(1)

write.csv(training_no_gwa,
          "training_no_gwa_balanced_500.csv",
          row.names = FALSE)

cat("✔ training_no_gwa_balanced_500.csv generated\n")

# ============================================================
# Generate WITH GWA dataset (Model 2)
# ============================================================

fail_with_gwa <- generate_fail_cases(250, with_gwa=TRUE)
pass_with_gwa <- generate_pass_cases(250, with_gwa=TRUE)

training_with_gwa <- rbind(fail_with_gwa, pass_with_gwa) %>%
  sample_frac(1)

write.csv(training_with_gwa,
          "training_with_gwa_balanced_500.csv",
          row.names = FALSE)

cat("✔ training_with_gwa_balanced_500.csv generated\n")
