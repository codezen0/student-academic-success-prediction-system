# ====================================================================
# global.R — CLEAN & FINAL VERSION USING EMAIL LOGIN
# ====================================================================

library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyalert)
library(pool)
library(DBI)
library(RMariaDB)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(grid)
library(gridExtra)
library(tidyverse)
library(RWeka)
library(digest)
library(bcrypt)
library(shinycssloaders)

# ====================================================================
# Shared Utilities
# ====================================================================
source("R/utils/data_transforms.R")
source("R/utils/db_helpers.R")
source("R/utils/ml_helpers.R")

# ====================================================================
# Audit Logging Utility
# ====================================================================
log_event <- function(level = "INFO", message) {
  log_dir <- file.path(getwd(), "logs")
  if (!dir.exists(log_dir)) dir.create(log_dir, recursive = TRUE)
  log_file <- file.path(log_dir, "audit.log")
  entry <- paste0("[", Sys.time(), "] [", level, "] ", message, "\n")
  cat(entry, file = log_file, append = TRUE)
}

# ====================================================================
# 1. DATABASE CONNECTION
# ====================================================================

db_pool <- dbPool(
  drv      = RMariaDB::MariaDB(),
  host     = "127.0.0.1",
  user     = "root",
  password = "root",
  dbname   = "student_prediction_system_db",
  port     = 3306
)

assign("db_pool", db_pool, envir = .GlobalEnv)

tryCatch(
  {
    dbGetQuery(db_pool, "SELECT 1;")
    message("✔ MySQL connection OK")
  },
  error = function(e) {
    stop("❌ Failed to connect MySQL: ", e$message)
  }
)

# ====================================================================
# 2. Safe quoting
# ====================================================================
qs <- function(x) dbQuoteString(db_pool, x)

# ====================================================================
# 3. GET USER BY EMAIL
# ====================================================================
get_user_by_email <- function(email) {
  if (is.null(email) || email == "") {
    return(NULL)
  }

  email <- trimws(tolower(email))

  sql <- "
    SELECT
      u.*,
      d.department_name
    FROM users u
    LEFT JOIN departments d ON u.department_id = d.department_id
    WHERE LOWER(u.email) = ?
    LIMIT 1
  "

  res <- dbGetQuery(db_pool, sql, params = list(email))
  if (nrow(res) == 0) {
    return(NULL)
  }

  return(res[1, , drop = FALSE])
}


# ====================================================================
# 4. VERIFY PASSWORD
# ====================================================================

bcrypt_available <- requireNamespace("bcrypt", quietly = TRUE)

verify_password <- function(stored, input) {
  if (is.null(stored) || stored == "" || is.null(input)) {
    return(FALSE)
  }

  # If hash looks like bcrypt → use bcrypt
  if (grepl("^\\$2[a-z]\\$", stored)) {
    return(tryCatch(
      bcrypt::checkpw(input, stored),
      error = function(e) FALSE
    ))
  }

  # If not a bcrypt hash → treat as plaintext
  return(identical(stored, input))
}


# ====================================================================
# 5. AUTHENTICATE USER (email + password)
# ====================================================================

authenticate_user <- function(email, password) {
  sql <- "
    SELECT u.*, d.department_name
    FROM users u
    LEFT JOIN departments d ON u.department_id = d.department_id
    WHERE LOWER(u.email) = ?
    LIMIT 1
  "

  user <- dbGetQuery(db_pool, sql, params = list(trimws(tolower(email))))

  if (nrow(user) == 0) {
    return(list(success = FALSE, reason = "not_found"))
  }

  # Block inactive accounts
  if (user$is_active[1] != 1) {
    return(list(success = FALSE, reason = "inactive"))
  }

  # Check password
  if (!verify_password(user$password[1], password)) {
    return(list(success = FALSE, reason = "bad_password"))
  }

  list(
    success = TRUE,
    user = list(
      id               = user$user_id,
      email            = user$email,
      role             = user$role,
      department_id    = user$department_id,
      department_name  = user$department_name,
      is_admin         = (user$role == "admin"),
      adviser_id       = if (tolower(user$role) == "adviser") user$user_id else NULL
    )
  )
}


assign("authenticate_user", authenticate_user, envir = .GlobalEnv)
assign("get_user_by_email", get_user_by_email, envir = .GlobalEnv)

# ====================================================================
# 6. Global reactive
# ====================================================================
predicted_data_global <- reactiveVal(NULL)

# ====================================================================
# 7. Logging
# ====================================================================
log_event <- function(level = "INFO", message = "") {
  log_dir <- "logs"
  if (!dir.exists(log_dir)) dir.create(log_dir)

  log_file <- file.path(log_dir, "app.log")
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  entry <- sprintf("[%s] %s - %s", level, ts, message)
  cat(entry, "\n", file = log_file, append = TRUE)
}

onStop(function() {
  message("Session ended — DB pool stays open.")
})

get_dept_code <- function(dept_id) {
  # If missing or NULL
  if (is.null(dept_id) || is.na(dept_id) || dept_id == "") {
    return("UNKNOWN")
  }

  # Query department table (parameterized)
  res <- dbGetQuery(db_pool,
    "SELECT dept_code FROM departments WHERE department_id = ? LIMIT 1",
    params = list(dept_id)
  )

  # If not found
  if (nrow(res) == 0) {
    return("UNKNOWN")
  }

  return(res$dept_code[1])
}
