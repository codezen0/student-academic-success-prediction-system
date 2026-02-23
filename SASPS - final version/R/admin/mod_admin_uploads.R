# =====================================================================
# module_admin_uploads.R — FINAL FIXED
# Model 1 = NO GWA, Model 2 = WITH GWA
# =====================================================================

library(shiny)
library(shinyalert)
library(tidyverse)
library(RWeka)
library(DT)
library(ggplot2)
library(scales)
library(DBI)

# =====================================================================
# --------------------------- UI MODULE --------------------------------
# =====================================================================

mod_admin_uploads_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyalert(),
    h2("ML Engine — Train | Load | Predict"),
    hr(),
    fluidRow(
      column(
        4,
        wellPanel(
          fileInput(ns("csv_file"), "Upload CSV", accept = ".csv"),
          checkboxInput(
            ns("use_cat"),
            "Use categorical conversion (numeric → categorical) for ML",
            value = TRUE
          ),
          helpText(
            "When checked, numeric fields like age, income, SHS grade, ",
            "admission test, and GWA are converted into categories ",
            "(young/young adult/adult, low/medium/high, etc.) before ",
            "training and prediction. Data saved to the database stays numeric."
          ),
          actionButton(ns("train_btn"), "TRAIN MODEL (C4.5)",
            class = "btn btn-success", width = "100%"
          ),
          br(), br(),
          actionButton(ns("load_model_btn"), "LOAD MODEL FROM DATABASE",
            class = "btn btn-warning", width = "100%"
          ),
          br(), br(),
          actionButton(ns("predict_btn"), "PREDICT USING MODEL",
            class = "btn btn-primary", width = "100%"
          ),
          br(), br(),
          actionButton(ns("save_preds_btn"), "SAVE PREDICTION RESULTS",
            class = "btn btn-info", width = "100%"
          ),
          hr(),
          downloadButton(ns("download_preds"), "⬇ Download Predictions"),
          br(), br(),
          downloadButton(ns("download_metrics"), "⬇ Download Metrics"),
          hr(),
          uiOutput(ns("status_message"))
        )
      ),
      column(
        8,
        tabsetPanel(
          tabPanel("Raw Preview", DTOutput(ns("table_preview_raw"))),
          tabPanel("Categorical Preview", DTOutput(ns("table_preview_cat"))),
          tabPanel("Summary", verbatimTextOutput(ns("data_summary"))),
          tabPanel("Training Metrics", verbatimTextOutput(ns("training_metrics")))
        )
      )
    ),
    hr(),
    h3("Prediction Results"),
    tabsetPanel(
      tabPanel("Raw Prediction", DTOutput(ns("prediction_output_raw"))),
      tabPanel("Categorical Prediction", DTOutput(ns("prediction_output_cat")))
    ),
    hr(),
    fluidRow(
      column(
        6, h4("Confusion Matrix"),
        plotOutput(ns("confusion_heatmap"), height = "360px")
      ),
      column(
        6, h4("Feature Importance"),
        plotOutput(ns("feature_imp"), height = "360px")
      )
    )
  )
}

# =====================================================================
# ------------------------- CSV SAFETY ---------------------------------
# =====================================================================

safe_read_csv <- function(path) {
  tryCatch(read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
}

train_test_split <- function(df, split = 0.8, seed = 999) {
  set.seed(seed)
  idx <- sample(nrow(df), floor(split * nrow(df)))
  list(train = df[idx, ], test = df[-idx, ])
}

# =====================================================================
# ------------- NUMERIC → CATEGORICAL HELPERS -------------------------
# =====================================================================

# Age: numeric → young / young_adult / adult
to_age_group <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x <= 19 ~ "young",
      x <= 22 ~ "young_adult",
      TRUE ~ "adult"
    )
  } else {
    as.character(x)
  }
}

# Family income: numeric → low / medium / high
to_income_group <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x < 10000 ~ "low",
      x >= 10000 & x < 25000 ~ "medium",
      TRUE ~ "high"
    )
  } else {
    as.character(x)
  }
}

# SHS grade: numeric → excellent / average / poor
to_shs_grade_cat <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x >= 90 ~ "excellent",
      x >= 85 ~ "average",
      TRUE ~ "poor"
    )
  } else {
    as.character(x)
  }
}

# Admission test: numeric → excellent / average / poor
to_admission_cat <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x >= 90 ~ "excellent",
      x >= 80 ~ "average",
      TRUE ~ "poor"
    )
  } else {
    as.character(x)
  }
}

# GWA: numeric (rounded 1 decimal) → excellent / average / poor
# 1.0–1.7 excellent, 1.8–2.3 average, >=2.4 poor
to_gwa_cat <- function(x) {
  if (is.numeric(x)) {
    x <- round(x, 1)
    dplyr::case_when(
      x <= 1.7 ~ "excellent",
      x <= 2.3 ~ "average",
      TRUE ~ "poor"
    )
  } else {
    as.character(x)
  }
}

# Semester: 1/2 → "1st"/"2nd"
to_semester_cat <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x == 1 ~ "1st",
      x == 2 ~ "2nd",
      TRUE ~ as.character(x)
    )
  } else {
    as.character(x)
  }
}

# Year level: 1..4 → "1st".."4th"
to_year_level_cat <- function(x) {
  if (is.numeric(x)) {
    dplyr::case_when(
      x == 1 ~ "1st",
      x == 2 ~ "2nd",
      x == 3 ~ "3rd",
      x == 4 ~ "4th",
      TRUE ~ as.character(x)
    )
  } else {
    as.character(x)
  }
}

# Year level to numeric (for entry-year calculation): "1st"/1 -> 1, "2nd"/2 -> 2, etc.
year_level_to_numeric <- function(x) {
  if (is.numeric(x)) {
    return(as.integer(pmax(1L, pmin(4L, as.integer(x)))))
  }
  x <- as.character(x)
  dplyr::case_when(
    x %in% c("1", "1st") ~ 1L,
    x %in% c("2", "2nd") ~ 2L,
    x %in% c("3", "3rd") ~ 3L,
    x %in% c("4", "4th") ~ 4L,
    TRUE ~ 1L
  )
}

# Convert a *copy* of df into categorical space (used for ML AND cat preview)
convert_to_categorical_df <- function(df) {
  df <- as.data.frame(df)

  if ("age" %in% names(df)) {
    df$age <- to_age_group(df$age)
  }

  if ("family_income" %in% names(df)) {
    df$family_income <- to_income_group(df$family_income)
  }

  if ("shs_grade" %in% names(df)) {
    df$shs_grade <- to_shs_grade_cat(df$shs_grade)
  }

  if ("admission_test_result" %in% names(df)) {
    df$admission_test_result <- to_admission_cat(df$admission_test_result)
  }

  if ("gwa" %in% names(df)) {
    df$gwa <- to_gwa_cat(df$gwa)
  }

  if ("semester" %in% names(df)) {
    df$semester <- to_semester_cat(df$semester)
  }

  if ("year_level" %in% names(df)) {
    df$year_level <- to_year_level_cat(df$year_level)
  }

  df
}

# =====================================================================
# --------------------- FACTOR ENFORCEMENT ----------------------------
# =====================================================================

# Force target + character predictors to factors (for RWeka J48)
force_factors <- function(df, target_col = "academic_success") {
  df <- as.data.frame(df)

  # If neither column exists, try to find one
  if (!target_col %in% names(df)) {
    if ("predicted_risk" %in% names(df)) {
      target_col <- "predicted_risk"
    } else if ("academic_success" %in% names(df)) {
      target_col <- "academic_success"
    }
  }

  # Ensure target is factor if present
  if (target_col %in% names(df)) {
    df[[target_col]] <- as.factor(df[[target_col]])
  }

  # Convert all character predictors to factors
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      df[[col]] <- factor(df[[col]])
    }
  }
  df
}

# Build rows for students_cat table from numeric df
build_students_cat_from_numeric <- function(df) {
  df_cat <- data.frame(
    student_id            = df$student_id,
    semester              = if ("semester" %in% names(df)) to_semester_cat(df$semester) else NA_character_,
    academic_year         = if ("academic_year" %in% names(df)) as.character(df$academic_year) else NA_character_,
    year_level            = if ("year_level" %in% names(df)) to_year_level_cat(df$year_level) else NA_character_,
    admission_test_result = if ("admission_test_result" %in% names(df)) to_admission_cat(df$admission_test_result) else NA_character_,
    program               = if ("program" %in% names(df)) as.character(df$program) else NA_character_,
    gender                = if ("gender" %in% names(df)) as.character(df$gender) else NA_character_,
    age                   = if ("age" %in% names(df)) to_age_group(df$age) else NA_character_,
    family_income         = if ("family_income" %in% names(df)) to_income_group(df$family_income) else NA_character_,
    shs_grade             = if ("shs_grade" %in% names(df)) to_shs_grade_cat(df$shs_grade) else NA_character_,
    gwa                   = if ("gwa" %in% names(df)) to_gwa_cat(df$gwa) else NA_character_,
    academic_success      = if ("academic_success" %in% names(df)) as.character(df$academic_success) else NA_character_,
    stringsAsFactors      = FALSE
  )

  df_cat
}

# =====================================================================
# ------------------------- MODEL TRAINING -----------------------------
# =====================================================================


# METRICS FORMULA

# Accuracy=TP+TN/FP+FN+TP+TN
# Precision=tp/TP+FP
# Recall=TP+FN+TP
# F1-score=2×(Precision + Recall)/(Precision × Recall)


# ENTROPY FORMULA

# Entropy(S)= −∑c pi log2 (pi)

# GAIN(S) = ENTROPY(S) - ∑ Sv/S * ENTROPY(Sv)

# SplitInfo(S,A)=−v∈Values(A)∑​∣S∣∣Sv​∣​log2​(∣S∣∣Sv​∣​)

# GainRatio(S,A)=SplitInfo(S,A)Gain(S,A)​

#

train_c45_model <- function(df, target_col = NULL) {
  df <- as.data.frame(df)

  # Detect target column if not specified
  if (is.null(target_col)) {
    if ("academic_success" %in% names(df)) {
      target_col <- "academic_success"
    } else if ("predicted_risk" %in% names(df)) {
      target_col <- "predicted_risk"
    } else {
      stop("Dataset must contain either 'academic_success' or 'predicted_risk' column")
    }
  }

  df <- force_factors(df, target_col = target_col)

  has_gwa <- "gwa" %in% names(df)

  # Build formula dynamically based on target column and available features
  target_sym <- as.formula(paste(target_col, "~ ."))

  # Select only numeric and factor columns (exclude target and student_id)
  predictors <- setdiff(names(df), c(target_col, "student_id"))
  predictors <- predictors[sapply(df[predictors], function(x) is.numeric(x) || is.factor(x))]

  formula_model <- as.formula(paste(target_col, "~", paste(predictors, collapse = " + ")))

  J48(formula_model, data = df)
}

evaluate_model <- function(model, df, target_col = NULL) {
  # Detect target column if not specified
  if (is.null(target_col)) {
    if ("academic_success" %in% names(df)) {
      target_col <- "academic_success"
    } else if ("predicted_risk" %in% names(df)) {
      target_col <- "predicted_risk"
    }
  }

  df <- force_factors(df, target_col = target_col)

  pred <- predict(model, df)
  actual <- df[[target_col]]

  actual <- factor(actual, levels = union(levels(actual), levels(pred)))
  pred <- factor(pred, levels = levels(actual))

  cm <- table(Actual = actual, Predicted = pred)
  acc <- sum(diag(cm)) / sum(cm)

  # Calculate precision and recall for positive class (pass/PASS)
  positive_class <- if ("PASS" %in% rownames(cm)) "PASS" else if ("pass" %in% rownames(cm)) "pass" else rownames(cm)[1]

  precision <- ifelse(positive_class %in% colnames(cm),
    cm[positive_class, positive_class] / sum(cm[, positive_class]), NA
  )
  recall <- ifelse(positive_class %in% rownames(cm),
    cm[positive_class, positive_class] / sum(cm[positive_class, ]), NA
  )

  f1 <- ifelse(is.na(precision) || is.na(recall) || (precision + recall) == 0,
    NA,
    2 * precision * recall / (precision + recall)
  )

  list(
    confusion_matrix = cm, accuracy = acc,
    precision = precision, recall = recall, f1 = f1
  )
}

predict_prob_safe <- function(model, df) {
  df <- force_factors(df, target_col = "academic_success")
  tryCatch(
    as.data.frame(predict(model, df, type = "prob")),
    error = function(e) {
      as.data.frame(matrix(NA,
        nrow = nrow(df), ncol = 2,
        dimnames = list(NULL, c("pass", "fail"))
      ))
    }
  )
}

safe_force_preprocess <- function(model, df) {
  df <- as.data.frame(df)

  term_info <- attr(model$terms, "dataClasses")
  predictors <- names(term_info)[-attr(model$terms, "response")]
  response <- names(term_info)[attr(model$terms, "response")]

  required <- c(response, predictors)

  for (col in required) {
    if (!col %in% names(df)) df[[col]] <- NA
  }

  df <- df[required]
  df <- force_factors(df, target_col = response)
  df
}

# =====================================================================
# ---------- ENTROPY / INFO GAIN / FEATURE IMPORTANCE -----------------
# =====================================================================

safe_prop <- function(x) {
  x <- na.omit(x)
  t <- table(x)
  if (length(t) == 0) {
    return(c(1))
  }
  prop.table(t)
}

entropy <- function(x) {
  p <- safe_prop(x)
  -sum(p * log2(p), na.rm = TRUE)
}

info_gain <- function(df, feature, target) {
  if (all(is.na(df[[feature]])) || all(is.na(df[[target]]))) {
    return(0)
  }

  total_entropy <- entropy(df[[target]])
  vals <- df[[feature]]
  groups <- split(df[[target]], vals)

  weighted_entropy <- sum(
    sapply(groups, function(g) {
      if (length(g) == 0) {
        return(0)
      }
      (length(g) / nrow(df)) * entropy(g)
    }),
    na.rm = TRUE
  )

  ig <- total_entropy - weighted_entropy
  if (is.na(ig) || ig < 0) ig <- 0
  ig
}

split_info <- function(df, feature) {
  vals <- df[[feature]]
  if (all(is.na(vals))) {
    return(0)
  }
  p <- safe_prop(vals)
  si <- -sum(p * log2(p), na.rm = TRUE)
  if (is.na(si)) {
    return(0)
  }
  si
}

gain_ratio <- function(df, feature, target) {
  ig <- info_gain(df, feature, target)
  si <- split_info(df, feature)
  if (si == 0 || is.na(si)) {
    return(0)
  }
  gr <- ig / si
  if (is.na(gr)) {
    return(0)
  }
  gr
}

feature_importance_from_j48 <- function(model) {
  txt <- capture.output(print(model))
  txt_comb <- paste(txt, collapse = "\n")
  tms <- attr(model$terms, "term.labels")

  tibble(
    feature = tms,
    count = sapply(tms, function(x) {
      m <- gregexpr(paste0("\\b", x, "\\b"), txt_comb)
      if (m[[1]][1] == -1) 0 else length(m[[1]])
    })
  )
}

get_root_node <- function(model) {
  txt <- capture.output(print(model))
  line <- txt[grepl("<=|>=|=|<|>", txt)][1]
  if (is.na(line)) {
    return("Unknown")
  }
  sub(" .*", "", line)
}

# Generate simple, human-readable explanation of why a student was predicted to fail
generate_simple_explanation <- function(student_row, prediction, pass_prob) {
  risk_factors <- c()

  # Check GWA — GWA > 2.5 = at risk (Philippine grading: lower is better)
  if ("gwa" %in% names(student_row)) {
    gwa <- as.numeric(student_row$gwa)
    if (!is.na(gwa) && gwa > 2.5) {
      risk_factors <- c(risk_factors, sprintf("Low GWA: %.2f (above 2.5 cutoff)", gwa))
    }
  }

  # Check attendance
  if ("attendance_rate" %in% names(student_row)) {
    att <- as.numeric(student_row$attendance_rate)
    if (!is.na(att) && att < 75) {
      risk_factors <- c(risk_factors, sprintf("Low attendance: %.0f%% of classes", att))
    }
  }

  # Check failed subjects
  if ("failed_subjects" %in% names(student_row)) {
    fs <- as.integer(student_row$failed_subjects)
    if (!is.na(fs) && fs > 0) {
      risk_factors <- c(risk_factors, sprintf("Failed %d subject(s) this semester", fs))
    }
  }

  # Check GWA trend
  if ("gwa_trend" %in% names(student_row)) {
    trend <- as.character(student_row$gwa_trend)
    if (!is.na(trend) && trend == "declining") {
      risk_factors <- c(risk_factors, "Grades are declining compared to previous semester")
    }
  }

  # Check SHS grade
  shs_col <- names(student_row)[grepl("shs|high.*school", names(student_row), ignore.case = TRUE)][1]
  if (!is.na(shs_col)) {
    shs_grade <- as.numeric(student_row[[shs_col]])
    if (!is.na(shs_grade) && shs_grade < 78) {
      risk_factors <- c(risk_factors, sprintf("Below-average SHS grade: %.0f", shs_grade))
    }
  }

  # Check family income
  if ("family_income" %in% names(student_row)) {
    income <- as.numeric(student_row$family_income)
    if (!is.na(income) && income <= 12000) {
      risk_factors <- c(risk_factors, "Low family income (potential financial stress)")
    }
  }

  if (length(risk_factors) == 0) {
    risk_factors <- "No specific risk factors identified; overall profile appears acceptable"
  }

  return(risk_factors)
}

extract_j48_rules_for_student <- function(model, student_row) {
  tree_txt <- capture.output(print(model))

  rules <- tree_txt[grepl(":", tree_txt)]

  matched_rules <- rules[sapply(rules, function(r) {
    all(sapply(names(student_row), function(col) {
      !grepl(col, r) || grepl(as.character(student_row[[col]]), r)
    }))
  })]

  if (length(matched_rules) == 0) {
    return("No explicit rule matched")
  }

  return(matched_rules)
}

save_prediction_explanations <- function(pool, student_id,
                                         academic_year, semester,
                                         rules, model_type,
                                         student_row = NULL) {
  if (is.null(pool)) {
    return()
  }

  # Build feature-level explanations from student data
  expl_rows <- list()

  # Add decision tree rule as one explanation
  if (!is.null(rules) && length(rules) > 0) {
    for (r in head(rules, 2)) {
      expl_rows[[length(expl_rows) + 1]] <- data.frame(
        student_id = student_id,
        academic_year = academic_year,
        semester = semester,
        feature_name = "decision_rule",
        feature_value = NA,
        rule_applied = as.character(r),
        impact = "INCREASE_RISK",
        model_type = model_type,
        stringsAsFactors = FALSE
      )
    }
  }

  # Add feature-level explanations if student data available
  if (!is.null(student_row) && nrow(student_row) > 0) {
    s <- student_row[1, ]

    # GWA explanation
    if ("gwa" %in% names(s)) {
      gwa <- as.numeric(s$gwa)
      if (!is.na(gwa)) {
        impact <- if (gwa > 2.5) "INCREASE_RISK" else "DECREASE_RISK"
        expl_rows[[length(expl_rows) + 1]] <- data.frame(
          student_id = student_id, academic_year = academic_year,
          semester = semester, feature_name = "GWA",
          feature_value = as.character(round(gwa, 2)),
          rule_applied = if (gwa > 2.5) "GWA above 2.5 cutoff" else "GWA within passing range",
          impact = impact, model_type = model_type, stringsAsFactors = FALSE
        )
      }
    }

    # Attendance explanation
    if ("attendance_rate" %in% names(s)) {
      att <- as.numeric(s$attendance_rate)
      if (!is.na(att)) {
        impact <- if (att < 75) "INCREASE_RISK" else "DECREASE_RISK"
        expl_rows[[length(expl_rows) + 1]] <- data.frame(
          student_id = student_id, academic_year = academic_year,
          semester = semester, feature_name = "Attendance",
          feature_value = paste0(round(att, 0), "%"),
          rule_applied = if (att < 75) "Low class attendance" else "Good attendance",
          impact = impact, model_type = model_type, stringsAsFactors = FALSE
        )
      }
    }

    # Failed subjects explanation
    if ("failed_subjects" %in% names(s)) {
      fs <- as.integer(s$failed_subjects)
      if (!is.na(fs) && fs > 0) {
        expl_rows[[length(expl_rows) + 1]] <- data.frame(
          student_id = student_id, academic_year = academic_year,
          semester = semester, feature_name = "Failed Subjects",
          feature_value = as.character(fs),
          rule_applied = sprintf("Failed %d subject(s) this semester", fs),
          impact = "INCREASE_RISK", model_type = model_type, stringsAsFactors = FALSE
        )
      }
    }

    # GWA trend explanation
    if ("gwa_trend" %in% names(s)) {
      trend <- as.character(s$gwa_trend)
      if (!is.na(trend) && trend != "") {
        impact <- if (trend == "declining") "INCREASE_RISK" else "DECREASE_RISK"
        expl_rows[[length(expl_rows) + 1]] <- data.frame(
          student_id = student_id, academic_year = academic_year,
          semester = semester, feature_name = "GWA Trend",
          feature_value = trend,
          rule_applied = switch(trend,
            "declining" = "Grades declining vs. previous semester",
            "improving" = "Grades improving vs. previous semester",
            "Grades are stable"
          ),
          impact = impact, model_type = model_type, stringsAsFactors = FALSE
        )
      }
    }
  }

  if (length(expl_rows) > 0) {
    df <- bind_rows(expl_rows)
    tryCatch(
      DBI::dbWriteTable(pool, "prediction_explanations", df, append = TRUE, row.names = FALSE),
      error = function(e) message("prediction_explanations write skipped: ", e$message)
    )
  }
}

# =====================================================================
# ---------- STUDENTS / STUDENTS_CAT INSERT HELPERS -------------------
# =====================================================================

ensure_students_exist <- function(pool, preds_df) {
  if (is.null(pool)) {
    return(TRUE)
  }
  if (!"student_id" %in% names(preds_df)) {
    return(TRUE)
  }

  ids <- unique(preds_df$student_id)
  if (length(ids) == 0) {
    return(TRUE)
  }

  existing <- tryCatch(
    dbGetQuery(
      pool,
      sprintf(
        "SELECT student_id FROM students WHERE student_id IN ('%s')",
        paste(ids, collapse = "','")
      )
    )$student_id,
    error = function(e) c()
  )

  missing <- setdiff(ids, existing)
  if (length(missing) == 0) {
    return(TRUE)
  }

  df_new <- preds_df %>%
    filter(student_id %in% missing) %>%
    group_by(student_id) %>%
    slice(1L) %>%
    ungroup()
  # Entry year: if CSV has year_level, student "entered" (year_level - 1) years ago so they show as that year level
  has_yl <- "year_level" %in% names(df_new)
  df_new <- df_new %>%
    transmute(
      student_id,
      academic_year = if (has_yl) as.integer(academic_year) - year_level_to_numeric(year_level) + 1L else as.integer(academic_year),
      semester = as.integer(semester),
      year_level = 1,
      program = program,
      gender = gender,
      age = age,
      gwa = if ("gwa" %in% names(preds_df)) gwa else NA,
      attendance_rate = if ("attendance_rate" %in% names(preds_df)) attendance_rate else NA,
      failed_subjects = if ("failed_subjects" %in% names(preds_df)) failed_subjects else NA,
      cumulative_failures = if ("cumulative_failures" %in% names(preds_df)) cumulative_failures else NA,
      gwa_trend = if ("gwa_trend" %in% names(preds_df)) gwa_trend else NA,
      study_load = if ("study_load" %in% names(preds_df)) study_load else NA,
      is_irregular = if ("is_irregular" %in% names(preds_df)) is_irregular else NA,
      scholarship_status = if ("scholarship_status" %in% names(preds_df)) scholarship_status else NA
    )

  tryCatch(
    dbWriteTable(pool, "students", df_new,
      append = TRUE, row.names = FALSE
    ),
    error = function(e) {
      message("Warning: Some student records could not be inserted (may be duplicates): ", e$message)
    }
  )

  TRUE
}

# Update entry year for existing students from upload CSV (so 2nd/3rd year display correctly)
update_students_entry_year_from_upload <- function(pool, preds_df) {
  if (is.null(pool) || !"year_level" %in% names(preds_df)) {
    return(invisible(TRUE))
  }
  preds_df <- preds_df %>%
    group_by(student_id) %>%
    slice(1L) %>%
    ungroup() %>%
    mutate(
      ay = as.integer(academic_year),
      yl_num = year_level_to_numeric(year_level),
      entry_year = ay - yl_num + 1L
    )
  for (i in seq_len(nrow(preds_df))) {
    sid <- preds_df$student_id[i]
    ey <- as.character(preds_df$entry_year[i])
    tryCatch(
      DBI::dbExecute(pool, "UPDATE students SET academic_year = ? WHERE student_id = ?", params = list(ey, sid)),
      error = function(e) message("Warning: could not update entry year for ", sid, ": ", e$message)
    )
  }
  invisible(TRUE)
}


ensure_students_cat_exist <- function(pool, preds_df) {
  if (is.null(pool)) {
    return(TRUE)
  }
  if (!"student_id" %in% names(preds_df)) {
    return(TRUE)
  }

  ids <- unique(preds_df$student_id)
  if (length(ids) == 0) {
    return(TRUE)
  }

  existing <- dbGetQuery(
    pool,
    sprintf(
      "SELECT student_id FROM students_cat WHERE student_id IN ('%s')",
      paste(ids, collapse = "','")
    )
  )$student_id

  missing <- setdiff(ids, existing)
  if (length(missing) == 0) {
    return(TRUE)
  }

  df_new <- preds_df %>% filter(student_id %in% missing)
  df_cat <- build_students_cat_from_numeric(df_new)

  dbWriteTable(pool, "students_cat", df_cat, append = TRUE, row.names = FALSE)

  TRUE
}

# =====================================================================
# ---------- SAVE / LOAD MODEL FROM DB (ml_models) --------------------
# =====================================================================

save_model_to_db <- function(pool, model_type, model_obj, metrics, trained_by) {
  if (is.null(pool)) {
    return(invisible(FALSE))
  }

  raw_model <- serialize(model_obj, NULL)

  sql <- "
    INSERT INTO ml_models
      (model_type, model_name, model_version, description,
       model_blob, created_at, accuracy, prec, rec, f1, trained_by)
    VALUES (?, ?, ?, ?, ?, NOW(), ?, ?, ?, ?, ?)
  "

  DBI::dbExecute(
    pool,
    sql,
    params = list(
      model_type,
      paste0(model_type, "_model"),
      "v1.0",
      "C4.5 Academic Success Prediction Model",
      list(raw_model),
      as.numeric(metrics$accuracy),
      as.numeric(metrics$precision),
      as.numeric(metrics$recall),
      as.numeric(metrics$f1),
      as.integer(trained_by)
    )
  )

  invisible(TRUE)
}

load_model_from_db <- function(pool, model_type) {
  if (is.null(pool)) {
    return(NULL)
  }

  sql <- "
    SELECT * FROM ml_models
    WHERE model_type = ?
    ORDER BY created_at DESC
    LIMIT 1
  "

  row <- dbGetQuery(pool, sql, params = list(model_type))
  if (nrow(row) == 0) {
    return(NULL)
  }

  blob <- row$model_blob[[1]]
  if (is.list(blob)) blob <- blob[[1]]

  unserialize(blob)
}

# =====================================================================
# ---------- SAVE PREDICTIONS TO DB (predictions table) ---------------
# =====================================================================

save_predictions_to_db <- function(pool, df, model_type) {
  if (is.null(pool)) {
    return(invisible(FALSE))
  }

  programs <- dbGetQuery(pool, "
    SELECT program_id, program_code, department_id
    FROM programs
  ")

  df2 <- df %>%
    mutate(
      program_lower = tolower(program),
      program_id = programs$program_id[
        match(program_lower, tolower(programs$program_code))
      ],
      department_id = programs$department_id[
        match(program_lower, tolower(programs$program_code))
      ],
      risk_status = case_when(
        !is.na(pass_prob) & pass_prob < 0.60 ~ "AT_RISK",
        TRUE ~ "PASS"
      ),
      gwa_predicted = if ("gwa" %in% names(df)) gwa else NA,
      model_type = model_type
    ) %>%
    select(
      student_id,
      academic_year, # ✅ REQUIRED
      semester, # ✅ REQUIRED
      program_id,
      department_id,
      gwa_predicted,
      risk_status,
      model_type
    )

  tryCatch(
    dbWriteTable(pool, "predictions",
      df2,
      append = TRUE, row.names = FALSE
    ),
    error = function(e) {
      message("Warning: Some prediction records could not be inserted (may be duplicates): ", e$message)
    }
  )

  invisible(TRUE)
}


# SAVE TO STUDENT HISTORY
save_student_history <- function(pool, preds_df, model_type) {
  if (is.null(pool)) {
    return(invisible(FALSE))
  }

  required_cols <- c("student_id", "academic_year", "semester", "pass_prob")
  if (!all(required_cols %in% names(preds_df))) {
    return(invisible(FALSE))
  }

  history_df <- preds_df %>%
    mutate(
      academic_year  = as.integer(academic_year),
      semester       = as.integer(semester),
      predicted_risk = ifelse(pass_prob < 0.60, "AT_RISK", "PASS"),
      predicted_gwa  = if ("gwa" %in% names(preds_df)) gwa else NA,
      model_type     = model_type
    ) %>%
    distinct(student_id, academic_year, semester, model_type, .keep_all = TRUE) %>%
    select(
      student_id,
      academic_year,
      semester,
      model_type,
      predicted_risk,
      predicted_gwa,
      pass_prob
    )

  tryCatch(
    dbWriteTable(pool, "student_history", history_df,
      append = TRUE, row.names = FALSE
    ),
    error = function(e) message("student_history skipped: ", e$message)
  )

  invisible(TRUE)
}


# =====================================================================
# ---------------------------- SERVER MODULE ---------------------------
# =====================================================================

mod_admin_uploads_server <- function(id, db_pool = NULL) {
  moduleServer(id, function(input, output, session) {
    uploaded_df <- reactiveVal(NULL)
    loaded_model <- reactiveVal(NULL)
    last_predictions <- reactiveVal(NULL) # RAW predictions (numeric + probs)

    model_type_rv <- reactiveVal(NULL) # added

    last_metrics <- reactiveVal(NULL)
    last_cm <- reactiveVal(NULL)
    last_fi <- reactiveVal(NULL)

    # ---------------------------------------------------------------
    # CSV UPLOAD
    # ---------------------------------------------------------------

    observeEvent(input$csv_file, {
      df <- safe_read_csv(input$csv_file$datapath)

      if (is.null(df)) {
        shinyalert("Error", "Failed to read CSV", "error")
        return()
      }

      uploaded_df(df)

      output$status_message <- renderUI(
        div(
          class = "alert alert-info",
          paste("Loaded:", input$csv_file$name, "-", nrow(df), "rows")
        )
      )
    })

    # Raw preview of uploaded CSV
    output$table_preview_raw <- renderDT({
      req(uploaded_df())
      datatable(uploaded_df(),
        options = list(pageLength = 6, scrollX = TRUE),
        rownames = FALSE
      )
    })

    # Categorical preview of uploaded CSV
    output$table_preview_cat <- renderDT({
      req(uploaded_df())
      df_cat <- convert_to_categorical_df(uploaded_df())
      datatable(df_cat,
        options = list(pageLength = 6, scrollX = TRUE),
        rownames = FALSE
      )
    })

    # Summary (raw data)
    output$data_summary <- renderPrint({
      req(uploaded_df())
      summary(uploaded_df())
    })

    # Helper: which df to use for ML (train/predict)
    current_ml_df <- reactive({
      df <- uploaded_df()
      req(df)
      if (isTRUE(input$use_cat)) {
        convert_to_categorical_df(df)
      } else {
        df
      }
    })

    # ---------------------------------------------------------------
    # TRAIN MODEL
    # ---------------------------------------------------------------

    observeEvent(input$train_btn, {
      df_raw <- uploaded_df()
      if (is.null(df_raw)) {
        shinyalert("Error", "Upload CSV first", "error")
        return()
      }

      # Check for target column (either academic_success or predicted_risk)
      target_col <- NULL
      if ("academic_success" %in% names(df_raw)) {
        target_col <- "academic_success"
      } else if ("predicted_risk" %in% names(df_raw)) {
        target_col <- "predicted_risk"
      } else {
        shinyalert("Error", "Dataset must contain 'academic_success' or 'predicted_risk' column", "error")
        return()
      }

      df_ml <- current_ml_df()
      has_gwa <- "gwa" %in% names(df_ml)
      model_type_rv(if (has_gwa) "model2" else "model1")

      df_ml <- force_factors(df_ml, target_col = target_col)

      split <- train_test_split(df_ml)
      train_df <- split$train
      test_df <- split$test

      model <- train_c45_model(train_df, target_col = target_col)
      model$data <- train_df

      metrics <- evaluate_model(model, test_df, target_col = target_col)
      last_metrics(metrics)
      last_cm(metrics$confusion_matrix)

      fi <- feature_importance_from_j48(model)
      last_fi(fi)

      root_node <- get_root_node(model)

      predictors <- setdiff(names(train_df), target_col)

      entropy_df <- tibble(
        feature    = predictors,
        entropy    = sapply(predictors, function(f) entropy(train_df[[f]])),
        info_gain  = sapply(predictors, function(f) info_gain(train_df, f, target_col)),
        split_info = sapply(predictors, function(f) split_info(train_df, f)),
        gain_ratio = sapply(predictors, function(f) gain_ratio(train_df, f, target_col))
      )

      output$training_metrics <- renderPrint({
        cat("=========== MODEL TRAINING REPORT ===========\n\n")

        cat("=== Confusion Matrix ===\n")
        print(metrics$confusion_matrix)
        cat("\n")

        cat("=== Performance Metrics ===\n")
        cat("Accuracy :", round(metrics$accuracy, 4), "\n")
        cat("Precision:", round(metrics$precision, 4), "\n")
        cat("Recall   :", round(metrics$recall, 4), "\n")
        cat("F1 Score :", round(metrics$f1, 4), "\n\n")

        cat("=== Root Node of Decision Tree ===\n")
        print(root_node)
        cat("\n\n")

        cat("=== Feature Importance (Term Counts) ===\n")
        print(fi)
        cat("\n\n")

        cat("=== Entropy / Info Gain / Split Info / Gain Ratio ===\n")
        print(entropy_df)
        cat("\n\n")

        cat("===============================================\n")
      })

      # Save model to DB
      trained_by <- if (!is.null(session$userData$user_id)) {
        session$userData$user_id
      } else {
        NA_integer_
      }

      if (!is.null(db_pool)) {
        save_model_to_db(db_pool, model_type_rv(), model, metrics, trained_by)
      }

      loaded_model(model)
      shinyalert("Success", paste(model_type_rv(), "model trained & saved"), "success")
    })

    # ---------------------------------------------------------------
    # LOAD MODEL
    # ---------------------------------------------------------------

    observeEvent(input$load_model_btn, {
      df_raw <- uploaded_df()
      if (is.null(df_raw)) {
        shinyalert("Error", "Upload CSV first", "error")
        return()
      }

      file_name <- input$csv_file$name

      predictionResult <- dbGetQuery(
        db_pool,
        "
        SELECT *
        FROM predictionlogfile
        WHERE prediction_name = ?
        LIMIT 1
        ",
        params = file_name
      )

      if (nrow(predictionResult) > 0) {
        shinyalert("Error", "Data already uploaded", "error")
        return()
      }

      df_ml <- current_ml_df()
      df_ml <- force_factors(df_ml, target_col = "academic_success")

      has_gwa <- "gwa" %in% names(df_ml)
      model_type_rv(if (has_gwa) "model2" else "model1")


      m <- load_model_from_db(db_pool, model_type_rv())
      if (is.null(m)) {
        shinyalert("Error", "No stored model found", "error")
        return()
      }

      if (is.null(m$data)) {
        shinyalert("Error", "Stored model has no training data", "error")
        return()
      }

      rebuilt <- tryCatch(
        {
          mm <- train_c45_model(as.data.frame(m$data))
          mm$data <- m$data
          mm
        },
        error = function(e) {
          shinyalert("Error", paste("Rebuild failed:", e$message), "error")
          NULL
        }
      )

      if (is.null(rebuilt)) {
        return()
      }

      loaded_model(rebuilt)
      last_fi(feature_importance_from_j48(rebuilt))

      shinyalert("Success", "Model loaded from database", "success")
    })

    # ---------------------------------------------------------------
    # PREDICT
    # ---------------------------------------------------------------

    observeEvent(input$predict_btn, {
      model <- loaded_model()
      df_raw <- uploaded_df()

      if (!"academic_year" %in% names(df_raw)) {
        shinyalert("Error", "CSV must contain academic_year", "error")
        return()
      }

      if (!"semester" %in% names(df_raw)) {
        shinyalert("Error", "CSV must contain semester", "error")
        return()
      }


      if (is.null(model)) {
        shinyalert("Error", "Load/train model first", "error")
        return()
      }
      if (is.null(df_raw)) {
        shinyalert("Error", "Upload CSV first", "error")
        return()
      }

      # For ML: possibly categorical
      df_ml <- current_ml_df()
      safe_df <- safe_force_preprocess(model, df_ml)

      preds <- tryCatch(
        predict(model, safe_df),
        error = function(e) {
          shinyalert("Error", e$message, "error")
          NULL
        }
      )
      if (is.null(preds)) {
        return()
      }

      probs <- predict_prob_safe(model, safe_df)

      # Compute pass_prob robustly
      if ("pass" %in% names(probs)) {
        pass_prob <- probs$pass
      } else if ("PASS" %in% names(probs)) {
        pass_prob <- probs$PASS
      } else if ("fail" %in% names(probs)) {
        pass_prob <- 1 - probs$fail
      } else if ("FAIL" %in% names(probs)) {
        pass_prob <- 1 - probs$FAIL
      } else {
        pass_prob <- rep(NA_real_, nrow(probs))
      }

      # RAW prediction output (numeric features + probs)
      out_raw <- df_raw %>%
        mutate(
          predicted_academic_success = as.character(preds),
          pass_prob = pass_prob
        ) %>%
        bind_cols(probs)

      last_predictions(out_raw) # keep full data for DB & download

      for (i in seq_len(nrow(safe_df))) {
        rules <- extract_j48_rules_for_student(model, safe_df[i, ])

        save_prediction_explanations(
          db_pool,
          student_id    = df_raw$student_id[i],
          academic_year = df_raw$academic_year[i],
          semester      = df_raw$semester[i],
          rules         = rules,
          model_type    = model_type_rv(),
          student_row   = df_raw[i, , drop = FALSE]
        )
      }


      # ===== RAW PREDICTION TABLE (DISPLAY ONLY) =====
      output$prediction_output_raw <- renderDT({
        req(last_predictions())

        # Only original CSV columns + predicted_academic_success at the end
        base_cols <- names(df_raw)
        display_df <- last_predictions() %>%
          dplyr::select(
            dplyr::all_of(base_cols),
            predicted_academic_success
          )

        datatable(
          display_df,
          options = list(pageLength = 6, scrollX = TRUE),
          rownames = FALSE
        )
      })

      # -------- Categorical Prediction tab ----------
      cat_df <- convert_to_categorical_df(df_raw)
      cat_df$predicted_academic_success <- as.character(preds)
      cat_df$pass_prob <- pass_prob

      output$prediction_output_cat <- renderDT({
        # Hide pass_prob and probability columns here as well,
        # only show categorical inputs + predicted_academic_success

        base_cat_cols <- setdiff(
          names(cat_df),
          c("pass_prob")
        )

        display_cat <- cat_df %>%
          dplyr::select(dplyr::all_of(base_cat_cols))

        datatable(
          display_cat,
          options = list(pageLength = 6, scrollX = TRUE),
          rownames = FALSE
        )
      })

      shinyalert("Success", "Prediction complete", "success")
    })

    # ---------------------------------------------------------------
    # SAVE TO DATABASE
    # ---------------------------------------------------------------

    observeEvent(input$save_preds_btn, {
      preds_raw <- last_predictions() # numeric df with pass_prob
      df_raw <- uploaded_df()

      if (is.null(preds_raw)) {
        shinyalert("Error", "Run prediction first", "error")
        return()
      }

      if (!"student_id" %in% names(preds_raw)) {
        shinyalert("Error", "Predictions data has no student_id column", "error")
        return()
      }

      df_ml <- current_ml_df()
      has_gwa <- "gwa" %in% names(df_ml)
      model_type_rv(if (has_gwa) "model2" else "model1")

      tryCatch(
        {
          ensure_students_exist(db_pool, preds_raw)
          update_students_entry_year_from_upload(db_pool, preds_raw)
          ensure_students_cat_exist(db_pool, preds_raw)

          save_predictions_to_db(db_pool, preds_raw, model_type_rv())
          save_student_history(db_pool, preds_raw, model_type_rv())


          sql <- "
    insert into predictionlogfile(prediction_name)
values(?)
  "
          file_name <- input$csv_file$name

          DBI::dbExecute(
            db_pool,
            sql,
            params = file_name
          )


          shinyalert("Success", "Prediction results saved", "success")
        },
        error = function(e) {
          shinyalert("Error", paste("Failed to save:", e$message), "error")
        }
      )
    })

    # ---------------------------------------------------------------
    # CONFUSION MATRIX
    # ---------------------------------------------------------------

    output$confusion_heatmap <- renderPlot({
      cm <- last_cm()
      req(cm)
      dfcm <- as.data.frame(cm)
      colnames(dfcm) <- c("Actual", "Predicted", "Freq")

      ggplot(dfcm, aes(Predicted, Actual, fill = Freq)) +
        geom_tile(color = "white") +
        geom_text(aes(label = Freq), size = 6) +
        scale_fill_gradient(low = "white", high = "#2c7fb8") +
        theme_minimal()
    })

    # ---------------------------------------------------------------
    # FEATURE IMPORTANCE
    # ---------------------------------------------------------------

    output$feature_imp <- renderPlot({
      fi <- last_fi()
      req(fi)
      ggplot(fi, aes(reorder(feature, count), count)) +
        geom_col(fill = "#FF7F0E") +
        coord_flip() +
        theme_minimal()
    })

    # ---------------------------------------------------------------
    # DOWNLOAD HANDLERS
    # ---------------------------------------------------------------

    output$download_preds <- downloadHandler(
      filename = function() paste0("predictions_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(last_predictions(), file, row.names = FALSE)
      }
    )

    output$download_metrics <- downloadHandler(
      filename = function() paste0("metrics_", Sys.Date(), ".txt"),
      content = function(file) {
        m <- last_metrics()
        con <- file(file, "wt")
        if (is.null(m)) {
          writeLines("No metrics available", con)
        } else {
          writeLines("Confusion Matrix:", con)
          capture.output(print(m$confusion_matrix), file = con)
          writeLines(paste("Accuracy :", round(m$accuracy, 4)), con)
          writeLines(paste("Precision:", round(m$precision, 4)), con)
          writeLines(paste("Recall   :", round(m$recall, 4)), con)
          writeLines(paste("F1 Score :", round(m$f1, 4)), con)
        }
        close(con)
      }
    )
  })
}
