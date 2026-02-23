# ============================================================
# Adviser Dashboard – Student Predictions & Progress
# ============================================================

mod_adviser_predictions_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Adviser Dashboard – Student Predictions & Progress"),
    p("Students are tracked from 1st to 3rd year per academic year; year level updates automatically as they progress each school year.", class = "text-muted"),
    br(),

    # ================= FILTERS =================
    fluidRow(
      column(
        6,
        selectInput(ns("filter_student"),
          "Search Student",
          choices = "All",
          selected = "All"
        )
      ),
      column(
        6,
        selectInput(ns("filter_year"),
          "Academic Year",
          choices = "All",
          selected = "All"
        )
      )
    ),
    br(), hr(),

    # ================= KPI =================
    fluidRow(
      column(
        4,
        div(
          class = "analytic-card",
          h4("Total Records"),
          textOutput(ns("stat_total"))
        )
      ),
      column(
        4,
        div(
          class = "analytic-card",
          h4("PASS"),
          textOutput(ns("stat_pass"))
        )
      ),
      column(
        4,
        div(
          class = "analytic-card",
          h4("FAIL"),
          textOutput(ns("stat_fail"))
        )
      )
    ),
    br(),

    # ================= STUDENT HISTORY TABLE =================
    h3("Student Academic History"),
    DTOutput(ns("tbl_student")),
    br(),

    # ================= STUDENT TREND (Hidden until selected) =================
    uiOutput(ns("selected_student_section"))
  )
}

mod_adviser_predictions_server <- function(id, db_pool, user_info) {
  moduleServer(id, function(input, output, session) {
    # ================= GET ADVISER INFO =================
    adviser_info <- reactive({
      if (is.reactive(user_info)) {
        user_info()
      } else {
        user_info
      }
    })

    # ================= LOAD DATA (Filter by adviser's department) =================
    raw_data <- reactive({
      adviser <- adviser_info()
      if (is.null(adviser) || is.null(adviser$department_id)) {
        return(data.frame())
      }

      sql <- "
        SELECT
          h.student_id,
          s.program,
          s.gender,
          ELT(LEAST(3, GREATEST(1, h.academic_year - LEAST(COALESCE(s.academic_year, fy.first_ay), fy.first_ay) + 1)), '1st', '2nd', '3rd') AS year_level,
          h.academic_year,
          h.semester,
          h.predicted_risk AS risk_status,
          h.pass_prob AS pass_probability
        FROM student_history h
        LEFT JOIN (
          SELECT student_id, MIN(academic_year) AS first_ay
          FROM student_history
          WHERE model_type = 'model2'
          GROUP BY student_id
        ) fy ON h.student_id = fy.student_id
        LEFT JOIN students s      ON h.student_id = s.student_id
        LEFT JOIN students_cat sc ON h.student_id = sc.student_id
        LEFT JOIN programs p      ON LOWER(s.program) = LOWER(p.program_code)
        WHERE h.model_type = 'model2'
          AND p.department_id = ?
        ORDER BY h.academic_year DESC, h.semester DESC, h.student_id
      "

      df <- dbGetQuery(db_pool, sql, params = list(adviser$department_id))

      if (nrow(df) == 0) {
        return(data.frame())
      }

      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status %in% c("likely_pass", "pass")] <- "pass"
      df$risk_status[df$risk_status %in% c("fail", "at-risk", "at_risk")] <- "fail"
      df$risk_status <- factor(df$risk_status, levels = c("pass", "fail"))

      df$semester <- factor(df$semester, labels = c("1st", "2nd"))

      df
    })

    # ================= TRACK SELECTED STUDENT =================
    selected_student <- reactiveVal(NULL)

    # ================= UPDATE FILTERS =================
    observe({
      df <- raw_data()
      if (nrow(df) == 0) {
        return()
      }

      updateSelectInput(session, "filter_student",
        choices = c("All", sort(unique(df$student_id)))
      )

      updateSelectInput(session, "filter_year",
        choices = c("All", sort(unique(df$academic_year)))
      )
    })

    # ================= FILTERED DATA =================
    filtered_data <- reactive({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(df)
      }

      if (input$filter_student != "All") {
        df <- df %>% filter(student_id == input$filter_student)
      }

      if (input$filter_year != "All") {
        df <- df %>% filter(academic_year == input$filter_year)
      }

      df
    })

    # ================= KPI =================
    output$stat_total <- renderText(nrow(filtered_data()))
    output$stat_pass <- renderText(sum(filtered_data()$risk_status == "pass"))
    output$stat_fail <- renderText(sum(filtered_data()$risk_status == "fail"))

    # ================= TABLE WITH ACTION BUTTONS =================
    output$tbl_student <- renderDT({
      df <- filtered_data()
      if (nrow(df) == 0) {
        return(datatable(data.frame(Message = "No data available")))
      }

      # Add action button column
      df$action <- sapply(seq_len(nrow(df)), function(i) {
        sid <- as.character(df$student_id[i])
        sprintf(
          '<button class="btn btn-info btn-sm" data-student-id="%s" onclick="Shiny.setInputValue(\'%s\', this.getAttribute(\'data-student-id\'), {priority: \'event\'})" >View Progress</button>',
          sid,
          session$ns("view_student_btn")
        )
      })

      display_df <- df %>% select(student_id, program, year_level, semester, academic_year, risk_status, action)

      datatable(
        display_df,
        escape = FALSE,
        filter = "top",
        options = list(
          pageLength = 8,
          scrollX = TRUE,
          columnDefs = list(
            list(orderable = FALSE, targets = 6)
          )
        )
      )
    })

    # ================= HANDLE VIEW BUTTON CLICK =================
    observeEvent(input$view_student_btn, {
      selected_student(input$view_student_btn)
    })

    # ================= RISK BY SEMESTER/YEAR TABLE WITH EXPLANATIONS =================
    risk_by_term_data <- reactive({
      sid <- selected_student()
      if (is.null(sid) || sid == "") {
        return(data.frame())
      }

      df <- raw_data() %>% filter(student_id == sid)
      if (nrow(df) == 0) {
        return(data.frame())
      }

      # Load student profile + new attributes for context
      stu_sql <- "
        SELECT gwa, shs_grade, admission_test_result, family_income,
               attendance_rate, failed_subjects, cumulative_failures,
               gwa_trend, study_load, is_irregular, scholarship_status
        FROM students WHERE student_id = ? LIMIT 1
      "
      profile <- tryCatch(dbGetQuery(db_pool, stu_sql, params = list(sid)), error = function(e) NULL)

      # Load stored explanations (if any)
      expl_sql <- "
        SELECT academic_year, semester, feature_name, feature_value, rule_applied, impact
        FROM prediction_explanations
        WHERE student_id = ? AND model_type = 'model2'
        ORDER BY academic_year, semester
      "
      expl <- tryCatch(
        dbGetQuery(db_pool, expl_sql, params = list(sid)),
        error = function(e) data.frame()
      )

      # Build one row per term with plain-English explanation
      df <- df %>%
        mutate(
          time_order = as.numeric(academic_year) * 10 + as.numeric(semester),
          pass_pct = round(as.numeric(pass_probability) * 100, 1),
          semester_label = as.character(semester)
        ) %>%
        arrange(time_order)

      why_list <- character(nrow(df))
      for (i in seq_len(nrow(df))) {
        ay <- df$academic_year[i]
        sem <- df$semester[i]
        risk <- as.character(df$risk_status[i])
        pass_pct <- df$pass_pct[i]
        is_fail <- risk == "fail"

        # Build explanation using stored explanations + profile data
        expl_rows <- if (nrow(expl) > 0) expl[expl$academic_year == ay & expl$semester == as.numeric(sem), ] else data.frame()

        why_list[i] <- build_plain_english_explanation(
          is_fail = is_fail,
          pass_pct = pass_pct,
          profile = profile,
          expl_rows = expl_rows
        )
      }

      df %>%
        transmute(
          `Academic Year` = academic_year,
          Semester = semester_label,
          `Year Level` = as.character(year_level),
          `Risk Status` = ifelse(risk_status == "fail", "AT RISK", "PASS"),
          `Pass Probability (%)` = pass_pct,
          `Why predicted this way` = why_list
        )
    })

    # ================= PLAIN-ENGLISH EXPLANATION BUILDER =================
    build_plain_english_explanation <- function(is_fail, pass_pct, profile, expl_rows) {
      factors <- character(0)
      actions <- character(0)

      # Extract profile values safely
      p <- if (!is.null(profile) && nrow(profile) > 0) profile[1, ] else NULL

      if (!is.null(p)) {
        # --- GWA Check ---
        gwa_val <- suppressWarnings(as.numeric(p$gwa))
        if (!is.na(gwa_val)) {
          if (gwa_val > 2.5) {
            factors <- c(factors, sprintf("\U0001F4C9 Low grades: GWA is %.2f, which is below the passing standard of 2.5", gwa_val))
            actions <- c(actions, "Enroll in tutorial or academic support program")
          } else if (gwa_val > 2.0) {
            factors <- c(factors, sprintf("\U0001F7E1 Grades need attention: GWA is %.2f, close to the 2.5 cutoff", gwa_val))
          } else {
            factors <- c(factors, sprintf("\U0001F7E2 Good grades: GWA is %.2f", gwa_val))
          }
        }

        # --- GWA Trend ---
        gwa_trend <- as.character(p$gwa_trend)
        if (!is.na(gwa_trend) && gwa_trend != "") {
          if (gwa_trend == "declining") {
            factors <- c(factors, "\U0001F4C9 Grades are declining compared to last semester")
            actions <- c(actions, "Monitor academic progress closely")
          } else if (gwa_trend == "improving") {
            factors <- c(factors, "\U0001F4C8 Grades are improving compared to last semester")
          }
        }

        # --- Attendance ---
        att_val <- suppressWarnings(as.numeric(p$attendance_rate))
        if (!is.na(att_val)) {
          if (att_val < 70) {
            factors <- c(factors, sprintf("\U0001F3EB Very low attendance: only %.0f%% of classes attended", att_val))
            actions <- c(actions, "Refer to counseling for attendance issues")
          } else if (att_val < 80) {
            factors <- c(factors, sprintf("\U0001F7E1 Below-average attendance: %.0f%% of classes attended", att_val))
            actions <- c(actions, "Encourage better class attendance")
          } else {
            factors <- c(factors, sprintf("\U0001F7E2 Good attendance: %.0f%% of classes attended", att_val))
          }
        }

        # --- Failed Subjects ---
        failed <- suppressWarnings(as.integer(p$failed_subjects))
        cum_failed <- suppressWarnings(as.integer(p$cumulative_failures))
        if (!is.na(failed) && failed > 0) {
          if (!is.na(cum_failed) && cum_failed > failed) {
            factors <- c(factors, sprintf("\U0001F4CB Failed %d subject(s) this semester (%d total across all semesters)", failed, cum_failed))
          } else {
            factors <- c(factors, sprintf("\U0001F4CB Failed %d subject(s) this semester", failed))
          }
          actions <- c(actions, "Review failed subjects and consider retake schedule")
        } else if (!is.na(cum_failed) && cum_failed > 0) {
          factors <- c(factors, sprintf("\U0001F7E1 Has %d previously failed subject(s) in record", cum_failed))
        }

        # --- SHS Grade ---
        shs_val <- suppressWarnings(as.numeric(p$shs_grade))
        if (!is.na(shs_val)) {
          if (shs_val < 78) {
            factors <- c(factors, sprintf("\U0001F4CA Below-average Senior High School grade: %.0f out of 100", shs_val))
          }
        }

        # --- Admission Test ---
        adm_val <- suppressWarnings(as.numeric(p$admission_test_result))
        if (!is.na(adm_val)) {
          if (adm_val < 65) {
            factors <- c(factors, sprintf("\U0001F4CA Low admission test score: %d out of 100", adm_val))
          }
        }

        # --- Study Load ---
        study <- as.character(p$study_load)
        if (!is.na(study) && study == "part_time") {
          factors <- c(factors, "\U0001F4DA Part-time student, which may affect academic performance")
        }

        # --- Irregular Status ---
        irreg <- as.character(p$is_irregular)
        if (!is.na(irreg) && irreg == "yes") {
          factors <- c(factors, "\U000026A0 Irregular student (not following standard curriculum sequence)")
        }

        # --- Family Income ---
        income_val <- suppressWarnings(as.numeric(p$family_income))
        if (!is.na(income_val) && income_val <= 12000) {
          factors <- c(factors, "\U0001F4B0 Low family income, which may indicate financial stress")
          actions <- c(actions, "Refer to scholarship or financial aid office")
        }
      }

      # Also include stored model explanations if available
      if (!is.null(expl_rows) && nrow(expl_rows) > 0 && "feature_name" %in% names(expl_rows)) {
        for (j in seq_len(min(nrow(expl_rows), 3))) {
          feat <- expl_rows$feature_name[j]
          val <- expl_rows$feature_value[j]
          impact <- expl_rows$impact[j]
          if (!is.na(feat) && !is.na(impact)) {
            icon <- if (impact == "INCREASE_RISK") "\U0001F534" else "\U0001F7E2"
            factors <- c(factors, sprintf("%s %s: %s", icon, feat, ifelse(is.na(val), "N/A", val)))
          }
        }
      }

      # Build final text
      if (is_fail) {
        header <- sprintf("This student is predicted AT RISK this semester (%.0f%% chance of passing).\n\n", ifelse(!is.na(pass_pct), pass_pct, 0))
        header <- paste0(header, "Here are the reasons why:\n")
      } else {
        header <- sprintf("This student is predicted to PASS this semester (%.0f%% chance of passing).\n\n", ifelse(!is.na(pass_pct), pass_pct, 0))
        if (length(factors) > 0) {
          header <- paste0(header, "Contributing factors:\n")
        } else {
          header <- paste0(header, "The student's overall profile is within acceptable ranges.")
          return(header)
        }
      }

      # List factors
      body <- paste(paste0("  - ", factors), collapse = "\n")

      # Suggested actions (only for at-risk)
      action_text <- ""
      if (is_fail && length(actions) > 0) {
        actions <- unique(actions)
        action_text <- paste0("\n\nSuggested actions:\n", paste(paste0("  \U0001F4A1 ", actions), collapse = "\n"))
      }

      paste0(header, body, action_text)
    }

    output$tbl_risk_by_term <- renderDT({
      df <- risk_by_term_data()
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(data.frame(Message = "No risk assessment data for this student.")))
      }
      datatable(
        df,
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          columnDefs = list(
            list(width = "35%", targets = 5)
          )
        )
      )
    })

    # ================= SELECTED STUDENT SECTION (Conditionally Rendered) =================
    output$selected_student_section <- renderUI({
      if (is.null(selected_student()) || selected_student() == "") {
        return(NULL)
      }

      sid <- selected_student()
      tagList(
        hr(),
        h3(paste("Student Progress – ID:", sid)),
        h4("Risk Assessment by Semester and Year"),
        p("For each term, the table shows how the student was predicted (PASS or AT RISK) and why, so panelists can see which factors drove the prediction. Attributes may be incomplete (capstone scope).", class = "text-muted"),
        DTOutput(session$ns("tbl_risk_by_term")),
        br(),
        h4("Prediction Trend Over Time"),
        plotOutput(session$ns("trend_risk"), height = "350px"),
        br(),
        h4("Summary for Panelists"),
        verbatimTextOutput(session$ns("explanation_text"))
      )
    })

    # ================= STUDENT TREND PLOT =================
    output$trend_risk <- renderPlot({
      if (is.null(selected_student()) || selected_student() == "") {
        return(NULL)
      }

      sid <- selected_student()
      df <- raw_data()
      df_selected <- df %>% filter(student_id == sid)

      if (nrow(df_selected) == 0) {
        plot.new()
        text(.5, .5, paste("No data for student", sid), cex = 1.2)
        return()
      }

      # Create proper time period ordering (2022 1st, 2022 2nd, 2023 1st, 2023 2nd, etc.)
      df_selected <- df_selected %>%
        mutate(
          time_period = paste(academic_year, semester),
          time_order = as.numeric(academic_year) * 10 + as.numeric(gsub("[^0-9]", "", as.character(semester)))
        ) %>%
        arrange(time_order)

      df_selected$time_period <- factor(df_selected$time_period, levels = unique(df_selected$time_period))

      # Use pass_probability if available, else use binary 0/1
      if ("pass_probability" %in% names(df_selected) && !all(is.na(df_selected$pass_probability))) {
        df_selected$plot_value <- df_selected$pass_probability
        y_label <- "Pass Probability (%)"
        y_breaks <- seq(0, 1, 0.2)
        y_labels <- paste0(seq(0, 100, 20), "%")
      } else {
        df_selected$plot_value <- as.numeric(df_selected$risk_status == "pass")
        y_label <- "Prediction Status"
        y_breaks <- c(0, 1)
        y_labels <- c("AT RISK", "PASS")
      }

      # Add threshold line at 0.6 (60% pass probability threshold)
      p <- ggplot(df_selected, aes(x = time_period, y = plot_value, group = 1)) +
        geom_hline(yintercept = 0.6, linetype = "dashed", color = "gray60", size = 1) +
        # Add smooth trend line (LOESS) for better visualization
        geom_smooth(method = "loess", se = TRUE, color = "#2563eb", fill = "#2563eb", alpha = 0.15, size = 1.5) +
        geom_line(color = "#2563eb", size = 0.8, alpha = 0.5) +
        geom_point(
          aes(color = risk_status),
          size = 6,
          stroke = 1.5,
          color = "white"
        ) +
        geom_point(
          aes(color = risk_status),
          size = 4
        ) +
        scale_color_manual(
          values = c("pass" = "#22c55e", "fail" = "#ef4444"),
          name = "Status"
        ) +
        scale_y_continuous(
          breaks = y_breaks,
          labels = y_labels,
          limits = c(-0.05, 1.05)
        ) +
        labs(
          x = "Academic Year / Semester",
          y = y_label,
          title = paste("Prediction Trend – Student", sid),
          subtitle = "Green = PASS, Red = AT RISK | Blue trend line shows smoothed trajectory"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(size = 14, face = "bold"),
          plot.subtitle = element_text(size = 10, color = "gray50"),
          panel.grid.major = element_line(color = "#f0f0f0"),
          panel.grid.minor = element_line(color = "#fafafa"),
          legend.position = "top"
        )

      print(p)
    })

    # ================= EXPLANATION FOR SELECTED STUDENT =================
    output$explanation_text <- renderPrint({
      if (is.null(selected_student()) || selected_student() == "") {
        return(NULL)
      }

      student_id <- selected_student()

      # Load student record to compute simple checks (gwa, shs)
      stu_sql <- "SELECT * FROM students WHERE student_id = ? LIMIT 1"
      stu_row <- tryCatch(dbGetQuery(db_pool, stu_sql, params = list(student_id)), error = function(e) NULL)

      cat(sprintf("Risk Assessment for Student %s\n", student_id))
      cat(strrep("=", 70), "\n\n")

      simple_msgs <- c()
      if (!is.null(stu_row) && nrow(stu_row) > 0) {
        s <- stu_row[1, ]

        # GWA check
        if ("gwa" %in% names(s)) {
          gwa <- as.numeric(s$gwa)
          if (!is.na(gwa)) {
            if (gwa > 2.5) {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F534 LOW GWA: %.2f (above 2.5 cutoff — at risk of failing)", gwa))
            } else {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F7E2 GWA: %.2f (within passing range)", gwa))
            }
          }
        }

        # Attendance check
        if ("attendance_rate" %in% names(s)) {
          att <- as.numeric(s$attendance_rate)
          if (!is.na(att)) {
            if (att < 70) {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F534 VERY LOW ATTENDANCE: %.0f%% — student is missing many classes", att))
            } else if (att < 80) {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F7E1 BELOW-AVERAGE ATTENDANCE: %.0f%%", att))
            } else {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F7E2 Attendance: %.0f%% (good)", att))
            }
          }
        }

        # Failed subjects check
        if ("failed_subjects" %in% names(s)) {
          fs <- as.integer(s$failed_subjects)
          if (!is.na(fs) && fs > 0) {
            simple_msgs <- c(simple_msgs, sprintf("\U0001F534 FAILED %d SUBJECT(S) this semester", fs))
          } else {
            simple_msgs <- c(simple_msgs, "\U0001F7E2 No failed subjects this semester")
          }
        }

        # Cumulative failures
        if ("cumulative_failures" %in% names(s)) {
          cf <- as.integer(s$cumulative_failures)
          if (!is.na(cf) && cf > 0) {
            simple_msgs <- c(simple_msgs, sprintf("\U0001F7E1 Total failed subjects across all semesters: %d", cf))
          }
        }

        # GWA trend
        if ("gwa_trend" %in% names(s)) {
          trend <- as.character(s$gwa_trend)
          if (!is.na(trend)) {
            label <- switch(trend,
              "declining" = "\U0001F534 GRADES ARE DECLINING — student is doing worse than last semester",
              "improving" = "\U0001F7E2 Grades are improving — student is doing better than last semester",
              "stable" = "\U0001F7E2 Grades are stable",
              paste("GWA trend:", trend)
            )
            simple_msgs <- c(simple_msgs, label)
          }
        }

        # SHS Grade check
        shs_col <- names(s)[grepl("shs|high.*school|hs_grade|shs_grade", names(s), ignore.case = TRUE)][1]
        if (!is.na(shs_col)) {
          shs_val <- as.numeric(s[[shs_col]])
          if (!is.na(shs_val)) {
            if (shs_val < 78) {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F7E1 Below-average Senior High School grade: %.0f", shs_val))
            } else {
              simple_msgs <- c(simple_msgs, sprintf("\U0001F7E2 Senior High School grade: %.0f (acceptable)", shs_val))
            }
          }
        }

        # Study load
        if ("study_load" %in% names(s) && as.character(s$study_load) == "part_time") {
          simple_msgs <- c(simple_msgs, "\U0001F7E1 Part-time student — limited time for academics")
        }

        # Irregular status
        if ("is_irregular" %in% names(s) && as.character(s$is_irregular) == "yes") {
          simple_msgs <- c(simple_msgs, "\U000026A0 Irregular student — not following standard curriculum sequence")
        }
      }

      if (length(simple_msgs) > 0) {
        cat("Assessment Factors:\n")
        for (m in simple_msgs) cat("  ", m, "\n")
      } else {
        cat("No specific risk indicators found.\n")
      }

      cat("\n")
      cat("Suggested Actions:\n")
      cat("  \U0001F4A1 Review the student's semester-by-semester trend above\n")
      cat("  \U0001F4A1 If at risk, schedule a meeting with the student\n")
      cat("  \U0001F4A1 Consider referral to academic counseling if grades are declining\n")
      cat("\n(See the table above for detailed semester-by-semester risk assessment and the specific reasons for each prediction.)\n")
    })
  })
}
