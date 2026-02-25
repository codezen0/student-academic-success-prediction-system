# ============================================================
# Adviser Module — Student Academic Profile & History
# Filters by adviser's department
# ============================================================

library(shiny)
library(DT)
library(dplyr)
library(ggplot2)

# ============================================================
# UI
# ============================================================

mod_adviser_predictions_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-header",
      h2("Adviser Dashboard – Student Mentorship"),
      p(class = "text-muted", "Track individual student progress and identify key risk factors for timely intervention.")
    ),
    br(),

    # ================= STUDENT LIST =================
    div(
      class = "table-wrapper",
      h3("Departmental Overview"),
      p("Click on a student to view their detailed academic profile and impact analysis.", class = "text-muted"),
      DTOutput(ns("tbl_department_students"))
    ),
    br(),

    # ================= INDIVIDUAL STUDENT VIEW =================
    uiOutput(ns("ui_student_details"))
  )
}

# ============================================================
# SERVER
# ============================================================

mod_adviser_predictions_server <- function(id, db_pool, user_info) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Selected student ID for details
    selected_sid <- reactiveVal(NULL)

    # ================= GET ADVISER DEPT =================
    adv_dept <- reactive({
      if (is.reactive(user_info)) {
        user_info()$department_id
      } else {
        user_info$department_id
      }
    })

    # ================= LOAD DATA =================
    raw_data <- reactive({
      dept_id <- adv_dept()
      if (is.null(dept_id)) {
        return(data.frame())
      }

      sql <- "
        SELECT
          h.student_id,
          s.program,
          s.gender,
          s.age             AS age_num,
          s.attendance_rate AS attendance_num,
          s.failed_subjects AS failures_num,
          s.study_load,
          s.is_irregular,
          s.scholarship_status,
          h.academic_year,
          h.semester,
          ELT(LEAST(4, GREATEST(1, h.academic_year - LEAST(COALESCE(s.academic_year, fy.first_ay), fy.first_ay) + 1)), '1st', '2nd', '3rd', '4th') AS yearlevel_cat,
          h.predicted_gwa   AS gwa_numeric,
          h.predicted_risk  AS risk_status,
          h.pass_prob       AS pass_probability
        FROM student_history h
        LEFT JOIN (
          SELECT student_id, MIN(academic_year) AS first_ay
          FROM student_history
          WHERE model_type = 'model2'
          GROUP BY student_id
        ) fy ON h.student_id = fy.student_id
        LEFT JOIN students s      ON h.student_id = s.student_id
        LEFT JOIN programs p      ON LOWER(s.program) = LOWER(p.program_code)
        WHERE h.model_type = 'model2'
          AND p.department_id = ?
        ORDER BY h.academic_year DESC, h.semester DESC, h.student_id
      "

      df <- dbGetQuery(db_pool, sql, params = list(dept_id))

      if (nrow(df) > 0) {
        # Human-readable labels for the list and details
        df$risk_status <- tolower(df$risk_status)
        df$risk_status[df$risk_status %in% c("pass", "likely_pass")] <- "pass"
        df$risk_status[df$risk_status %in% c("fail", "at-risk", "at_risk")] <- "fail"

        df$semester_cat <- ifelse(df$semester == 1, "1st", "2nd")

        # Categorical Transformations for UI
        df$age_cat <- case_when(
          df$age_num <= 19 ~ "18-19",
          df$age_num <= 21 ~ "20-21",
          TRUE ~ "22+"
        )

        df$attendance_cat <- case_when(
          df$attendance_num >= 90 ~ "High",
          df$attendance_num >= 80 ~ "Moderate",
          is.na(df$attendance_num) ~ "N/A",
          TRUE ~ "Low"
        )

        df$failures_cat <- case_when(
          df$failures_num == 0 ~ "None",
          df$failures_num <= 2 ~ "Few",
          is.na(df$failures_num) ~ "N/A",
          TRUE ~ "Many"
        )

        df$study_load <- gsub("_", " ", tools::toTitleCase(as.character(df$study_load)))
        df$is_irregular <- tools::toTitleCase(as.character(df$is_irregular))
        df$scholarship_status <- gsub("_", "-", tools::toTitleCase(as.character(df$scholarship_status)))

        df$gwa_cat <- case_when(
          df$gwa_numeric <= 1.5 ~ "Excellent",
          df$gwa_numeric <= 2.25 ~ "Average",
          TRUE ~ "Poor"
        )
      }

      df
    })

    # ================= MAIN TABLE =================
    output$tbl_department_students <- renderDT({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(datatable(data.frame(Message = "No student data available.")))
      }

      # Latest record per student
      df_latest <- df %>%
        group_by(student_id) %>%
        slice(1) %>%
        ungroup() %>%
        mutate(
          pass_prob_fmt = paste0(round(pass_probability, 1), "%")
        )

      datatable(
        df_latest %>% select(student_id, program, yearlevel_cat, risk_status, pass_prob_fmt),
        class = "display compact cell-border",
        selection = "single",
        colnames = c("Student ID", "Program", "Year Level", "Predicted Status", "Pass Probability"),
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = "ltip",
          autoWidth = FALSE,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        ),
        rownames = FALSE
      ) %>%
        formatStyle("risk_status",
          color = styleEqual(c("pass", "fail"), c("#16a34a", "#dc2626")),
          fontWeight = "bold",
          textTransform = "uppercase"
        )
    })

    # Row click handler
    observeEvent(input$tbl_department_students_rows_selected, {
      df <- raw_data() %>%
        group_by(student_id) %>%
        slice(1) %>%
        ungroup()
      idx <- input$tbl_department_students_rows_selected
      selected_sid(df$student_id[idx])
    })

    # ================= DETAILS VIEW =================
    output$ui_student_details <- renderUI({
      sid <- selected_sid()
      if (is.null(sid)) {
        return(NULL)
      }

      df <- raw_data() %>%
        filter(student_id == sid) %>%
        slice(1)
      if (nrow(df) == 0) {
        return(NULL)
      }

      # Determine status color
      status_color <- if (df$risk_status == "pass") "green" else "red"
      status_icon <- if (df$risk_status == "pass") "check-circle" else "exclamation-triangle"

      tagList(
        div(
          class = "student-profile-header",
          div(
            style = "display: flex; justify-content: space-between; align-items: center;",
            h2(paste("Student Profile:", sid), style = "margin: 0;"),
            actionButton(ns("close_details"), "Back to List", class = "btn-secondary", icon = icon("arrow-left"))
          )
        ),
        br(),

        # KPI ROW
        fluidRow(
          valueBox(
            tools::toTitleCase(df$risk_status),
            "Predicted Status",
            icon = icon(status_icon),
            color = status_color,
            width = 4
          ),
          valueBox(
            paste0(round(df$pass_probability, 1), "%"),
            "Pass Probability",
            icon = icon("chart-pie"),
            color = "blue",
            width = 4
          ),
          valueBox(
            df$gwa_cat,
            "Latest GWA Status",
            icon = icon("graduation-cap"),
            color = "purple",
            width = 4
          )
        ),
        div(
          class = "analytics-row",
          # LEFT: TREND & HISTORY
          div(
            style = "flex: 1.5; display: flex; flex-direction: column; gap: 20px;",
            div(
              class = "table-wrapper",
              h4("Historical Performance Trend"),
              plotOutput(ns("plot_student_trend"), height = "250px")
            ),
            div(
              class = "table-wrapper",
              h4("Academic Term History"),
              DTOutput(ns("tbl_student_history"))
            )
          ),
          # RIGHT: IMPACT ANALYSIS
          div(
            style = "flex: 1;",
            div(
              class = "table-wrapper",
              h4("Prediction Impact Analysis"),
              p("Top factors influencing the current prediction:", class = "text-muted"),
              uiOutput(ns("ui_impact_analysis"))
            )
          )
        )
      )
    })

    observeEvent(input$close_details, {
      selected_sid(NULL)
    })

    # Explanations for selected student
    student_explanations <- reactive({
      sid <- selected_sid()
      req(sid)

      sql <- "
        SELECT h.academic_year, h.semester, e.feature_name, e.feature_value, e.rule_applied, e.impact
        FROM student_history h
        LEFT JOIN prediction_explanations e ON h.student_id = e.student_id
          AND h.academic_year = e.academic_year
          AND h.semester = e.semester
        WHERE h.student_id = ? AND h.model_type = 'model2'
        ORDER BY h.academic_year DESC, h.semester DESC
      "
      tryCatch(dbGetQuery(db_pool, sql, params = list(sid)), error = function(e) data.frame())
    })

    output$ui_impact_analysis <- renderUI({
      sid <- selected_sid()
      expl <- student_explanations()

      if (nrow(expl) == 0) {
        return(p("No detailed factor analysis available for this student.", class = "text-muted"))
      }

      # Current term factors
      current_expl <- expl %>%
        filter(academic_year == max(academic_year)) %>%
        filter(semester == max(semester))

      if (nrow(current_expl) == 0) {
        return(p("Analysis data missing for current term."))
      }

      # Format lists
      success_drivers <- current_expl %>% filter(impact %in% c("DECREASE_RISK", "POSITIVE"))
      risk_factors <- current_expl %>% filter(impact %in% c("INCREASE_RISK", "NEGATIVE"))

      tagList(
        div(
          style = "margin-bottom: 20px;",
          strong("Drivers of Success", style = "color: #16a34a; display: block; margin-bottom: 10px;"),
          if (nrow(success_drivers) > 0) {
            tags$ul(
              style = "margin: 0; padding-left: 20px;",
              lapply(seq_len(nrow(success_drivers)), function(i) {
                tags$li(paste0(success_drivers$feature_name[i], ": ", success_drivers$rule_applied[i]))
              })
            )
          } else {
            p("No major success drivers identified.", class = "text-muted", style = "margin-left: 20px;")
          }
        ),
        div(
          strong("Risk Factors", style = "color: #dc2626; display: block; margin-bottom: 10px;"),
          if (nrow(risk_factors) > 0) {
            tags$ul(
              style = "margin: 0; padding-left: 20px;",
              lapply(seq_len(nrow(risk_factors)), function(i) {
                tags$li(paste0(risk_factors$feature_name[i], ": ", risk_factors$rule_applied[i]))
              })
            )
          } else {
            p("No urgent risk factors identified.", class = "text-muted", style = "margin-left: 20px;")
          }
        )
      )
    })

    # History Data for selected student
    risk_by_term_data <- reactive({
      sid <- selected_sid()
      req(sid)

      sql <- "
        SELECT h.academic_year, h.semester, h.predicted_risk, h.pass_prob, h.predicted_gwa,
               a.attendance_rate, a.failed_subjects, a.gwa_trend
        FROM student_history h
        LEFT JOIN student_history_attributes a ON h.student_id = a.student_id
          AND h.academic_year = a.academic_year
          AND h.semester = a.semester
          AND h.model_type = a.model_type
        WHERE h.student_id = ? AND h.model_type = 'model2'
        ORDER BY h.academic_year ASC, h.semester ASC
      "
      df_hist <- tryCatch(dbGetQuery(db_pool, sql, params = list(sid)), error = function(e) data.frame())

      if (nrow(df_hist) > 0) {
        df_hist$risk_status <- tolower(df_hist$predicted_risk)
        df_hist$risk_status[df_hist$risk_status %in% c("pass", "likely_pass")] <- "pass"
        df_hist$risk_status[df_hist$risk_status %in% c("fail", "at-risk", "at_risk")] <- "fail"
      }

      df_hist
    })

    # Plot Trend
    output$plot_student_trend <- renderPlot({
      df <- risk_by_term_data()
      req(nrow(df) > 0)

      df$term <- paste0(df$academic_year, "\nS", df$semester)

      ggplot(df, aes(x = factor(term), y = pass_prob, group = 1)) +
        geom_line(color = "#2563eb", size = 1.2) +
        geom_point(aes(color = risk_status), size = 4) +
        scale_color_manual(values = c("pass" = "#16a34a", "fail" = "#dc2626")) +
        scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
        labs(x = "Academic Term", y = "Pass Probability", color = "Status") +
        theme_minimal() +
        theme(
          panel.grid.minor = element_blank(),
          axis.title = element_text(face = "bold")
        )
    })

    # History Table
    output$tbl_student_history <- renderDT({
      df_hist <- risk_by_term_data()
      req(nrow(df_hist) > 0)

      # Extract aggregate "why" for table view
      expl <- student_explanations()
      expl_summary <- if (nrow(expl) > 0) {
        expl %>%
          group_by(academic_year, semester) %>%
          summarise(
            explanation = paste(rule_applied, collapse = "; "),
            .groups = "drop"
          )
      } else {
        data.frame(academic_year = integer(), semester = integer(), explanation = character())
      }

      df_hist %>%
        left_join(expl_summary, by = c("academic_year", "semester")) %>%
        mutate(
          semester_label = ifelse(semester == 1, "1st", "2nd"),
          pass_pct = paste0(round(pass_prob, 1), "%"),
          gwa_fmt = round(predicted_gwa, 2)
        ) %>%
        select(
          academic_year, semester_label, risk_status, pass_pct,
          gwa_fmt, attendance_rate, failed_subjects, explanation
        ) %>%
        rename(
          `A.Y.` = academic_year,
          Sem = semester_label,
          Status = risk_status,
          `Pass %` = pass_pct,
          GWA = gwa_fmt,
          Att = attendance_rate,
          Fail = failed_subjects,
          `Key Factors` = explanation
        ) %>%
        datatable(
          class = "display compact cell-border",
          options = list(
            dom = "t",
            scrollX = TRUE,
            autoWidth = FALSE,
            columnDefs = list(list(className = "dt-center", targets = "_all"))
          ),
          rownames = FALSE
        ) %>%
        formatStyle("Status",
          color = styleEqual(c("pass", "fail"), c("#16a34a", "#dc2626")),
          fontWeight = "bold",
          textTransform = "uppercase"
        )
    })
  })
}
