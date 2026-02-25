# ====================================================================
# Dean Dashboard – Continuing Students (Model 2 Predictions)
# Filters by dean's department_id
# ====================================================================

library(shiny)
library(DT)
library(ggplot2)
library(dplyr)

# ====================================================================
# UI MODULE
# ====================================================================

mod_dean_predictions_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-header",
      h2("Dean Dashboard – Department Analytics"),
      div(
        class = "header-actions",
        actionButton(ns("refresh_btn"), "Refresh Data", icon = icon("sync"), class = "btn-secondary")
      )
    ),
    p(class = "text-muted", "Strategic overview of continuing students (Model 2) in your department."),

    # ================= KPI CARDS =================
    div(
      class = "analytics-row",
      valueBoxOutput(ns("kpi_total"), width = 12),
      valueBoxOutput(ns("kpi_fail"), width = 12),
      valueBoxOutput(ns("kpi_risk_rate"), width = 12)
    ),
    hr(),

    # ================= STRATEGIC SUMMARY =================
    div(
      class = "table-wrapper",
      h3("Programs Most At-Risk"),
      p("Overview of institutional risk across your department.", class = "text-muted"),
      DTOutput(ns("tbl_program_summary"))
    ),

    # ================= KEY ANALYTICS =================
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Departmental Risk Distribution"),
        plotOutput(ns("chart_overall"), height = "400px")
      ),
      div(
        class = "table-wrapper",
        h3("Risk by Program Heatmap"),
        plotOutput(ns("chart_program_risk"), height = "400px")
      )
    ),
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Risk by Year Level"),
        plotOutput(ns("chart_yearlevel_risk"), height = "350px")
      ),
      div(
        class = "table-wrapper",
        h3("Risk by GWA Category"),
        plotOutput(ns("chart_gwa_risk"), height = "350px")
      )
    ),
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Risk by Gender"),
        plotOutput(ns("chart_gender_risk"), height = "350px")
      ),
      div(
        class = "table-wrapper",
        h3("Annual Risk Trend"),
        plotOutput(ns("chart_trend_year"), height = "350px")
      )
    ),
    hr(),

    # ================= TABLES (MODALS) =================
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("Predicted PASS Students"),
        actionButton(ns("view_pass_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-info")
      )
    ),
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("Predicted FAIL Students"),
        actionButton(ns("view_fail_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-danger")
      )
    )
  )
}

# ====================================================================
# SERVER MODULE
# ====================================================================

mod_dean_predictions_server <- function(id, db_pool, user_info) {
  moduleServer(id, function(input, output, session) {
    library(dplyr)
    library(ggplot2)
    library(DT)
    library(scales)

    ns <- session$ns

    # ================= REFRESH =================
    refresh_trigger <- reactiveVal(0)
    observeEvent(input$refresh_btn, {
      refresh_trigger(refresh_trigger() + 1)
    })

    # ================= COLOR PALETTE =================
    program_colors <- c(
      "BSED" = "#1f77b4", "BIT" = "#ff7f0e", "BTLED" = "#2ca02c", "BSCE" = "#d62728",
      "BSCOME" = "#9467bd", "BSCRIM" = "#8c564b", "BSEE" = "#e377c2", "BSME" = "#7f7f7f",
      "BSFT" = "#bcbd22", "BSHM" = "#17becf", "BSTM" = "#6366f1", "BSIT" = "#f97316"
    )

    plot_no_data <- function() {
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = "No data available", size = 6, fontface = "italic") +
        theme_void()
    }

    # ================= GET DEAN DEPARTMENT =================
    dean_dept <- reactive({
      if (is.reactive(user_info)) {
        user_info()$department_id
      } else {
        user_info$department_id
      }
    })

    # ================= LOAD DATA =================
    raw_data <- reactive({
      refresh_trigger()
      dept_id <- dean_dept()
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
          h.predicted_risk  AS risk_status
        FROM student_history h
        LEFT JOIN (
          SELECT student_id, MIN(academic_year) AS first_ay
          FROM student_history
          WHERE model_type = 'model2'
          GROUP BY student_id
        ) fy ON h.student_id = fy.student_id
        LEFT JOIN students s      ON h.student_id = s.student_id
        LEFT JOIN programs pr     ON s.program = pr.program_code
        WHERE h.model_type = 'model2'
          AND pr.department_id = ?
      "

      df <- dbGetQuery(db_pool, sql, params = list(dept_id))
      if (nrow(df) == 0) {
        return(df)
      }

      # Normalize Risk
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status %in% c("pass", "likely_pass")] <- "pass"
      df$risk_status[df$risk_status %in% c("fail", "at-risk", "at_risk")] <- "fail"
      df$risk_status <- factor(df$risk_status, levels = c("pass", "fail"))

      # GWA Category (Lower is better)
      df$gwa_cat <- case_when(
        df$gwa_numeric <= 1.5 ~ "Excellent",
        df$gwa_numeric <= 2.25 ~ "Average",
        TRUE ~ "Poor"
      )
      df$gwa_cat <- factor(df$gwa_cat, levels = c("Excellent", "Average", "Poor"))

      # Age Category (Dynamic)
      df$age_cat <- case_when(
        df$age_num <= 19 ~ "18-19",
        df$age_num <= 21 ~ "20-21",
        TRUE ~ "22+"
      )

      # Attendance Category (Dynamic)
      df$attendance_cat <- case_when(
        df$attendance_num >= 90 ~ "High",
        df$attendance_num >= 80 ~ "Moderate",
        is.na(df$attendance_num) ~ "N/A",
        TRUE ~ "Low"
      )

      # Failures Category (Dynamic)
      df$failures_cat <- case_when(
        df$failures_num == 0 ~ "None",
        df$failures_num <= 2 ~ "Few",
        is.na(df$failures_num) ~ "N/A",
        TRUE ~ "Many"
      )

      # Semester Label
      df$semester_cat <- ifelse(df$semester == 1, "1st", "2nd")

      # Capitalize Categories for display
      df$study_load <- gsub("_", " ", tools::toTitleCase(as.character(df$study_load)))
      df$is_irregular <- tools::toTitleCase(as.character(df$is_irregular))
      df$scholarship_status <- gsub("_", "-", tools::toTitleCase(as.character(df$scholarship_status)))

      # Academic Year Label
      df$year_label <- as.character(df$academic_year)

      df
    })

    # Strategic Columns for Table View
    strategic_cols <- c(
      "student_id", "program", "gender", "age_cat",
      "yearlevel_cat", "semester_cat", "gwa_cat", "attendance_cat",
      "failures_cat", "study_load", "is_irregular", "scholarship_status",
      "academic_year", "risk_status"
    )

    # ================= KPI =================
    output$kpi_total <- renderValueBox({
      df <- raw_data()
      valueBox(
        value = n_distinct(df$student_id),
        subtitle = "Total Students",
        color = "blue",
        icon = icon("users")
      )
    })

    output$kpi_fail <- renderValueBox({
      df <- raw_data()
      n_fail <- df %>%
        filter(risk_status == "fail") %>%
        pull(student_id) %>%
        n_distinct()
      valueBox(
        value = n_fail,
        subtitle = "At-Risk Students",
        color = "red",
        icon = icon("exclamation-triangle")
      )
    })

    output$kpi_risk_rate <- renderValueBox({
      df <- raw_data()
      n_tot <- n_distinct(df$student_id)
      n_fail <- df %>%
        filter(risk_status == "fail") %>%
        pull(student_id) %>%
        n_distinct()
      rate <- if (n_tot > 0) (n_fail / n_tot) * 100 else 0
      valueBox(
        value = paste0(round(rate, 1), "%"),
        subtitle = "Departmental Risk Rate",
        color = if (rate > 35) "red" else "green",
        icon = icon("chart-line")
      )
    })

    # ================= STRATEGIC SUMMARY =================
    program_summaries <- reactive({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(data.frame())
      }

      df %>%
        group_by(program) %>%
        summarise(
          Total = n_distinct(student_id),
          AtRisk = n_distinct(student_id[risk_status == "fail"]),
          .groups = "drop"
        ) %>%
        mutate(RiskRate = round(AtRisk / Total * 100, 1)) %>%
        arrange(desc(RiskRate))
    })

    output$tbl_program_summary <- renderDT({
      datatable(
        program_summaries(),
        class = "display compact cell-border",
        options = list(dom = "t", autoWidth = TRUE, columnDefs = list(list(className = "dt-center", targets = "_all")))
      ) %>%
        formatStyle("RiskRate",
          backgroundColor = styleInterval(c(20, 40), c("#dcfce7", "#fef9c3", "#fee2e2")),
          fontWeight = "bold"
        )
    })

    # ================= CHARTS =================
    output$chart_overall <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(plot_no_data())
      }

      df %>%
        count(risk_status) %>%
        ggplot(aes(x = risk_status, y = n, fill = risk_status)) +
        geom_col(width = 0.6, show.legend = FALSE) +
        geom_text(aes(label = n), vjust = -0.5, size = 5, fontface = "bold") +
        scale_fill_manual(values = c("pass" = "#10b981", "fail" = "#ef4444")) +
        labs(x = "Risk Status", y = "Student Count") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"))
    })

    output$chart_program_risk <- renderPlot({
      tbl <- program_summaries()
      if (nrow(tbl) == 0) {
        return(plot_no_data())
      }

      ggplot(tbl, aes(x = reorder(program, RiskRate), y = RiskRate, fill = RiskRate)) +
        geom_col() +
        coord_flip() +
        geom_text(aes(label = paste0(RiskRate, "%")), hjust = -0.1, size = 4, fontface = "bold") +
        scale_fill_gradient(low = "#86efac", high = "#ef4444") +
        labs(x = "Program", y = "Risk Rate (%)") +
        theme_minimal() +
        theme(legend.position = "none", axis.title = element_text(face = "bold"))
    })

    output$chart_yearlevel_risk <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(plot_no_data())
      }

      sql <- "
        SELECT h.student_id, h.academic_year, s.academic_year as entry_year
        FROM student_history h
        JOIN students s ON h.student_id = s.student_id
        WHERE h.model_type = 'model2'
      "
      # Use the dynamic yearlevel_cat from SQL
      df_processed <- df %>%
        mutate(year_level = paste0(yearlevel_cat, " Year"))

      df_processed %>%
        filter(risk_status == "fail") %>%
        count(year_level) %>%
        ggplot(aes(x = year_level, y = n, fill = year_level)) +
        geom_col(width = 0.6, show.legend = FALSE) +
        geom_text(aes(label = n), vjust = -0.5, size = 5, fontface = "bold") +
        scale_fill_brewer(palette = "Purples") +
        labs(x = "Year Level", y = "At-Risk Students") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"))
    })

    output$chart_gwa_risk <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(plot_no_data())
      }

      df %>%
        group_by(gwa_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(gwa_cat) %>%
        mutate(pct = n / sum(n) * 100) %>%
        ggplot(aes(x = gwa_cat, y = pct, fill = risk_status)) +
        geom_bar(stat = "identity", position = "stack") +
        geom_text(aes(label = paste0(round(pct, 0), "%")), position = position_stack(vjust = 0.5), color = "white", fontface = "bold") +
        scale_fill_manual(values = c("pass" = "#10b981", "fail" = "#ef4444")) +
        labs(x = "GWA Category", y = "Distribution (%)", fill = "Status") +
        theme_minimal() +
        theme(legend.position = "bottom", axis.title = element_text(face = "bold"))
    })

    output$chart_gender_risk <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(plot_no_data())
      }

      df %>%
        group_by(gender) %>%
        summarise(n = n_distinct(student_id), fail = n_distinct(student_id[risk_status == "fail"]), .groups = "drop") %>%
        mutate(rate = fail / n * 100) %>%
        ggplot(aes(gender, rate, fill = gender)) +
        geom_col(width = 0.5) +
        geom_text(aes(label = paste0(round(rate, 1), "%")), vjust = -0.5, fontface = "bold") +
        scale_fill_manual(values = c("male" = "#60a5fa", "female" = "#f472b6")) +
        labs(x = "Gender", y = "Risk Rate (%)") +
        theme_minimal() +
        theme(legend.position = "none", axis.title = element_text(face = "bold"))
    })

    output$chart_trend_year <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(plot_no_data())
      }

      df %>%
        group_by(academic_year, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        ggplot(aes(factor(academic_year), n, group = risk_status, color = risk_status)) +
        geom_line(size = 1.2) +
        geom_point(size = 3) +
        scale_color_manual(values = c("pass" = "#10b981", "fail" = "#ef4444")) +
        labs(x = "Academic Year", y = "Student Count", color = "Status") +
        theme_minimal() +
        theme(legend.position = "bottom", axis.title = element_text(face = "bold"))
    })

    # ================= MODAL HANDLERS =================
    observeEvent(input$view_pass_btn, {
      df <- raw_data() %>% filter(risk_status == "pass")
      showModal(modalDialog(
        title = "Predicted PASS Students",
        size = "l",
        DTOutput(ns("modal_tbl_pass")),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      output$modal_tbl_pass <- renderDT({
        datatable(df[, strategic_cols],
          colnames = c(
            "Student ID", "Program", "Gender", "Age Group",
            "Year", "Sem", "GWA", "Attendance",
            "Failures", "Load", "Irregular?", "Scholarship",
            "A.Y.", "Risk Status"
          ),
          options = list(pageLength = 10, scrollX = TRUE, columnDefs = list(list(className = "dt-center", targets = "_all")))
        )
      })
    })

    observeEvent(input$view_fail_btn, {
      df <- raw_data() %>% filter(risk_status == "fail")
      showModal(modalDialog(
        title = "Predicted FAIL Students",
        size = "l",
        DTOutput(ns("modal_tbl_fail")),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      output$modal_tbl_fail <- renderDT({
        datatable(df[, strategic_cols],
          colnames = c(
            "Student ID", "Program", "Gender", "Age Group",
            "Year", "Sem", "GWA", "Attendance",
            "Failures", "Load", "Irregular?", "Scholarship",
            "A.Y.", "Risk Status"
          ),
          options = list(pageLength = 10, scrollX = TRUE, columnDefs = list(list(className = "dt-center", targets = "_all")))
        )
      })
    })
  })
}
