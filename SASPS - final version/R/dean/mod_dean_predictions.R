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
    h2("Dean Dashboard – Department Analytics"),
    p("Overview of continuing students (Model 2) in your department: at-risk rates, program comparison, and trends. Students are tracked from 1st to 3rd year per academic year.", class = "text-muted"),
    br(),
    
    # ====================== KPI CARDS ======================
    div(class = "analytics-row",
        div(class="analytic-card",
            h4("Total Students"),
            tags$span(class="card-value value-blue", textOutput(ns("stat_total")))
        ),
        div(class="analytic-card",
            h4("Students at Risk"),
            tags$span(class="card-value value-red", textOutput(ns("stat_fail")))
        ),
        div(class="analytic-card",
            h4("At-Risk Rate"),
            tags$span(class="card-value value-orange", textOutput(ns("stat_risk_rate")))
        )
    ),
    
    br(),
    
    # ====================== PROGRAM SUMMARY TABLE ======================
    h3("Program Risk Summary"),
    p("Compare programs by number of students and at-risk rate. Use this to prioritize support.", class = "text-muted"),
    DTOutput(ns("tbl_program_summary")),
    br(),
    
    # ====================== KEY CHARTS ======================
    h3("Department Overview"),
    fluidRow(
      column(6,
        div(class="chart-card",
            h4("Pass vs At-Risk (Students)"),
            plotOutput(ns("chart_overall"), height="280px")
        )
      ),
      column(6,
        div(class="chart-card",
            h4("At-Risk Rate by Program"),
            plotOutput(ns("chart_program_risk"), height="280px")
        )
      )
    ),
    br(),
    
    fluidRow(
      column(6,
        div(class="chart-card",
            h4("At-Risk Students by Year Level"),
            plotOutput(ns("chart_yearlevel_risk"), height="280px")
        )
      ),
      column(6,
        div(class="chart-card",
            h4("Trend: At-Risk Count by Academic Year"),
            plotOutput(ns("chart_trend_year"), height="280px")
        )
      )
    ),
    
    br(), hr(), br(),
    
    # ====================== TRENDS ======================
    h3("Trends Over Time"),
    fluidRow(
      column(12,
        div(class="chart-card",
            h4("Pass vs At-Risk by Academic Year"),
            plotOutput(ns("aa_pass_fail_year"), height="320px")
        )
      )
    ),
    fluidRow(
      column(6,
        div(class="chart-card",
            h4("At-Risk Students per Year by Program"),
            plotOutput(ns("aa_fail_year_program"), height="320px")
        )
      ),
      column(6,
        div(class="chart-card",
            h4("Pass vs At-Risk by Semester"),
            plotOutput(ns("aa_semester_combined"), height="320px")
        )
      )
    ),
    
    br(), hr(), br(),
    
    # ====================== STUDENT TABLES ======================
    h3("Student Lists"),
    h4("Students at Risk"),
    DTOutput(ns("tbl_fail")),
    br(),
    h4("Students Predicted to Pass"),
    DTOutput(ns("tbl_pass"))
  )
}

# ====================================================================
# SERVER MODULE
# ====================================================================

mod_dean_predictions_server <- function(id, db_pool, user_info) {
  moduleServer(id, function(input, output, session) {
    
    # ============================================================
    # COLOR PALETTE
    # ============================================================
    program_colors <- c(
      "BSED"="#1f77b4","BIT"="#ff7f0e","BTLED"="#2ca02c","BSCE"="#d62728",
      "BSCOME"="#9467bd","BSCRIM"="#8c564b","BSEE"="#e377c2","BSME"="#7f7f7f",
      "BSFT"="#bcbd22","BSHM"="#17becf","BSTM"="#6366f1","BSIT"="#f97316"
    )
    
    plot_no_data <- function() {
      plot.new()
      text(.5, .5, "No data available", cex = 1.2)
    }
    
    # ============================================================
    # GET DEAN DEPARTMENT
    # ============================================================
    dean_dept <- reactive({
      if (is.reactive(user_info)) user_info()$department_id
      else user_info$department_id
    })
    
    # ============================================================
    # LOAD DATA (MODEL 2 ONLY)
    # Year level computed from first academic year in history: 1st–3rd (capped); auto-updates each school year.
    # ============================================================
    raw_data <- reactive({
      dept_id <- dean_dept()
      if (is.null(dept_id)) return(data.frame())
      
      sql <- "
        SELECT
          h.student_id,
          s.program,
          s.gender,
          sc.age        AS age_cat,
          ELT(LEAST(3, GREATEST(1, h.academic_year - LEAST(COALESCE(s.academic_year, fy.first_ay), fy.first_ay) + 1)), '1st', '2nd', '3rd') AS yearlevel_cat,
          sc.gwa        AS gwa_cat,
          h.academic_year,
          h.semester,
          h.predicted_risk AS risk_status
        FROM student_history h
        LEFT JOIN (
          SELECT student_id, MIN(academic_year) AS first_ay
          FROM student_history
          WHERE model_type = 'model2'
          GROUP BY student_id
        ) fy ON h.student_id = fy.student_id
        LEFT JOIN students s      ON h.student_id = s.student_id
        LEFT JOIN students_cat sc ON h.student_id = sc.student_id
        LEFT JOIN programs pr     ON s.program = pr.program_code
        WHERE h.model_type = 'model2'
          AND pr.department_id = ?
      "
      
      df <- dbGetQuery(db_pool, sql, params = list(dept_id))
      if (nrow(df) == 0) return(df)
      
      # Normalize risk labels
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status %in% c("pass","likely_pass")] <- "pass"
      df$risk_status[df$risk_status %in% c("fail","at-risk","at_risk")] <- "fail"
      df$risk_status <- factor(df$risk_status, levels = c("pass","fail"))
      
      # Year level display (1st, 2nd, 3rd only)
      df$yearlevel_cat <- paste0(as.character(df$yearlevel_cat), " Year")
      df$yearlevel_cat <- factor(df$yearlevel_cat,
                                 levels = c("1st Year","2nd Year","3rd Year"))
      
      # Semester
      df$semester_cat <- factor(ifelse(df$semester == 1, "1st", "2nd"),
                                levels = c("1st","2nd"))
      
      df
    })
    
    # ============================================================
    # KPI CARDS (distinct students, at-risk rate)
    # ============================================================
    output$stat_total <- renderText({
      df <- raw_data()
      if (nrow(df) == 0) return("0")
      n_distinct(df$student_id)
    })
    output$stat_fail <- renderText({
      df <- raw_data()
      if (nrow(df) == 0) return("0")
      df %>% filter(risk_status == "fail") %>% pull(student_id) %>% n_distinct()
    })
    output$stat_risk_rate <- renderText({
      df <- raw_data()
      n_tot <- n_distinct(df$student_id)
      if (n_tot == 0) return("0%")
      n_at_risk <- df %>% filter(risk_status == "fail") %>% pull(student_id) %>% n_distinct()
      paste0(round(n_at_risk / n_tot * 100, 1), "%")
    })

    # ============================================================
    # PROGRAM SUMMARY TABLE
    # ============================================================
    program_summary <- reactive({
      df <- raw_data()
      if (nrow(df) == 0) return(data.frame())
      df %>%
        group_by(program) %>%
        summarise(
          total_students = n_distinct(student_id),
          at_risk_students = n_distinct(student_id[risk_status == "fail"]),
          .groups = "drop"
        ) %>%
        mutate(at_risk_pct = round(at_risk_students / total_students * 100, 1)) %>%
        arrange(desc(at_risk_pct))
    })

    output$tbl_program_summary <- renderDT({
      tbl <- program_summary()
      if (nrow(tbl) == 0) return(datatable(data.frame(Message = "No data available")))
      datatable(
        tbl,
        colnames = c("Program", "Total Students", "Students at Risk", "At-Risk %"),
        rownames = FALSE,
        options = list(pageLength = 12, dom = "tip"),
        caption = "Sort by At-Risk % to see which programs need the most support."
      ) %>%
        formatStyle("at_risk_pct",
                    backgroundColor = styleInterval(c(25, 50), c("#dcfce7", "#fef9c3", "#fee2e2")),
                    fontWeight = "bold")
    })

    # ============================================================
    # DEPARTMENT OVERVIEW CHARTS
    # ============================================================
    output$chart_overall <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(plot_no_data())
      tot <- n_distinct(df$student_id)
      at_risk <- df %>% filter(risk_status == "fail") %>% pull(student_id) %>% n_distinct()
      pass_count <- tot - at_risk
      d <- data.frame(status = c("Pass", "At Risk"), n = c(pass_count, at_risk))
      ggplot(d, aes(x = "", y = n, fill = status)) +
        geom_col(width = 0.6) +
        coord_flip() +
        scale_fill_manual(values = c("Pass" = "#10b981", "At Risk" = "#ef4444")) +
        labs(x = NULL, y = "Number of students", fill = NULL) +
        theme_minimal() +
        theme(legend.position = "top", axis.text.y = element_blank())
    })

    output$chart_program_risk <- renderPlot({
      tbl <- program_summary()
      if (nrow(tbl) == 0) return(plot_no_data())
      ggplot(tbl, aes(x = reorder(program, at_risk_pct), y = at_risk_pct, fill = at_risk_pct)) +
        geom_col() +
        scale_fill_gradient(low = "#86efac", high = "#ef4444", name = "At-risk %") +
        labs(x = "Program", y = "At-risk rate (%)", title = "Higher bars = more focus needed") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
        coord_flip()
    })

    output$chart_yearlevel_risk <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(plot_no_data())
      df %>%
        filter(risk_status == "fail") %>%
        group_by(yearlevel_cat) %>%
        summarise(n = n_distinct(student_id), .groups = "drop") %>%
        ggplot(aes(x = yearlevel_cat, y = n, fill = yearlevel_cat)) +
        geom_col(show.legend = FALSE) +
        scale_fill_manual(values = c("1st Year" = "#3b82f6", "2nd Year" = "#8b5cf6", "3rd Year" = "#ec4899")) +
        labs(x = "Year level", y = "Students at risk") +
        theme_minimal()
    })

    output$chart_trend_year <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(plot_no_data())
      df %>%
        filter(risk_status == "fail") %>%
        group_by(academic_year) %>%
        summarise(n = n_distinct(student_id), .groups = "drop") %>%
        ggplot(aes(x = factor(academic_year), y = n, fill = n)) +
        geom_col() +
        scale_fill_gradient(low = "#fecaca", high = "#ef4444", name = "At-risk count") +
        labs(x = "Academic year", y = "Students at risk") +
        theme_minimal()
    })
    
    # ============================================================
    # ADVANCED ANALYTICS (MODEL 2 STYLE)
    # ============================================================
    output$aa_pass_fail_year <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      df %>%
        group_by(academic_year, risk_status) %>%
        summarise(n = n_distinct(student_id), .groups = "drop") %>%
        ggplot(aes(factor(academic_year), n, fill = risk_status)) +
        geom_col(position = "dodge") +
        scale_fill_manual(values = c(pass = "#10b981", fail = "#ef4444"), labels = c("Pass", "At Risk")) +
        labs(x = "Academic year", y = "Number of students", fill = NULL) +
        theme_minimal()
    })

    output$aa_fail_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      df %>%
        filter(risk_status == "fail") %>%
        group_by(academic_year, program) %>%
        summarise(n = n_distinct(student_id), .groups = "drop") %>%
        ggplot(aes(factor(academic_year), n, fill = program)) +
        geom_col(position = "dodge") +
        scale_fill_manual(values = program_colors) +
        labs(x = "Academic year", y = "Students at risk", fill = "Program") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })

    output$aa_semester_combined <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      df %>%
        group_by(semester_cat, risk_status) %>%
        summarise(n = n_distinct(student_id), .groups = "drop") %>%
        ggplot(aes(semester_cat, n, fill = risk_status)) +
        geom_col(position = "dodge") +
        scale_fill_manual(values = c(pass = "#10b981", fail = "#ef4444"), labels = c("Pass", "At Risk")) +
        labs(x = "Semester", y = "Number of students", fill = NULL) +
        theme_minimal()
    })
    
    # ============================================================
    # TABLES
    # ============================================================
    table_cols <- c("student_id","program","gender","age_cat",
                    "yearlevel_cat","semester_cat","gwa_cat",
                    "academic_year","risk_status")
    
    output$tbl_pass <- renderDT({
      df <- raw_data() %>% filter(risk_status=="pass")
      if (nrow(df)==0) return(datatable(data.frame(Message="No PASS students")))
      datatable(df[,table_cols], filter="top",
                options=list(pageLength=10, scrollX=TRUE))
    })
    
    output$tbl_fail <- renderDT({
      df <- raw_data() %>% filter(risk_status=="fail")
      if (nrow(df)==0) return(datatable(data.frame(Message="No FAIL students")))
      datatable(df[,table_cols], filter="top",
                options=list(pageLength=10, scrollX=TRUE))
    })
    
  })
}
