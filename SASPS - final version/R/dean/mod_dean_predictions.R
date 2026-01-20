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
    h2("Dean Dashboard – Continuing Students (Model 2 Predictions)"),
    br(),
    
    # ====================== KPI CARDS ======================
    div(class = "analytics-row",
        div(class="analytic-card",
            h4("Total Students"),
            tags$span(class="card-value value-blue",
                      textOutput(ns("stat_total")))
        ),
        div(class="analytic-card",
            h4("Fail"),
            tags$span(class="card-value value-red",
                      textOutput(ns("stat_fail")))
        ),
        div(class="analytic-card",
            h4("Pass"),
            tags$span(class="card-value value-green",
                      textOutput(ns("stat_pass")))
        )
    ),
    
    br(),
    
    # ====================== BASIC CHARTS ======================
    h3("Basic Performance Overview"),
    div(class="charts-row",
        
        div(class="chart-card",
            h4("Overall Pass / Fail Distribution"),
            plotOutput(ns("chart_overall"), height="260px")
        ),
        
        div(class="chart-card",
            h4("Program Distribution"),
            plotOutput(ns("chart_program"), height="260px")
        ),
        
        div(class="chart-card",
            h4("Year Level Distribution"),
            plotOutput(ns("chart_yearlevel"), height="260px")
        ),
        
        div(class="chart-card",
            h4("Semester Distribution"),
            plotOutput(ns("chart_semester"), height="260px")
        )
    ),
    
    br(), hr(), br(),
    
    # ====================== ADVANCED ANALYTICS ======================
    h2("Advanced Analytics (Scroll to View)"),
    
    div(
      style = "
    max-height: 900px;
    overflow-y: auto;
    padding-right: 10px;
  ",
      
      # ================= ADVANCED ANALYTICS CARDS =================
      
      div(class="chart-card",
          style="margin-bottom:30px;",
          h4("PASS vs FAIL per Academic Year"),
          plotOutput(ns("aa_pass_fail_year"), height="420px")
      ),
      
      div(class="chart-card",
          style="margin-bottom:30px;",
          h4("PASS Students per Year by Program"),
          plotOutput(ns("aa_pass_year_program"), height="420px")
      ),
      
      div(class="chart-card",
          style="margin-bottom:30px;",
          h4("FAIL Students per Year by Program"),
          plotOutput(ns("aa_fail_year_program"), height="420px")
      ),
      
      div(class="chart-card",
          style="margin-bottom:30px;",
          h4("PASS & FAIL per Semester"),
          plotOutput(ns("aa_semester_combined"), height="420px")
      )
    ),
    
    br(), hr(), br(),
    
    # ====================== TABLES ======================
    h3("PASS Students"),
    DTOutput(ns("tbl_pass")),
    br(),
    
    h3("FAIL Students"),
    DTOutput(ns("tbl_fail"))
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
          sc.year_level AS yearlevel_cat,
          sc.gwa        AS gwa_cat,
          h.academic_year,
          h.semester,
          h.predicted_risk AS risk_status
        FROM student_history h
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
      
      # Year level
      df$yearlevel_cat <- case_when(
        df$yearlevel_cat %in% c("1","1st") ~ "1st Year",
        df$yearlevel_cat %in% c("2","2nd") ~ "2nd Year",
        df$yearlevel_cat %in% c("3","3rd") ~ "3rd Year",
        df$yearlevel_cat %in% c("4","4th") ~ "4th Year",
        TRUE ~ as.character(df$yearlevel_cat)
      )
      df$yearlevel_cat <- factor(df$yearlevel_cat,
                                 levels = c("1st Year","2nd Year","3rd Year","4th Year"))
      
      # Semester
      df$semester_cat <- factor(ifelse(df$semester == 1, "1st", "2nd"),
                                levels = c("1st","2nd"))
      
      df
    })
    
    # ============================================================
    # KPI CARDS
    # ============================================================
    output$stat_total <- renderText(nrow(raw_data()))
    output$stat_pass  <- renderText(sum(raw_data()$risk_status == "pass"))
    output$stat_fail  <- renderText(sum(raw_data()$risk_status == "fail"))
    
    # ============================================================
    # BASIC CHARTS
    # ============================================================
    output$chart_overall <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      pie(table(df$risk_status),
          col=c(pass="#10b981", fail="#ef4444"))
    })
    
    output$chart_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      ggplot(df, aes(program, fill=program)) +
        geom_bar() +
        scale_fill_manual(values=program_colors) +
        theme_minimal() +
        theme(axis.text.x=element_text(angle=45,hjust=1),
              legend.position="none")
    })
    
    output$chart_yearlevel <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      ggplot(df, aes(yearlevel_cat)) +
        geom_bar(fill="#2563eb") +
        theme_minimal()
    })
    
    output$chart_semester <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      ggplot(df, aes(semester_cat)) +
        geom_bar(fill="#6366f1") +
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
        summarise(n=n(), .groups="drop") %>%
        ggplot(aes(factor(academic_year), n, fill=risk_status)) +
        geom_col(position="dodge") +
        scale_fill_manual(values=c(pass="#10b981", fail="#ef4444")) +
        theme_minimal()
    })
    
    output$aa_pass_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      
      df %>%
        filter(risk_status=="pass") %>%
        group_by(academic_year, program) %>%
        summarise(n=n(), .groups="drop") %>%
        ggplot(aes(factor(academic_year), n, color=program, group=program)) +
        geom_line() +
        geom_point() +
        scale_color_manual(values=program_colors) +
        theme_minimal() +
        theme(axis.text.x=element_text(angle=45,hjust=1))
    })
    
    output$aa_fail_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      
      df %>%
        filter(risk_status=="fail") %>%
        group_by(academic_year, program) %>%
        summarise(n=n(), .groups="drop") %>%
        ggplot(aes(factor(academic_year), n, fill=program)) +
        geom_col(position="dodge") +
        scale_fill_manual(values=program_colors) +
        theme_minimal() +
        theme(axis.text.x=element_text(angle=45,hjust=1))
    })
    
    output$aa_semester_combined <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(plot_no_data())
      
      df %>%
        group_by(semester_cat, risk_status) %>%
        summarise(n=n(), .groups="drop") %>%
        ggplot(aes(semester_cat, n, fill=risk_status)) +
        geom_col(position="dodge") +
        scale_fill_manual(values=c(pass="#10b981", fail="#ef4444")) +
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
