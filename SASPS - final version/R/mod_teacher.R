# R/mod_teacher.R — updated to show uploaded datasets per semester AND predictions when available
library(shiny)
library(plotly)
library(DT)
library(dplyr)
library(DBI)

mod_teacher_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="page-container",
        h2("Faculty Dashboard", class="dash-title"),
        fluidRow(
          column(3,
                 div(class="filters-card",
                     h4("Filters"),
                     selectInput(ns("filter_program"), "Program", choices = c("All")),
                     selectInput(ns("filter_department"), "Department", choices = c("All")),
                     selectInput(ns("filter_year"), "Year Level", choices = c("All")),
                     selectInput(ns("filter_semester"), "Semester", choices = c("All")),
                     hr(),
                     downloadButton(ns("download_filtered"), "Download filtered CSV", class="btn btn-primary", style="width:100%")
                 )
          ),
          column(9,
                 fluidRow(
                   column(3, div(class="admin-card", h4(textOutput(ns("total_students"))), p("Total Predicted"))),
                   column(3, div(class="admin-card", h4(textOutput(ns("passing"))), p("Likely to Pass"))),
                   column(3, div(class="admin-card", h4(textOutput(ns("dropout"))), p("Predicted Dropout"))),
                   column(3, div(class="admin-card", h4(textOutput(ns("at_risk"))), p("At-Risk"), uiOutput(ns("at_risk_pct"))))
                 )
          )
        ),
        br(),
        # show uploaded datasets for selected semester
        fluidRow(
          column(12, div(class="plot-box", h3("Uploaded Datasets (selected semester)"), DTOutput(ns("datasets_table"))))
        ),
        br(),
        # charts and tables (same as before)
        fluidRow(
          column(6, div(class="plot-box", h3("Risk Distribution"), plotlyOutput(ns("risk_pie"), height="350px"))),
          column(6, div(class="plot-box", h3("Pass/Dropout by Program"), plotlyOutput(ns("program_trend"), height="350px")))
        ),
        br(),
        fluidRow(
          column(6, div(class="plot-box", h3("Pass/Dropout by Department"), plotlyOutput(ns("department_trend"), height="350px"))),
          column(6, div(class="plot-box", h3("Year Level Performance"), plotlyOutput(ns("yearlevel_trend"), height="350px")))
        ),
        br(),
        fluidRow(
          column(12, div(class="plot-box", h3("All Predictions"), DTOutput(ns("summary_table"))))
        ),
        br(),
        fluidRow(
          column(12, div(class="plot-box", h3("At-Risk / Predicted Dropout Students"), DTOutput(ns("dropout_table")), br(), downloadButton(ns("download_dropout"), "Download At-Risk List", class="btn btn-danger", style="width:100%")))
        )
    )
  )
}

mod_teacher_server <- function(id, db_pool) {
  if (missing(db_pool) || is.null(db_pool)) stop("db_pool required")
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    safe_query <- function(q, params = list()) {
      tryCatch({
        if (length(params) == 0) DBI::dbGetQuery(db_pool, q) else DBI::dbGetQuery(db_pool, sqlInterpolate(db_pool, q, .dots = params))
      }, error = function(e) { showNotification(paste("DB error:", e$message), type="error"); data.frame() })
    }
    
    # load semesters to filter
    semesters <- reactive({
      safe_query("SELECT semester_key, CONCAT(semester_name,' ',academic_year) as label FROM dim_semester WHERE is_active = 1 ORDER BY start_date DESC")
    })
    
    observe({
      sems <- semesters()
      choices <- if (nrow(sems)>0) c("All", setNames(as.list(sems$semester_key), sems$label)) else c("All")
      updateSelectInput(session, "filter_semester", choices = choices, selected = isolate(input$filter_semester %||% "All"))
    })
    
    # datasets table for selected semester (same query as mod_academic_data uses)
    get_datasets <- reactive({
      sk <- input$filter_semester
      if (is.null(sk) || sk == "All") {
        safe_query("SELECT d.dataset_key, d.dataset_name, d.uploaded_at, u.username as uploaded_by, d.type, s.semester_key, CONCAT(s.semester_name, ' ', s.academic_year) as semester_label FROM dim_dataset d LEFT JOIN `user` u ON d.uploaded_by_user_key=u.id LEFT JOIN dim_semester s ON d.semester_key = s.semester_key ORDER BY d.uploaded_at DESC")
      } else {
        safe_query("SELECT d.dataset_key, d.dataset_name, d.uploaded_at, u.username as uploaded_by, d.type FROM dim_dataset d LEFT JOIN `user` u ON d.uploaded_by_user_key=u.id WHERE d.semester_key = ?sk ORDER BY d.uploaded_at DESC", params = list(sk = as.integer(sk)))
      }
    })
    
    output$datasets_table <- renderDT({
      df <- get_datasets()
      if (nrow(df) == 0) datatable(data.frame(Message="No datasets found"), options=list(dom='t')) else datatable(df, options=list(pageLength=10, scrollX=TRUE), rownames = FALSE)
    }, server = FALSE)
    
    # ---------------------------------------------------------
    # Load prediction results (read-only for faculty). Use same query you had:
    # fact_prediction_result -> fact_prediction_batch -> dim_semester
    load_prediction_data <- reactive({
      q <- "
      SELECT 
        r.result_key,
        r.batch_key,
        r.student_id_nat AS student_id,
        r.predicted_label,
        r.department,
        r.program,
        r.yearlevel,
        r.shs_gpa,
        r.pat_score,
        r.gwa,
        r.income,
        b.created_at AS batch_created,
        s.semester_name,
        s.academic_year
      FROM fact_prediction_result r
      JOIN fact_prediction_batch b ON r.batch_key = b.batch_key
      JOIN dim_semester s ON b.semester_key = s.semester_key
      ORDER BY b.created_at DESC
      "
      safe_query(q)
    })
    
    dashboard_data <- load_prediction_data
    
    # filters based on actual prediction rows
    observe({
      df <- dashboard_data()
      if (nrow(df)==0) {
        updateSelectInput(session, "filter_program", choices = c("All"))
        updateSelectInput(session, "filter_department", choices = c("All"))
        updateSelectInput(session, "filter_year", choices = c("All"))
      } else {
        updateSelectInput(session, "filter_program", choices = c("All", sort(unique(na.omit(df$program)))), selected = isolate(input$filter_program %||% "All"))
        updateSelectInput(session, "filter_department", choices = c("All", sort(unique(na.omit(df$department)))), selected = isolate(input$filter_department %||% "All"))
        updateSelectInput(session, "filter_year", choices = c("All", sort(unique(na.omit(df$yearlevel)))), selected = isolate(input$filter_year %||% "All"))
      }
    })
    
    # apply filters
    filtered_data <- reactive({
      df <- dashboard_data()
      if (is.null(df) || nrow(df) == 0) return(df)
      prog <- input$filter_program %||% "All"
      dept <- input$filter_department %||% "All"
      yr <- input$filter_year %||% "All"
      sem <- input$filter_semester %||% "All"
      if (!is.null(prog) && prog != "All") df <- df[df$program == prog, , drop=FALSE]
      if (!is.null(dept) && dept != "All") df <- df[df$department == dept, , drop=FALSE]
      if (!is.null(yr) && yr != "All") df <- df[df$yearlevel == yr, , drop=FALSE]
      if (!is.null(sem) && sem != "All") df <- df[df$semester_name == sem | df$semester_name == (sem), , drop=FALSE] # sem is key or label depending on selector
      df
    })
    
    # KPI renders (same as earlier)
    output$total_students <- renderText({ nrow(filtered_data()) })
    output$passing <- renderText({ sum(tolower(filtered_data()$predicted_label) == "pass", na.rm=TRUE) })
    output$dropout <- renderText({ sum(tolower(filtered_data()$predicted_label) == "dropout", na.rm=TRUE) })
    output$at_risk <- renderText({ sum(tolower(filtered_data()$predicted_label) == "dropout", na.rm=TRUE) }) # same mapping
    output$at_risk_pct <- renderUI({
      df <- filtered_data(); total <- ifelse(is.null(df)||nrow(df)==0,0,nrow(df)); pct <- ifelse(total==0,0,round(sum(tolower(df$predicted_label)=="dropout")/total*100,1))
      tagList(tags$div(style="font-size:12px;color:#666;", paste0(pct,"% at-risk")), tags$div(style="background:#eee;height:8px;border-radius:4px;", tags$div(style=sprintf("width:%s%%;height:8px;background:#ff9f43;border-radius:4px;", pct))))
    })
    
    # charts & tables (reuse code from your version)
    output$risk_pie <- renderPlotly({
      df <- filtered_data()
      if (is.null(df) || nrow(df) == 0) return(plotly_empty())
      d <- df %>% count(predicted_label)
      plot_ly(d, labels = ~predicted_label, values = ~n, type = 'pie')
    })
    
    output$program_trend <- renderPlotly({
      df <- filtered_data()
      if (is.null(df) || nrow(df)==0) return(plotly_empty())
      d <- df %>% count(program, predicted_label)
      plot_ly(d, x=~program, y=~n, type='bar', color=~predicted_label) %>% layout(barmode='group')
    })
    
    output$department_trend <- renderPlotly({
      df <- filtered_data()
      if (is.null(df) || nrow(df)==0) return(plotly_empty())
      d <- df %>% count(department, predicted_label)
      plot_ly(d, x=~department, y=~n, type='bar', color=~predicted_label) %>% layout(barmode='stack')
    })
    
    output$yearlevel_trend <- renderPlotly({
      df <- filtered_data()
      if (is.null(df) || nrow(df)==0) return(plotly_empty())
      d <- df %>% count(yearlevel, predicted_label)
      plot_ly(d, x=~yearlevel, y=~n, type='bar', color=~predicted_label) %>% layout(barmode='group')
    })
    
    output$summary_table <- renderDT({
      df <- filtered_data()
      if (is.null(df) || nrow(df)==0) datatable(data.frame(Message="No predictions found"), options=list(dom='t')) else datatable(df, options=list(pageLength=15, scrollX=TRUE), rownames=FALSE)
    }, server = FALSE)
    
    output$dropout_table <- renderDT({
      df <- filtered_data()
      if (is.null(df) || nrow(df)==0) datatable(data.frame(Message="No at-risk students found"), options=list(dom='t')) else { df2 <- df %>% filter(tolower(predicted_label)=="dropout"); if (nrow(df2)==0) datatable(data.frame(Message="No at-risk students found"), options=list(dom='t')) else datatable(df2, options=list(pageLength=15, scrollX=TRUE), rownames=FALSE) }
    }, server = FALSE)
    
    output$download_filtered <- downloadHandler(
      filename = function() paste0("filtered_", Sys.Date(), ".csv"),
      content = function(file) write.csv(filtered_data(), file, row.names = FALSE)
    )
    output$download_dropout <- downloadHandler(
      filename = function() paste0("at_risk_students_", Sys.Date(), ".csv"),
      content = function(file) { df <- filtered_data() %>% filter(tolower(predicted_label)=="dropout"); write.csv(df, file, row.names = FALSE) }
    )
  })
}
