# R/mod_faculty_view_results.R
# Faculty view for prediction results + at-risk listing
# Assumes "prediction" column values: "At Risk" and "Not At Risk"
library(shiny)
library(DT)
library(DBI)
library(dplyr)
library(plotly)

mod_faculty_view_results_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Prediction Results & At-Risk Students",
       style = "font-weight:700;color:#1b3e73;margin-bottom:12px;"),
    
    # ===============================
    # SEMESTER FILTER DROPDOWN
    # ===============================
    div(style="background:white;padding:14px;border-radius:12px;
              box-shadow:0 2px 6px rgba(0,0,0,0.05);margin-bottom:15px;",
        h4("🎓 Filter by Semester"),
        selectInput(ns("filter_semester"), "Choose Semester",
                    choices = "Loading...", width="300px")
    ),
    
    # ===============================
    # SUMMARY ROW
    # ===============================
    fluidRow(
      column(
        width = 12,
        div(style="background:white;padding:18px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.06);margin-bottom:20px;",
            h4("📊 Summary"),
            fluidRow(
              column(4, tags$div(style="font-size:20px;font-weight:700;", 
                                 textOutput(ns("total_count"))), tags$div("Total Records")),
              column(4, tags$div(style="font-size:20px;font-weight:700;color:#c0392b;", 
                                 textOutput(ns("at_risk_count"))), tags$div("At-Risk")),
              column(4, tags$div(style="font-size:20px;font-weight:700;color:#27ae60;", 
                                 textOutput(ns("not_risk_count"))), tags$div("Not At-Risk"))
            )
        )
      )
    ),
    
    # ===============================
    # PIE CHART
    # ===============================
    fluidRow(
      column(
        width = 12,
        div(style="background:#eef5ff;padding:20px;border-radius:12px;
                 border-left:6px solid #1b3e73;box-shadow:0 2px 6px rgba(0,0,0,0.06);margin-bottom:20px;",
            h4("🔎 Analytics"),
            plotlyOutput(ns("prediction_plot"), height = "380px"),
            tags$small("Hover for details.")
        )
      )
    ),
    
    hr(),
    
    # ===============================
    # ALL PREDICTIONS TABLE
    # ===============================
    fluidRow(
      column(
        width = 12,
        div(style="background:white;padding:14px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.06);",
            h4("All Predictions"),
            DTOutput(ns("pred_table")),
            br(),
            downloadButton(ns("download_selected"), 
                           "⬇ Download Selected Row", 
                           class="btn btn-success")
        )
      )
    ),
    
    br(),
    
    # ===============================
    # AT-RISK TABLE
    # ===============================
    fluidRow(
      column(
        width = 12,
        div(style="background:#fff8f0;padding:14px;border-radius:12px;
                 border-left:6px solid #ff9800;box-shadow:0 2px 6px rgba(0,0,0,0.04);",
            h4("⚠ At-Risk Students"),
            DTOutput(ns("atrisk_table"))
        )
      )
    )
  )
}




# ============================================================
# FILE: mod_faculty_view_results.R
# Faculty view for prediction results + at-risk listing
# Pie Chart = Red (At-Risk) / Green (Pass)
# ============================================================

# ============================================================
# Faculty View — SERVER (with department-based filtering)
# ============================================================

mod_faculty_view_results_server <- function(id, db_pool, user_info = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---------------------------------------------------------
    # SAFE DB QUERY
    # ---------------------------------------------------------
    safe_query <- function(q, params=list()) {
      tryCatch({
        if (length(params)==0) dbGetQuery(db_pool, q)
        else dbGetQuery(db_pool, sqlInterpolate(db_pool, q, .dots=params))
      }, error=function(e) {
        showNotification(paste("DB Error:", e$message), type="error")
        data.frame()
      })
    }
    
    
    # ---------------------------------------------------------
    # LOAD SEMESTERS → DROPDOWN
    # ---------------------------------------------------------
    observe({
      sem <- safe_query("
        SELECT DISTINCT semester, academic_year,
               CONCAT(semester,' ',academic_year) AS label
        FROM fact_prediction_result
        ORDER BY academic_year DESC, semester DESC
      ")
      
      if (nrow(sem)==0) {
        updateSelectInput(session, "filter_semester", choices=c("No data available"))
      } else {
        updateSelectInput(
          session,
          "filter_semester",
          choices = setNames(
            paste(sem$semester, sem$academic_year),
            sem$label
          )
        )
      }
    })
    
    
    # ---------------------------------------------------------
    # LOAD & FILTER DATA
    # ---------------------------------------------------------
    load_prediction_data <- reactive({
      
      req(input$filter_semester)
      split_value <- strsplit(input$filter_semester, " ")[[1]]
      
      sem <- split_value[1]
      ay  <- split_value[2]
      
      df <- safe_query("
        SELECT
          result_key,
          student_id,
          program,
          yearlevel,
          semester,
          academic_year,
          gender,
          age,
          income,
          shs_gpa,
          admission_test_results AS pat_score,
          gwa,
          prediction,
          confidence,
          created_at
        FROM fact_prediction_result
        WHERE semester = ?sem AND academic_year = ?ay
        ORDER BY created_at DESC
      ", list(sem=sem, ay=ay))
      
      if (nrow(df)==0) return(df)
      
      # Clean blanks
      df$program[ df$program == "" | is.na(df$program)] <- "Unknown"
      df$yearlevel[df$yearlevel == "" | is.na(df$yearlevel)] <- "Unknown"
      
      # Risk Derivation
      df$risk <- ifelse(
        tolower(df$prediction) %in% c("at-risk", "fail", "dropout"),
        "At-Risk", "Pass"
      )
      
      # Optional: Department filtering (if needed)
      if (!is.null(user_info) && !is.null(user_info()$department)) {
        
        dept <- user_info()$department
        
        department_program_map <- list(
          "FCSIT" = c("BSIT", "BSCS", "ACT", "BSIS"),
          "FOE"   = c("BSCE","BSEE","BSCOME"),
          "FOT"   = c("BSFT"),
          "FHTM"  = c("BSHM","BSTM"),
          "FAS"   = c("BSC"),
          "FTVE"  = c("BIT","BEE","BTLE")
        )
        
        if (dept %in% names(department_program_map)) {
          allowed <- department_program_map[[dept]]
          df <- df[df$program %in% allowed, ]
        }
      }
      
      df
    })
    
    
    # ---------------------------------------------------------
    # SUMMARY CARDS
    # ---------------------------------------------------------
    output$total_count    <- renderText(nrow(load_prediction_data()))
    output$at_risk_count  <- renderText(sum(load_prediction_data()$risk == "At-Risk"))
    output$not_risk_count <- renderText(sum(load_prediction_data()$risk == "Pass"))
    
    
    # ---------------------------------------------------------
    # PIE CHART
    # ---------------------------------------------------------
    output$prediction_plot <- renderPlotly({
      df <- load_prediction_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% count(risk)
      
      plot_ly(
        d,
        labels = ~risk,
        values = ~n,
        type = "pie",
        textinfo = "label+percent",
        marker = list(colors=c("At-Risk"="#e74c3c", "Pass"="#27ae60")[d$risk])
      ) %>%
        layout(title="Prediction Risk Distribution")
    })
    
    
    # ---------------------------------------------------------
    # ALL PREDICTIONS TABLE
    # ---------------------------------------------------------
    output$pred_table <- renderDT({
      df <- load_prediction_data()
      if (nrow(df)==0)
        return(datatable(data.frame(Message="No prediction results found.")))
      
      datatable(
        df %>% select(student_id, program, yearlevel, semester, academic_year,
                      prediction, confidence, gwa, created_at),
        selection="single",
        options=list(pageLength=10, scrollX=TRUE)
      )
    })
    
    
    # ---------------------------------------------------------
    # AT RISK TABLE
    # ---------------------------------------------------------
    output$atrisk_table <- renderDT({
      df <- load_prediction_data() %>% filter(risk == "At-Risk")
      
      if (nrow(df)==0)
        return(datatable(data.frame(Message="No at-risk students found.")))
      
      datatable(
        df %>% select(student_id, program, yearlevel, gwa, prediction, confidence, created_at),
        options=list(pageLength=10, scrollX=TRUE)
      )
    })
    
    
    # ---------------------------------------------------------
    # DOWNLOAD SELECTED
    # ---------------------------------------------------------
    output$download_selected <- downloadHandler(
      filename = function() {
        sel <- input$pred_table_rows_selected
        df  <- load_prediction_data()
        if (is.null(sel)) "no_selection.csv"
        else paste0("prediction_", df$student_id[sel], ".csv")
      },
      content = function(file) {
        sel <- input$pred_table_rows_selected
        df  <- load_prediction_data()
        if (is.null(sel)) write.csv(data.frame(), file)
        else write.csv(df[sel, , drop=FALSE], file, row.names=FALSE)
      }
    )
    
  })
}




