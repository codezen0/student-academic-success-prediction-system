# R/mod_admin_dashboard.R
# Admin Dashboard — RED/GREEN VERSION with Correct Legends
# Uses: fact_prediction_result

library(shiny)
library(DT)
library(dplyr)
library(DBI)
library(plotly)
library(ggplot2)
library(tidyr)

`%||%` <- function(x, y) if (!is.null(x)) x else y


# ======================================================
#                     UI
# ======================================================
mod_admin_dashboard_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(class = "admin-dashboard-container",
        
        # Header
        fluidRow(
          column(9, h2("Admin Dashboard",
                       style="font-weight:700;color:#1b3e73;margin-bottom:10px;")),
          column(3, style="text-align:right;",
                 actionButton(ns("refresh_all"), "Refresh",
                              icon = icon("sync"),
                              class="btn btn-outline-primary"))
        ),
        
        br(), hr(),
        
        div(class = "faculty-analytics",
            
            # ==============================================================
            # LEFT FILTER PANEL + KPI CARDS
            # ==============================================================
            fluidRow(
              
              # FILTERS
              column(3,
                     div(class="filters-card",
                         h4("Filters", style="font-weight:700;color:#1b3e73;"),
                         selectInput(ns("filter_program"), "Program", choices = c("All")),
                         selectInput(ns("filter_yearlevel"), "Year Level", choices = c("All")),
                         hr(),
                         downloadButton(ns("download_filtered"), "Download Filtered CSV",
                                        class="btn btn-primary", style="width:100%;"),
                         br(), br()
                     )
              ),
              
              # KPI CARDS
              column(9,
                     fluidRow(
                       column(3, div(class="admin-card",
                                     h4(htmlOutput(ns("total_students"))),
                                     p("Total Predicted")
                       )),
                       
                       column(3, div(class="admin-card",
                                     h4(htmlOutput(ns("passing"))),
                                     p("Likely to Pass")
                       )),
                       
                       column(3, div(class="admin-card",
                                     h4(htmlOutput(ns("dropout"))),
                                     p("Predicted Dropout")
                       )),
                       
                       column(3, div(class="admin-card",
                                     h4(htmlOutput(ns("at_risk"))),
                                     p("At-Risk Students"),
                                     uiOutput(ns("at_risk_pct"))
                       ))
                     )
              )
            ),
            
            br(),
            
            # ==============================================================
            # PIE + PROGRAM TREND
            # ==============================================================
            fluidRow(
              column(6, div(class="plot-box",
                            h3("Risk Distribution"),
                            plotlyOutput(ns("risk_pie"), height="350px"))),
              
              column(6, div(class="plot-box",
                            h3("Pass/Dropout by Program"),
                            plotlyOutput(ns("program_trend"), height="350px")))
            ),
            
            br(),
            
            # ==============================================================
            # YEAR LEVEL TREND + GWA BOX
            # ==============================================================
            fluidRow(
              column(6, div(class="plot-box",
                            h3("Pass/Dropout by Year Level"),
                            plotlyOutput(ns("yearlevel_trend"), height="350px"))),
              
              column(6, div(class="plot-box",
                            h3("GWA vs Predicted (boxplot)"),
                            plotlyOutput(ns("gwa_box"), height="350px")))
            ),
            
            br(),
            
            # ==============================================================
            # TIME TREND
            # ==============================================================
            fluidRow(
              column(12, div(class="plot-box",
                             h3("Predictions Over Time"),
                             plotlyOutput(ns("time_trend"), height="350px")))
            ),
            
            br(),
            
            # ==============================================================
            # HEATMAP
            # ==============================================================
            fluidRow(
              column(12, div(class="plot-box",
                             h3("Program × Year Level Heatmap"),
                             plotlyOutput(ns("prog_year_heatmap"), height="350px")))
            ),
            
            br(),
            
            # ==============================================================
            # SUMMARY TABLE
            # ==============================================================
            fluidRow(
              column(12,
                     h3("All Predictions", style="font-weight:700;color:#1b3e73;"),
                     div(class="plot-box", DTOutput(ns("summary_table")))
              )
            ),
            
            br(),
            
            # ==============================================================
            # AT-RISK TABLE
            # ==============================================================
            fluidRow(
              column(12,
                     h3("At-Risk / Predicted Dropout Students",
                        style="font-weight:700;color:#b91c1c;"),
                     div(class="plot-box",
                         DTOutput(ns("dropout_table")),
                         br(),
                         downloadButton(ns("download_dropout"),
                                        "Download At-Risk List",
                                        class="btn btn-danger",
                                        style="width:100%;")
                     ))
            )
            
        )
    )
  )
}



# ======================================================
#                     SERVER
# ======================================================
mod_admin_dashboard_server <- function(id, db_pool, open_users_callback = NULL) {
  
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---------------------------------------
    # SAFE QUERY
    # ---------------------------------------
    safe_query <- function(q) {
      tryCatch({
        dbGetQuery(db_pool, q)
      }, error = function(e) {
        showNotification(paste("DB Error:", e$message), type="error")
        data.frame()
      })
    }
    
    # ---------------------------------------
    # LOAD PREDICTIONS
    # ---------------------------------------
    load_prediction_data <- reactive({
      sql <- "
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
        ORDER BY created_at DESC
      "
      
      df <- safe_query(sql)
      
      if (nrow(df)==0) return(df)
      
      df$program   <- ifelse(is.na(df$program) | df$program == "", "Unknown", df$program)
      df$yearlevel <- ifelse(is.na(df$yearlevel) | df$yearlevel == "", "Unknown", df$yearlevel)
      
      df$risk <- ifelse(
        tolower(df$prediction) == "pass",
        "Pass",
        "Fail / At-Risk"
      )
      
      df
    })
    
    dashboard_data <- load_prediction_data
    
    # ---------------------------------------
    # FILTER INPUTS
    # ---------------------------------------
    observe({
      df <- dashboard_data()
      
      updateSelectInput(session, "filter_program",
                        choices = c("All", sort(unique(df$program))))
      
      updateSelectInput(session, "filter_yearlevel",
                        choices = c("All", sort(unique(df$yearlevel))))
    })
    
    # ---------------------------------------
    # FILTERED DATA
    # ---------------------------------------
    filtered_data <- reactive({
      df <- dashboard_data()
      if (nrow(df)==0) return(df)
      
      prog <- input$filter_program %||% "All"
      yr   <- input$filter_yearlevel %||% "All"
      
      if (prog != "All") df <- df[df$program == prog, ]
      if (yr != "All") df <- df[df$yearlevel == yr, ]
      
      df
    })
    
    # ---------------------------------------
    # KPI CARDS
    # ---------------------------------------
    output$total_students <- renderUI({
      HTML(paste0("<span style='font-weight:700;'>", nrow(filtered_data()), "</span>"))
    })
    
    output$passing <- renderUI({
      HTML(paste0(
        "<span style='color:#28a745;font-weight:700;'>",
        sum(filtered_data()$risk == "Pass"),
        "</span>"
      ))
    })
    
    output$dropout <- renderUI({
      HTML(paste0(
        "<span style='color:#d9534f;font-weight:700;'>",
        sum(filtered_data()$risk == "Fail / At-Risk"),
        "</span>"
      ))
    })
    
    output$at_risk <- renderUI({
      HTML(paste0(
        "<span style='color:#d9534f;font-weight:700;'>",
        sum(filtered_data()$risk == "Fail / At-Risk"),
        "</span>"
      ))
    })
    
    output$at_risk_pct <- renderUI({
      df <- filtered_data()
      total <- nrow(df)
      pct <- if (total == 0) 0 else round(sum(df$risk == "Fail / At-Risk") / total * 100, 1)
      
      tagList(
        tags$div(style="font-size:12px;color:#666;", paste0(pct, "% at-risk")),
        tags$div(style="background:#eee;height:8px;border-radius:4px;",
                 tags$div(style=sprintf("width:%s%%;height:8px;background:#d9534f;border-radius:4px;", pct)))
      )
    })
    
    # ---------------------------------------
    # PIE CHART (Correct Legend)
    # ---------------------------------------
    output$risk_pie <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% count(risk)
      
      plot_ly(
        d,
        labels = ~risk,
        values = ~n,
        type = "pie",
        marker = list(colors = c("Pass"="#28a745", "Fail / At-Risk"="#d9534f")[d$risk])
      )
    })
    
    # ---------------------------------------
    # PROGRAM TREND
    # ---------------------------------------
    output$program_trend <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% count(program, risk)
      
      plot_ly(
        d,
        x = ~program,
        y = ~n,
        type = "bar",
        color = ~risk,
        colors = c("Pass"="#28a745", "Fail / At-Risk"="#d9534f")
      ) %>% layout(barmode="group")
    })
    
    # ---------------------------------------
    # YEAR LEVEL TREND
    # ---------------------------------------
    output$yearlevel_trend <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% count(yearlevel, risk)
      
      plot_ly(
        d,
        x = ~yearlevel,
        y = ~n,
        type = "bar",
        color = ~risk,
        colors = c("Pass"="#28a745", "Fail / At-Risk"="#d9534f")
      ) %>% layout(barmode="group")
    })
    
    # ---------------------------------------
    # GWA BOX
    # ---------------------------------------
    output$gwa_box <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% filter(!is.na(gwa))
      
      plot_ly(
        d,
        x = ~risk,
        y = ~gwa,
        type = "box",
        color = ~risk,
        colors = c("Pass"="#28a745", "Fail / At-Risk"="#d9534f")
      )
    })
    
    # ---------------------------------------
    # TIME TREND
    # ---------------------------------------
    output$time_trend <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>%
        mutate(pred_date = as.Date(created_at)) %>%
        count(pred_date, risk)
      
      plot_ly(
        d,
        x = ~pred_date,
        y = ~n,
        type = "bar",
        color = ~risk,
        colors = c("Pass"="#28a745", "Fail / At-Risk"="#d9534f")
      ) %>% layout(barmode="stack")
    })
    
    # ---------------------------------------
    # HEATMAP
    # ---------------------------------------
    output$prog_year_heatmap <- renderPlotly({
      df <- filtered_data()
      if (nrow(df)==0) return(plotly_empty())
      
      d <- df %>% count(program, yearlevel)
      
      plot_ly(
        d,
        x = ~yearlevel,
        y = ~program,
        z = ~n,
        type = "heatmap",
        colorscale = "Blues",
        showscale = TRUE,   # <-- Show legend
        colorbar = list(
          title = "Number of Students",
          titleside = "right",
          titlefont = list(size = 14),
          tickfont  = list(size = 12),
          len = 0.8,          # length of the colorbar
          thickness = 15
        )
      ) %>%
        layout(
          xaxis = list(title = "Year Level"),
          yaxis = list(title = "Program")
        )
    })
    
    
    # ---------------------------------------
    # SUMMARY TABLE
    # ---------------------------------------
    output$summary_table <- renderDT({
      df <- filtered_data()
      if (nrow(df)==0) {
        datatable(data.frame(Message="No predictions found"))
      } else {
        datatable(df, options=list(pageLength=15, scrollX=TRUE))
      }
    })
    
    output$download_filtered <- downloadHandler(
      filename = function() paste0("filtered_predictions_", Sys.Date(), ".csv"),
      content = function(file) write.csv(filtered_data(), file, row.names=FALSE)
    )
    
    # ---------------------------------------
    # AT-RISK TABLE
    # ---------------------------------------
    output$dropout_table <- renderDT({
      df <- filtered_data() %>% filter(risk == "Fail / At-Risk")
      
      if (nrow(df)==0) {
        datatable(data.frame(Message="No at-risk students found"))
      } else {
        datatable(df, options=list(pageLength=15, scrollX=TRUE))
      }
    })
    
    output$download_dropout <- downloadHandler(
      filename = function() paste0("atrisk_students_", Sys.Date(), ".csv"),
      content = function(file) {
        df <- filtered_data() %>% filter(risk=="Fail / At-Risk")
        write.csv(df, file, row.names=FALSE)
      }
    )
    
  })
}
