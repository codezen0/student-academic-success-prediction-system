# ====================================================================
# Model 1 Dashboard (NO-GWA Students) — CATEGORICAL VERSION ONLY
# ====================================================================

library(shiny)
library(DT)
library(ggplot2)
library(dplyr)
library(grid)
library(gridExtra)

# ====================================================================
# UI
# ====================================================================

mod_admin_model1_predictions_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Incoming Students – Model 1 Analytics (NO GWA)"),
    
    actionButton(ns("refresh_btn"), "Refresh Data"),
    br(), br(),
    
    # ================= KPI =================
    fluidRow(
      valueBoxOutput(ns("kpi_total")),
      valueBoxOutput(ns("kpi_atrisk")),
      valueBoxOutput(ns("kpi_risk_rate"))
    ),
    
    hr(),
    
    # ================= RISK RANKING =================
    h3("Programs Most At-Risk"),
    DTOutput(ns("tbl_risk_programs")),
    
    br(), hr(),
    
    # ================= HEATMAP =================
    h3("Program Risk Heatmap"),
    plotOutput(ns("heatmap_program"), height = "350px"),
    
    br(), hr(),
    
    # ================= TRENDS =================
    h3("Risk Trend Over Time"),
    plotOutput(ns("trend_overall"), height = "350px"),
    
    br(),
    
    h3("At-Risk Trend per Program"),
    plotOutput(ns("trend_program"), height = "400px"),
    
    hr(),
    
    # ================= TABLES =================
    h3("Likely PASS Students"),
    downloadButton(ns("download_pass_csv"), "Download PASS (CSV)"),
    DTOutput(ns("tbl_pass")),
    
    br(),
    
    h3("AT-RISK Students"),
    downloadButton(ns("download_fail_csv"), "Download AT-RISK (CSV)"),
    DTOutput(ns("tbl_fail"))
  )
}



# ====================================================================
# SERVER
# ====================================================================
mod_admin_model1_predictions_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    
    library(dplyr)
    library(ggplot2)
    library(DT)
    library(shiny)
    library(scales)
    library(gridExtra)
    library(grid)
    
    # ================= REFRESH =================
    refresh_trigger <- reactiveVal(0)
    observeEvent(input$refresh_btn, {
      refresh_trigger(refresh_trigger() + 1)
    })
    
    # ================= LOAD DATA =================
    raw_data <- reactive({
      refresh_trigger()
      
      sql <- "
        SELECT 
          p.student_id,
          s.program,
          s.gender,
          sc.age AS age_cat,
          sc.family_income AS income_cat,
          sc.shs_grade AS shs_cat,
          sc.admission_test_result AS admission_cat,
          sc.semester AS semester_cat,
          p.risk_status,
          p.created_at
        FROM predictions p
        LEFT JOIN students s      ON p.student_id = s.student_id
        LEFT JOIN students_cat sc ON p.student_id = sc.student_id
        WHERE p.model_type = 'model1'
      "
      
      df <- dbGetQuery(db_pool, sql)
      if (nrow(df) == 0) return(df)
      
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status == "pass"] <- "likely_pass"
      df$risk_status[df$risk_status %in% c("fail","at-risk","at_risk")] <- "at-risk"
      df$created_at <- as.Date(df$created_at)
      
      df
    })
    
    # ================= KPI =================
    output$kpi_total <- renderValueBox({
      valueBox(nrow(raw_data()), "Total Students", color = "blue")
    })
    
    output$kpi_atrisk <- renderValueBox({
      valueBox(sum(raw_data()$risk_status == "at-risk"),
               "At-Risk Students", color = "red")
    })
    
    output$kpi_risk_rate <- renderValueBox({
      rate <- mean(raw_data()$risk_status == "at-risk") * 100
      valueBox(paste0(round(rate,1), "%"), "Institutional Risk Rate",
               color = ifelse(rate > 40, "red", "green"))
    })
    
    # ================= RISK BY PROGRAM =================
    risk_by_program <- reactive({
      df <- raw_data()
      req(nrow(df) > 0)
      
      df %>%
        group_by(program) %>%
        summarise(
          total = n(),
          at_risk = sum(risk_status == "at-risk"),
          risk_percent = round(at_risk / total * 100, 1),
          .groups = "drop"
        ) %>%
        arrange(desc(risk_percent))
    })
    
    output$tbl_risk_programs <- renderDT({
      datatable(risk_by_program(), options = list(pageLength = 10)) %>%
        formatStyle(
          "risk_percent",
          backgroundColor = styleInterval(
            c(20, 40),
            c("#10b981", "#facc15", "#ef4444")
          ),
          fontWeight = "bold"
        )
    })
    
    # ================= HEATMAP =================
    output$heatmap_program <- renderPlot({
      df <- risk_by_program()
      
      ggplot(df, aes(program, 1, fill = risk_percent)) +
        geom_tile(color = "white") +
        geom_text(aes(label = paste0(risk_percent, "%")), size = 5) +
        scale_fill_gradient(low = "#10b981", high = "#ef4444") +
        theme_minimal(base_size = 14) +
        theme(
          axis.title = element_blank(),
          axis.text.y = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1)
        )
    })
    
    # ================= TREND OVERALL =================
    output$trend_overall <- renderPlot({
      df <- raw_data()
      req(nrow(df) > 0)
      
      df %>%
        mutate(year = format(created_at, "%Y")) %>%
        group_by(year, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(year) %>%
        mutate(percent = n / sum(n)) %>%
        ggplot(aes(year, percent, color = risk_status, group = risk_status)) +
        geom_line(size = 1.5) +
        geom_point(size = 3) +
        scale_y_continuous(labels = percent) +
        scale_color_manual(values = c(
          "at-risk" = "#ef4444",
          "likely_pass" = "#10b981"
        )) +
        theme_minimal(base_size = 15)
    })
    
    # ================= TREND PER PROGRAM =================
    output$trend_program <- renderPlot({
      df <- raw_data()
      req(nrow(df) > 0)
      
      df %>%
        mutate(year = format(created_at, "%Y")) %>%
        group_by(program, year, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(program, year) %>%
        mutate(percent = n / sum(n)) %>%
        filter(risk_status == "at-risk") %>%
        ggplot(aes(year, percent, color = program, group = program)) +
        geom_line() +
        geom_point() +
        scale_y_continuous(labels = percent) +
        theme_minimal(base_size = 14) +
        theme(legend.position = "bottom")
    })
    
    # ================= TABLES =================
    cols <- c("student_id","program","gender","age_cat",
              "income_cat","shs_cat","admission_cat",
              "semester_cat","risk_status","created_at")
    
    output$tbl_pass <- renderDT({
      datatable(raw_data() %>% filter(risk_status=="likely_pass") %>% select(all_of(cols)))
    })
    
    output$tbl_fail <- renderDT({
      datatable(raw_data() %>% filter(risk_status=="at-risk") %>% select(all_of(cols)))
    })
    
    # ================= PDF EXPORT =================
    make_pdf <- function(df, title, file) {
      pdf(file, width=11, height=8.5)
      grid.arrange(
        textGrob(title, gp=gpar(fontsize=16, fontface="bold")),
        tableGrob(df),
        heights=c(1,10)
      )
      dev.off()
    }
    
    
    output$download_pass_csv <- downloadHandler(
      filename = function() paste0("student_data_likely_pass_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          raw_data() %>% filter(risk_status == "likely_pass") %>% select(all_of(cols)),
          file, row.names = FALSE
        )
      },
      contentType = "text/csv"
    )
    
    output$download_fail_csv <- downloadHandler(
      filename = function() paste0("student_data_atrisk_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          raw_data() %>% filter(risk_status == "at-risk") %>% select(all_of(cols)),
          file, row.names = FALSE
        )
      },
      contentType = "text/csv"
    )
    
    
  })
}

