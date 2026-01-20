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
    h2("Incoming Students – Model 1 Predictions (NO GWA)"),
    
    actionButton(ns("refresh_btn"), "Refresh Data"),
    br(), br(),
    
    # ====================== KPI CARDS ======================
    div(class="analytics-row",
        div(class="analytic-card",
            h4("Total Students"),
            tags$span(class="card-value value-blue",
                      textOutput(ns("stat_total")))
        ),
        div(class="analytic-card",
            h4("At-Risk Students"),
            tags$span(class="card-value value-red",
                      textOutput(ns("stat_atrisk")))
        ),
        div(class="analytic-card",
            h4("Likely Pass"),
            tags$span(class="card-value value-green",
                      textOutput(ns("stat_pass")))
        )
    ),
    
    br(),
    
    # ====================== BASIC CHARTS ===========================
    div(class="charts-row",
        
        div(class="chart-card",
            h4("Risk Status Distribution"),
            plotOutput(ns("chart_overall"), height="260px")
        ),
        
        div(class="chart-card",
            h4("Program Distribution"),
            plotOutput(ns("chart_program"), height="260px")
        )
    ),
    
    br(), hr(), br(),
    
    # ====================== ADVANCED ANALYTICS ======================
    h2("Advanced Analytics (Scroll to View • Click Charts to Enlarge)"),
    
    div(
      style = "
    max-height: 900px;
    overflow-y: auto;
    padding-right: 10px;
  ",
      
      # 1 — PASS vs AT-RISK (Overall)
      div(class="chart-card", style="margin-bottom:30px;",
          h4("PASS vs AT-RISK (Overall)"),
          div(
            id = ns("open_modal_aa_overall"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_overall")
            ),
            plotOutput(ns("aa_overall"), height="420px")
          )
      ),
      
      # 2 — PASS vs AT-RISK per Program
      div(class="chart-card", style="margin-bottom:30px;",
          h4("PASS vs AT-RISK per Program"),
          div(
            id = ns("open_modal_aa_program"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_program")
            ),
            plotOutput(ns("aa_program"), height="420px")
          )
      ),
      
      # 3 — PASS vs AT-RISK per Gender
      div(class="chart-card", style="margin-bottom:30px;",
          h4("PASS vs AT-RISK per Gender"),
          div(
            id = ns("open_modal_aa_gender"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_gender")
            ),
            plotOutput(ns("aa_gender"), height="420px")
          )
      ),
      
      # 4 — PASS vs AT-RISK per SHS Grade
      div(class="chart-card", style="margin-bottom:30px;",
          h4("PASS vs AT-RISK per SHS Grade Category"),
          div(
            id = ns("open_modal_aa_shs"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_shs")
            ),
            plotOutput(ns("aa_shs"), height="420px")
          )
      ),
      
      # 5 — PASS vs AT-RISK per Admission Test
      div(class="chart-card", style="margin-bottom:30px;",
          h4("PASS vs AT-RISK per Admission Test Category"),
          div(
            id = ns("open_modal_aa_admission"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_admission")
            ),
            plotOutput(ns("aa_admission"), height="420px")
          )
      ),
      
      # 6 — PASS vs AT-RISK per Income
      div(class="chart-card", style="margin-bottom:30px;",
          h4("Income Category"),
          div(
            id = ns("open_modal_aa_income"),
            style = "cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_aa_income")
            ),
            plotOutput(ns("aa_income"), height="420px")
          )
      )
    ),
        
    
    br(), hr(), br(),
    
    # ====================== TABLES ================================
    div(class="table-wrapper",
        h3("Predicted List of Likely PASS Students"),
        div(style="text-align:right; margin-bottom:10px;",
            downloadButton(ns("download_pass_pdf"), "Download PASS List (PDF)")
        ),
        DTOutput(ns("tbl_pass"))
    ),
    
    br(),
    
    div(class="table-wrapper",
        h3("Predicted List of AT-RISK Students"),
        div(style="text-align:right; margin-bottom:10px;",
            downloadButton(ns("download_fail_pdf"), "Download AT-RISK List (PDF)")
        ),
        DTOutput(ns("tbl_fail"))
    ),
    
    # Hidden big plot outputs for modal rendering
    div(style = "display:none;",
        plotOutput(ns("aa_overall_big")),
        plotOutput(ns("aa_program_big")),
        plotOutput(ns("aa_gender_big")),
        plotOutput(ns("aa_shs_big")),
        plotOutput(ns("aa_admission_big")),
        plotOutput(ns("aa_income_big")),
        plotOutput(ns("aa_semester_big"))
    )
    
  )
}



# ====================================================================
# SERVER
# ====================================================================
mod_admin_model1_predictions_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    library(dplyr)
    library(ggplot2)
    library(grid)
    library(gridExtra)
    
    # ============================================================
    # REFRESH DATA
    # ============================================================
    refresh_trigger <- reactiveVal(0)
    observeEvent(input$refresh_btn, {
      refresh_trigger(refresh_trigger() + 1)
    })
    
    # ============================================================
    # PROGRAM COLORS
    # ============================================================
    program_colors <- c(
      "BSED"="#1f77b4","BIT"="#ff7f0e","BTLED"="#2ca02c","BSCE"="#d62728",
      "BSCOME"="#9467bd","BSCRIM"="#8c564b","BSEE"="#e377c2","BSME"="#7f7f7f",
      "BSFT"="#bcbd22","BSHM"="#17becf","BSTM"="#6366f1","BSIT"="#f97316"
    )
    
    # ============================================================
    # LOAD DATA
    # ============================================================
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
      if (nrow(df)==0) return(df)
      
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status == "pass"] <- "likely_pass"
      df$risk_status[df$risk_status %in% c("fail","at-risk","at_risk")] <- "at-risk"
      
      df$semester_cat <- as.character(df$semester_cat)
      df$created_at <- as.Date(df$created_at)
      df
    })
    
    # ============================================================
    # KPI CARDS
    # ============================================================
    output$stat_total  <- renderText(nrow(raw_data()))
    output$stat_atrisk <- renderText(sum(raw_data()$risk_status == "at-risk"))
    output$stat_pass   <- renderText(sum(raw_data()$risk_status == "likely_pass"))
    
    no_data_plot <- function() { plot.new(); text(.5,.5,"No data available", cex=1.2) }
    
    # ============================================================
    # BASIC CHARTS
    # ============================================================
    output$chart_overall <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      tbl <- table(df$risk_status)
      colors <- c("at-risk"="#ef4444", "likely_pass"="#10b981")
      pie(tbl, col = colors[names(tbl)], labels = paste(names(tbl),":",tbl))
    })
    
    output$chart_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      ggplot(df, aes(program, fill=program)) +
        geom_bar() +
        scale_fill_manual(values = program_colors) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle=45, hjust=1),
              legend.position = "none")
    })
    
    # ============================================================
    # ADVANCED ANALYTICS (SMALL CHARTS)
    # ============================================================
    
    output$aa_overall <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(risk_status) %>% summarise(n=n())
      ggplot(df2, aes(risk_status, n, fill=risk_status)) +
        geom_bar(stat="identity") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal()
    })
    
    output$aa_program <- renderPlot({
      df <- raw_data(); if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(program, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(program) %>%
        mutate(percent = n / sum(n) * 100)   # percent of program
      
      ggplot(df2, aes(program, percent, fill = risk_status)) +
        geom_bar(stat="identity", position="dodge") +  # side-by-side bars
        scale_y_continuous(labels = scales::percent_format(scale = 1)) +
        scale_fill_manual(values = c("at-risk" = "red", "likely_pass" = "green")) +
        labs(
          x = "Program",
          y = "Percentage of Students",
          title = "PASS vs AT-RISK per Program (Percentage)"
        ) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle=45, hjust=1))
    })
    
    
    output$aa_gender <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(gender, risk_status) %>% summarise(n=n())
      ggplot(df2, aes(gender, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal()
    })
    
    output$aa_shs <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(shs_cat, risk_status) %>% summarise(n=n())
      ggplot(df2, aes(shs_cat, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal()
    })
    
    output$aa_admission <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(admission_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(admission_cat) %>%
        mutate(percent = n / sum(n))
      
      ggplot(df2, aes(admission_cat, percent, fill = risk_status)) +
        geom_bar(stat = "identity", position = "fill") +
        scale_y_continuous(labels = scales::percent) +
        scale_fill_manual(values = c(
          "at-risk" = "#ef4444",
          "likely_pass" = "#10b981"
        )) +
        labs(
          x = "Admission Test Category",
          y = "Percentage of Students",
          title = "PASS vs AT-RISK by Admission Category (Percentage)"
        ) +
        theme_minimal(base_size = 13)
    })
    
    output$aa_income <- renderPlot({
      df <- raw_data(); if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(income_cat) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(df2, aes(x = income_cat, y = n)) +
        geom_bar(stat = "identity", fill = "#2563eb") +
        theme_minimal(base_size = 18) +
        labs(x = "Income Category", y = "Number of Students") +
        theme(legend.position = "none")  # remove legend completely
    })
    
   
    
    # ============================================================
    # TABLES
    # ============================================================
    select_cols <- c(
      "student_id","program","gender","age_cat",
      "income_cat","shs_cat","admission_cat",
      "semester_cat","risk_status","created_at"
    )
    
    output$tbl_pass <- renderDT({
      df <- raw_data() %>% filter(risk_status == "likely_pass")
      if (nrow(df)==0) return(datatable(data.frame(Message="No PASS records")))
      datatable(df[select_cols], options=list(pageLength=10, scrollX=TRUE))
    })
    
    output$tbl_fail <- renderDT({
      df <- raw_data() %>% filter(risk_status == "at-risk")
      if (nrow(df)==0) return(datatable(data.frame(Message="No AT-RISK records")))
      datatable(df[select_cols], options=list(pageLength=10, scrollX=TRUE))
    })
    
    # ============================================================
    # PDF EXPORT (unchanged)
    # ============================================================
    make_pdf_pages <- function(df, title_text, file, rows_per_page = 25) {
      total_pages <- ceiling(nrow(df) / rows_per_page)
      pdf(file, width = 11, height = 8.5, onefile = TRUE)
      for (page in 1:total_pages) {
        start <- (page - 1) * rows_per_page + 1
        end   <- min(page * rows_per_page, nrow(df))
        df_page <- df[start:end, ]
        
        tbl <- tableGrob(df_page, rows=NULL,
                         theme = ttheme_minimal(
                           core=list(fg_params=list(cex=.7)),
                           colhead=list(fg_params=list(fontface="bold", cex=.8))
                         ))
        
        title <- textGrob(
          paste0(title_text, " | Page ", page, " of ", total_pages),
          gp=gpar(fontsize=16, fontface="bold")
        )
        
        grid.newpage()
        grid.arrange(title, tbl, heights=c(1,20))
      }
      dev.off()
    }
    
    output$download_pass_pdf <- downloadHandler(
      filename = function() paste0("model1_pass_", Sys.Date(), ".pdf"),
      content = function(file) {
        df <- raw_data() %>% filter(risk_status=="likely_pass")
        if (nrow(df)==0){ pdf(file); plot.new(); text(.5,.5,"No PASS students"); dev.off(); return() }
        make_pdf_pages(df[select_cols], "PASS STUDENTS — Model 1 (Categorical)", file)
      }
    )
    
    output$download_fail_pdf <- downloadHandler(
      filename = function() paste0("model1_atrisk_", Sys.Date(), ".pdf"),
      content = function(file) {
        df <- raw_data() %>% filter(risk_status=="at-risk")
        if (nrow(df)==0){ pdf(file); plot.new(); text(.5,.5,"No AT-RISK students"); dev.off(); return() }
        make_pdf_pages(df[select_cols], "AT-RISK STUDENTS — Model 1 (Categorical)", file)
      }
    )
    
    # ============================================================
    # MODAL SYSTEM (Fullscreen Analytics)
    # ============================================================
    
    show_plot_modal <- function(title, plot_output_id) {
      showModal(
        modalDialog(
          title = title,
          size = "l",
          easyClose = TRUE,
          plotOutput(plot_output_id, height = "600px"),
          footer = modalButton("Close")
        )
      )
    }
    
    # ============================================================
    # BIG PLOTS (FULL SIZE — FIXED VERSION)
    # ============================================================
    
    output$aa_overall_big <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(risk_status) %>% summarise(n=n())
      ggplot(df2, aes(risk_status, n, fill=risk_status)) +
        geom_bar(stat="identity") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal(base_size=18)
    })
    
    output$aa_program_big <- renderPlot({
      df <- raw_data(); if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(program, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(program) %>%
        mutate(percent = n / sum(n) * 100)   # percent of program
      
      ggplot(df2, aes(program, percent, fill = risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_y_continuous(labels = scales::percent_format(scale = 1)) +
        scale_fill_manual(values = c("at-risk" = "red", "likely_pass" = "green")) +
        labs(
          x = "Program",
          y = "Percentage of Students",
          title = "PASS vs AT-RISK per Program (Percentage)"
        ) +
        theme_minimal(base_size = 18) +
        theme(axis.text.x = element_text(angle=45, hjust=1))
    })
    
    
    output$aa_gender_big <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(gender, risk_status) %>% summarise(n=n())
      ggplot(df2, aes(gender, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal(base_size=18)
    })
    
    output$aa_shs_big <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      df2 <- df %>% group_by(shs_cat, risk_status) %>% summarise(n=n())
      ggplot(df2, aes(shs_cat, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("at-risk"="red","likely_pass"="green")) +
        theme_minimal(base_size=18)
    })
    
    output$aa_admission_big <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(admission_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        group_by(admission_cat) %>%
        mutate(percent = n / sum(n))
      
      ggplot(df2, aes(admission_cat, percent, fill = risk_status)) +
        geom_bar(stat = "identity", position = "fill") +
        scale_y_continuous(labels = scales::percent) +
        scale_fill_manual(values = c(
          "at-risk" = "#ef4444",
          "likely_pass" = "#10b981"
        )) +
        labs(
          x = "Admission Test Category",
          y = "Percentage of Students",
          title = "PASS vs AT-RISK by Admission Category (Percentage)"
        ) +
        theme_minimal(base_size = 13)
    })
    
    output$aa_income_big <- renderPlot({
      df <- raw_data(); if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(income_cat) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(df2, aes(x = income_cat, y = n)) +
        geom_bar(stat = "identity", fill = "#2563eb") +
        theme_minimal(base_size = 18) +
        labs(x = "Income Category", y = "Number of Students") +
        theme(legend.position = "none")  # remove legend completely
    })
    
    
   
    
    # ============================================================
    # CLICK EVENTS
    # ============================================================
    
    observeEvent(input$open_modal_aa_overall, {
      show_plot_modal("PASS vs AT-RISK (Overall)", ns("aa_overall_big"))
    })
    
    observeEvent(input$open_modal_aa_program, {
      show_plot_modal("PASS vs AT-RISK per Program", ns("aa_program_big"))
    })
    
    observeEvent(input$open_modal_aa_gender, {
      show_plot_modal("PASS vs AT-RISK per Gender", ns("aa_gender_big"))
    })
    
    observeEvent(input$open_modal_aa_shs, {
      show_plot_modal("PASS vs AT-RISK per SHS Grade Category", ns("aa_shs_big"))
    })
    
    observeEvent(input$open_modal_aa_admission, {
      show_plot_modal("PASS vs AT-RISK per Admission Category", ns("aa_admission_big"))
    })
    
    observeEvent(input$open_modal_aa_income, {
      show_plot_modal("PASS vs AT-RISK per Income Category", ns("aa_income_big"))
    })
    
    observeEvent(input$open_modal_aa_semester, {
      show_plot_modal("Semester Distribution", ns("aa_semester_big"))
    })
    
  })
}



