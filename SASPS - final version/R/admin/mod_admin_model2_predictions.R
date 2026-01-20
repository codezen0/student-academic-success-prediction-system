# ====================================================================
# Model 2 Dashboard (WITH GWA Students) — CATEGORICAL VERSION
# Visually aligned with Model 1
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

mod_admin_model2_predictions_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Continuing Students – Model 2 Predictions (WITH GWA)"),
    
    actionButton(ns("refresh_btn"), "Refresh Data"),
    br(), br(),
    
    # ====================== KPI CARDS ======================
    div(class = "analytics-row",
        
        div(class = "analytic-card",
            h4("Total Students"),
            tags$span(class = "card-value value-blue",
                      textOutput(ns("m2_total")))
        ),
        
        div(class = "analytic-card",
            h4("Fail"),
            tags$span(class = "card-value value-red",
                      textOutput(ns("m2_fail")))
        ),
        
        div(class = "analytic-card",
            h4("Pass"),
            tags$span(class = "card-value value-green",
                      textOutput(ns("m2_pass")))
        )
    ),
    
    br(),
    
    # ====================== BASIC CHARTS ===========================
    div(class = "charts-row",
        
        div(class = "chart-card",
            h4("Risk Status Distribution (Pie Chart)"),
            plotOutput(ns("m2_chart_overall"), height = "260px")
        ),
        
        div(class = "chart-card",
            h4("Program Distribution"),
            plotOutput(ns("m2_chart_program"), height = "260px")
        ),
        
        div(class = "chart-card",
            h4("Year Level Distribution"),
            plotOutput(ns("m2_chart_yearlevel"), height = "260px")
        ),
        
        div(class = "chart-card",
            h4("Semester Trend"),
            plotOutput(ns("m2_chart_semester"), height = "260px")
        )
    ),
    
    br(), hr(), br(),
    
    h2("Advanced Analytics (Scroll to View)"),
    
    div(
      style = "
    max-height: 900px;
    overflow-y: auto;
    padding-right: 10px;
  ",
      
      # 1
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("PASS vs FAIL per Academic Year"),
          div(
            id = ns("open_modal_year"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_year")
            ),
            plotOutput(ns("aa_pass_fail_year"), height = "420px")
          )
      ),
      
      # 2
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("PASS Students per Year by Program"),
          div(
            id = ns("open_modal_pass_year_program"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_pass_year_program")
            ),
            plotOutput(ns("aa_pass_year_program"), height = "420px")
          )
      ),
      
      # 3
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("FAIL Students per Year by Program"),
          div(
            id = ns("open_modal_fail_year_program"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_fail_year_program")
            ),
            plotOutput(ns("aa_fail_year_program"), height = "420px")
          )
      ),
      
      # 4
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("PASS & FAIL Students per Semester"),
          div(
            id = ns("open_modal_semester_combined"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_semester_combined")
            ),
            plotOutput(ns("aa_semester_combined"), height = "420px")
          )
      ),
      
      # 5
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("PASS Students per Semester by Program"),
          div(
            id = ns("open_modal_pass_semester_program"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_pass_semester_program")
            ),
            plotOutput(ns("aa_pass_semester_program"), height = "420px")
          )
      ),
      
      # 6
      div(class = "chart-card",
          style = "margin-bottom:30px;",
          h4("PASS vs FAIL per Program"),
          div(
            id = ns("open_modal_pass_fail_program"),
            style="cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random());",
              ns("open_modal_pass_fail_program")
            ),
            plotOutput(ns("aa_pass_fail_program"), height = "420px")
          )
      )
    ),
    
    # Hidden enlarged plot outputs for modal
    div(style="display:none;",
        plotOutput(ns("big_aa_pass_fail_year")),
        plotOutput(ns("big_aa_pass_year_program")),
        plotOutput(ns("big_aa_fail_year_program")),
        plotOutput(ns("big_aa_semester_combined")),
        plotOutput(ns("big_aa_pass_semester_program")),
        plotOutput(ns("big_aa_pass_fail_program"))
    ),
    
    
    br(), hr(), br(),
    
    # ====================== TABLES ================================
    div(class = "table-wrapper",
        h3("Predicted List of PASS Students"),
        div(style = "text-align:right; margin-bottom:10px;",
            downloadButton(ns("download_m2_pass_pdf"), "Download PASS List (PDF)")
        ),
        DTOutput(ns("m2_tbl_pass"))
    ),
    
    br(),
    
    div(class = "table-wrapper",
        h3("Predicted List of FAIL Students"),
        div(style = "text-align:right; margin-bottom:10px;",
            downloadButton(ns("download_m2_fail_pdf"), "Download FAIL List (PDF)")
        ),
        DTOutput(ns("m2_tbl_fail"))
    )
  )
}


# ====================================================================
# SERVER — Model 2 (WITH GWA) — CATEGORICAL VIEW
# ====================================================================

# ====================================================================
# SERVER — Model 2 (WITH GWA) — CATEGORICAL VERSION (FULLY FIXED PDF)
# ====================================================================
mod_admin_model2_predictions_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    library(dplyr)
    library(ggplot2)
    library(grid)
    library(gridExtra)
    
    # ============================================================
    # REFRESH BUTTON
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
    # LOAD DATA WITH academic_year
    # ============================================================
    raw_data <- reactive({
      refresh_trigger()  # triggers refresh when button clicked
      
      # Fetch Model 2 predictions
      sql <- "
SELECT
  h.student_id,
  s.program,
  s.gender,
  sc.age             AS age_cat,

  h.academic_year,
  h.semester,

  sc.year_level      AS yearlevel_cat,
  sc.gwa             AS gwa_cat,

  h.predicted_risk   AS risk_status
FROM student_history h
LEFT JOIN students s
  ON h.student_id = s.student_id
LEFT JOIN students_cat sc
  ON h.student_id = sc.student_id
WHERE h.model_type = 'model2'
"
      
      
      df <- dbGetQuery(db_pool, sql)
      if (nrow(df) == 0) return(df)
      
      # ================================
      # Normalize risk labels
      # ================================
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status %in% c("pass","likely_pass")] <- "pass"
      df$risk_status[df$risk_status %in% c("fail","at-risk","at_risk")] <- "fail"
      df$risk_status <- factor(df$risk_status, levels = c("pass","fail"))
      
      # ================================
      # Clean year level labels
      # ================================
      df$yearlevel_cat <- case_when(
        df$yearlevel_cat %in% c("1","1st") ~ "1st Year",
        df$yearlevel_cat %in% c("2","2nd") ~ "2nd Year",
        df$yearlevel_cat %in% c("3","3rd") ~ "3rd Year",
        df$yearlevel_cat %in% c("4","4th") ~ "4th Year",
        TRUE ~ as.character(df$yearlevel_cat)
      )
      df$yearlevel_cat <- factor(df$yearlevel_cat,
                                 levels = c("1st Year","2nd Year","3rd Year","4th Year"))
      
      # ================================
      # Clean semester labels
      # ================================
      df$semester_cat <- case_when(
        df$semester == 1 ~ "1st",
        df$semester == 2 ~ "2nd",
        TRUE ~ NA_character_
      )
      
      df$semester_cat <- factor(df$semester_cat, levels = c("1st","2nd"))
      
      
     
      
      # ================================
      # Ensure academic_year exists
      # ================================
      if(!"academic_year" %in% colnames(df)) {
        # fallback: create academic_year from created_at
        df$academic_year <- paste0(lubridate::year(df$created_at), "-", lubridate::year(df$created_at)+1)
      }
      
      # ================================
      # Return cleaned data
      # ================================
      df
    })
    
    latest_predictions <- reactive({
      df <- raw_data()
      if (is.null(df) || nrow(df) == 0) return(df)
      
      df %>%
        mutate(
          academic_year_num = as.integer(academic_year),
          semester_num = as.integer(semester)
        ) %>%
        arrange(student_id, academic_year_num, semester_num) %>%
        group_by(student_id) %>%
        slice_tail(n = 1) %>%
        ungroup()
    })
    
    
    # ============================================================
    # KPI CARDS
    # ============================================================
    output$m2_total <- renderText({
      df <- latest_predictions()
      if (is.null(df) || nrow(df) == 0) return("0")
      n_distinct(df$student_id)
    })
    
    output$m2_pass <- renderText({
      df <- latest_predictions()
      if (is.null(df) || nrow(df) == 0) return("0")
      sum(df$risk_status == "pass", na.rm = TRUE)
    })
    
    output$m2_fail <- renderText({
      df <- latest_predictions()
      if (is.null(df) || nrow(df) == 0) return("0")
      sum(df$risk_status == "fail", na.rm = TRUE)
    })
    
    
    
    # ============================================================
    # HELPER PLOT WHEN EMPTY
    # ============================================================
    no_data_plot <- function() { plot.new(); text(.5,.5,"No data available",cex=1.2) }
    
   
    
    
    
    # ============================================================
    # BASIC DASHBOARD CHARTS
    # ============================================================
    
    output$m2_chart_overall <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      tbl <- table(df$risk_status)
      pie(tbl,
          col=c("fail"="#ef4444","pass"="#10b981")[names(tbl)],
          labels=paste(names(tbl),":",tbl))
    })
    
    output$m2_chart_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      ggplot(df, aes(program, fill = program)) +
        geom_bar() +
        scale_fill_manual(values = program_colors) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle=45,hjust=1),
              legend.position="none")
    })
    
    output$m2_chart_yearlevel <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      ggplot(df, aes(yearlevel_cat)) +
        geom_bar(fill="#2563eb") +
        theme_minimal(base_size = 13)
    })
    
    output$m2_chart_semester <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(academic_year, semester_cat) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(df2, aes(academic_year, n, color = semester_cat, group = semester_cat)) +
        geom_line(size = 1.2) +
        geom_point(size = 3)
      
    })
    
    # ============================================================
    # ADVANCED ANALYTICS (Python-style)
    # ============================================================
    
    # --- 1. PASS vs FAIL per Academic Year -----------------------
    output$aa_pass_fail_year <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(academic_year, risk_status) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(
        df2,
        aes(
          x = factor(academic_year),   # ✅ FIX HERE
          y = n,
          fill = risk_status
        )
      ) +
        geom_col(position = "dodge", width = 0.7) +
        scale_fill_manual(values = c("fail" = "#ef4444", "pass" = "#22c55e")) +
        labs(
          x = "Academic Year",
          y = "Number of Students",
          fill = "Risk Status"
        ) +
        theme_minimal(base_size = 13)
    })
    
    
    
    # --- 2. PASS Students per Year by Program (Trend) ---------------------
    output$aa_pass_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        filter(risk_status == "pass") %>%
        group_by(academic_year, program) %>%
        summarise(n = n(), .groups = "drop")
      
      if (nrow(df2) == 0) return(no_data_plot())
      
      unique_programs <- sort(unique(df2$program))
      program_colors_dynamic <- setNames(
        RColorBrewer::brewer.pal(n = length(unique_programs), name = "Set3"),
        unique_programs
      )
      
      ggplot(
        df2,
        aes(
          x = factor(academic_year),   # ✅ FIX HERE
          y = n,
          color = program,
          group = program
        )
      ) +
        geom_line(size = 1) +
        geom_point(size = 2) +
        scale_color_manual(values = program_colors_dynamic) +
        theme_minimal(base_size = 13) +
        labs(
          x = "Academic Year",
          y = "Number of PASS Students",
          color = "Program",
          title = "PASS Students Trend per Program"
        ) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "right"
        )
    })
    
    
    
    # --- 3. FAIL Students per Year by Program ---------------------
    output$aa_fail_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        filter(risk_status == "fail") %>%
        group_by(academic_year, program) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(
        df2,
        aes(
          x = factor(academic_year),   # ✅ FIX HERE
          y = n,
          fill = program
        )
      ) +
        geom_col(position = "dodge", width = 0.7) +
        scale_fill_manual(values = program_colors) +
        theme_minimal(base_size = 13) +
        labs(
          x = "Academic Year",
          y = "Number of FAIL Students",
          fill = "Program"
        )
    })
    
    
    # --- 4. PASS Students per Semester ----------------------------
    # Render the plot
    # --- 4. PASS & FAIL Students per Semester (SMALL CARD) ----------
    output$aa_semester_combined <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(semester_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(df2, aes(semester_cat, n, fill = risk_status)) +
        geom_bar(stat = "identity", position = "dodge") +
        scale_fill_manual(values = c("pass" = "green", "fail" = "red")) +
        scale_y_continuous(
          limits = c(0, 500),
          breaks = seq(0, 1000, 200)
        ) +
        theme_minimal(base_size = 13) +
        labs(
          x = "Semester",
          y = "Number of Students",
          fill = "Risk Status"
        )
    })
    
    
    
    
    
    # --- 6. PASS Students per Semester by Program -----------------
    output$aa_pass_semester_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        filter(risk_status=="pass") %>%
        group_by(semester_cat, program) %>%
        summarise(n=n(), .groups="drop")
      
      ggplot(df2, aes(semester_cat, n, fill=program)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=program_colors) +
        theme_minimal(base_size=13) +
        labs(x="Semester", y="Number of PASS Students")
    })
    
    # --- 7. PASS vs FAIL per Program ------------------------------
    output$aa_pass_fail_program <- renderPlot({
      df <- raw_data()
      if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(program, risk_status) %>%
        summarise(n=n(), .groups="drop")
      
      ggplot(df2, aes(program, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("fail"="red","pass"="green")) +
        theme_minimal(base_size=13) +
        theme(axis.text.x = element_text(angle=45,hjust=1)) +
        labs(x="Program", y="Number of Students")
    })
    
    # ============================================================
    # TABLES
    # ============================================================
    select_cols <- c(
      "student_id","program","gender","age_cat",
      "academic_year","yearlevel_cat","semester_cat",
      "gwa_cat","risk_status"
    )
    
    output$m2_tbl_pass <- renderDT({
      df <- raw_data()
      df <- df[df$risk_status == "pass", ]
      
      if (nrow(df) == 0) {
        return(datatable(data.frame(Message = "No PASS records")))
      }
      
      datatable(
        df[select_cols],
        filter = "top",   # ✅ ENABLE COLUMN FILTERS
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          autoWidth = TRUE
        )
      )
    })
    
    
    output$m2_tbl_fail <- renderDT({
      df <- raw_data()
      df <- df[df$risk_status == "fail", ]
      
      if (nrow(df) == 0) {
        return(datatable(data.frame(Message = "No FAIL records")))
      }
      
      datatable(
        df[select_cols],
        filter = "top",   # ✅ ENABLE COLUMN FILTERS
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          autoWidth = TRUE
        )
      )
    })
    
    
    # ============================================================
    # PDF EXPORT (simple layout)
    # ============================================================
    make_pdf_simple <- function(df, title_text, file) {
      
      df <- df %>% mutate(across(everything(), ~ as.character(replace_na(as.character(.), ""))))
      rownames(df) <- NULL
      
      title <- textGrob(title_text, gp=gpar(fontsize=16, fontface="bold"))
      
      tbl <- tableGrob(
        df,
        rows = NULL,
        theme = ttheme_minimal(
          core    = list(fg_params = list(cex = 0.65)),
          colhead = list(fg_params = list(fontface = "bold", cex = 0.75))
        )
      )
      
      pdf(file, width=11, height=8.5)
      grid.newpage()
      grid.arrange(title, tbl, heights=c(1,20))
      dev.off()
    }
    
    output$download_m2_pass_pdf <- downloadHandler(
      filename = function() paste0("model2_pass_", Sys.Date(), ".pdf"),
      content = function(file) {
        df <- raw_data()
        df <- df[df$risk_status=="pass", select_cols]
        if (nrow(df)==0) {
          pdf(file); plot.new(); text(.5,.5,"No PASS students"); dev.off(); return()
        }
        make_pdf_simple(df, "PASS STUDENTS — Model 2 (WITH GWA)", file)
      }
    )
    
    output$download_m2_fail_pdf <- downloadHandler(
      filename = function() paste0("model2_fail_", Sys.Date(), ".pdf"),
      content = function(file) {
        df <- raw_data()
        df <- df[df$risk_status=="fail", select_cols]
        if (nrow(df)==0) {
          pdf(file); plot.new(); text(.5,.5,"No FAIL students"); dev.off(); return()
        }
        make_pdf_simple(df, "FAIL STUDENTS — Model 2 (WITH GWA)", file)
      }
    )
    
    show_big_plot_modal <- function(title, plot_id) {
      showModal(
        modalDialog(
          title = title,
          size = "l",
          easyClose = TRUE,
          plotOutput(plot_id, height = "600px"),
          footer = modalButton("Close")
        )
      )
    }
    
    
    # ============================================================
    # BIG PLOTS (FULL SIZE — MODEL 2, FIXED LIKE MODEL 1)
    # ============================================================
    
    output$big_aa_pass_fail_year <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(academic_year, risk_status) %>%
        summarise(n = n(), .groups="drop")
      
      ggplot(df2, aes(academic_year, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("fail"="red","pass"="green")) +
        theme_minimal(base_size = 18)
    })
    
    output$big_aa_pass_year_program <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      # Filter only PASS students (fixed)
      df2 <- df %>%
        filter(risk_status == "pass") %>%
        group_by(academic_year, program) %>%
        summarise(n = n(), .groups = "drop")
      
      if (nrow(df2) == 0) return(no_data_plot())
      
      # Dynamically assign colors for all programs in the data
      unique_programs <- sort(unique(df2$program))
      program_colors_dynamic <- setNames(
        RColorBrewer::brewer.pal(n = length(unique_programs), name = "Set3"),
        unique_programs
      )
      
      # Plot trend line chart
      ggplot(df2, aes(x = academic_year, y = n, color = program, group = program)) +
        geom_line(size = 1) +
        geom_point(size = 2) +
        scale_color_manual(values = program_colors_dynamic) +
        theme_minimal(base_size = 13) +
        labs(
          x = "Academic Year",
          y = "Number of PASS Students",
          color = "Program",
          title = "PASS Students Trend per Program"
        ) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "right"
        )
    })
    
    output$big_aa_fail_year_program <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        filter(risk_status=="fail") %>%
        group_by(academic_year, program) %>%
        summarise(n=n(), .groups="drop")
      
      ggplot(df2, aes(academic_year, n, fill=program)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values = program_colors) +
        theme_minimal(base_size = 18)
    })
    
    # Combined PASS & FAIL per Semester (big modal)
    output$big_aa_semester_combined <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(semester_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop")
      
      ggplot(df2, aes(semester_cat, n, fill = risk_status)) +
        geom_bar(stat = "identity", position = "dodge") +
        scale_fill_manual(values = c("pass" = "green", "fail" = "red")) +
        scale_y_continuous(
          limits = c(0, 500),
          breaks = seq(0, 1000, 200)
        ) +
        theme_minimal(base_size = 13) +
        labs(
          x = "Semester",
          y = "Number of Students",
          fill = "Risk Status"
        )
    })
    
    
    
    output$big_aa_pass_semester_program <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        filter(risk_status=="pass") %>%
        group_by(semester_cat, program) %>%
        summarise(n=n(), .groups="drop")
      
      ggplot(df2, aes(semester_cat, n, fill=program)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values = program_colors) +
        theme_minimal(base_size = 18)
    })
    
    output$big_aa_pass_fail_program <- renderPlot({
      df <- raw_data(); if (nrow(df)==0) return(no_data_plot())
      
      df2 <- df %>%
        group_by(program, risk_status) %>%
        summarise(n=n(), .groups="drop")
      
      ggplot(df2, aes(program, n, fill=risk_status)) +
        geom_bar(stat="identity", position="dodge") +
        scale_fill_manual(values=c("fail"="red","pass"="green")) +
        theme_minimal(base_size = 18) +
        theme(axis.text.x = element_text(angle=45, hjust=1))
    })
    
    
    observeEvent(input$open_modal_year, {
      show_big_plot_modal("PASS vs FAIL per Academic Year", ns("big_aa_pass_fail_year"))
    })
    
    observeEvent(input$open_modal_pass_year_program, {
      show_big_plot_modal("PASS Students per Year by Program", ns("big_aa_pass_year_program"))
    })
    
    observeEvent(input$open_modal_fail_year_program, {
      show_big_plot_modal("FAIL Students per Year by Program", ns("big_aa_fail_year_program"))
    })
    
    observeEvent(input$open_modal_semester_combined, {
      show_big_plot_modal("PASS & FAIL Students per Semester", ns("big_aa_semester_combined"))
    })
    
    observeEvent(input$open_modal_pass_semester_program, {
      show_big_plot_modal("PASS Students per Semester by Program", ns("big_aa_pass_semester_program"))
    })
    
    observeEvent(input$open_modal_pass_fail_program, {
      show_big_plot_modal("PASS vs FAIL per Program", ns("big_aa_pass_fail_program"))
    })
    
    
    
  })
}




