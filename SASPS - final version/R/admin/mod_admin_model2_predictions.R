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
    div(
      class = "page-header",
      h2("Continuing Students – Model 2 Analytics (WITH GWA)"),
      div(
        class = "header-actions",
        actionButton(ns("refresh_btn"), "Refresh Data", icon = icon("sync"), class = "btn-secondary"),
        selectInput(ns("filter_academic_year"), NULL, choices = "All", selected = "All", width = "200px")
      )
    ),
    p("Students tracked from 1st to 3rd year. Year level derives from history snapshots.", class = "text-muted"),

    # ================= KPI =================
    div(
      class = "analytics-row",
      valueBoxOutput(ns("kpi_total"), width = 12),
      valueBoxOutput(ns("kpi_fail"), width = 12),
      valueBoxOutput(ns("kpi_risk_rate"), width = 12)
    ),
    hr(),

    # ================= RISK RANKING =================
    div(
      class = "table-wrapper",
      h3("Programs Most At-Risk"),
      DTOutput(ns("tbl_risk_programs"))
    ),

    # ================= HEATMAP & NEW ANALYTICS =================
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Program Risk Heatmap"),
        plotOutput(ns("heatmap_program"), height = "400px")
      ),
      div(
        class = "table-wrapper",
        h3("Risk by GWA Category"),
        plotOutput(ns("plot_risk_gwa"), height = "400px")
      )
    ),
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Risk by Gender Distribution"),
        plotOutput(ns("plot_risk_gender"), height = "350px")
      ),
      div(
        class = "table-wrapper",
        h3("Risk by Year Level"),
        plotOutput(ns("plot_risk_year"), height = "350px")
      )
    ),
    hr(),

    # ================= TABLES =================
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("Predicted PASS Students"),
        div(
          style = "display: flex; gap: 10px;",
          downloadButton(ns("download_m2_pass_csv"), "Download PASS (CSV)", class = "btn-sm"),
          actionButton(ns("view_pass_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-info")
        )
      )
    ),
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("Predicted FAIL Students"),
        div(
          style = "display: flex; gap: 10px;",
          downloadButton(ns("download_m2_fail_csv"), "Download FAIL (CSV)", class = "btn-sm"),
          actionButton(ns("view_fail_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-danger")
        )
      )
    )
  )
}


# ====================================================================
# SERVER — Model 2 (WITH GWA) — CATEGORICAL VERSION (FULLY FIXED PDF)
# ====================================================================
mod_admin_model2_predictions_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    library(dplyr)
    library(ggplot2)
    library(DT)
    library(grid)
    library(gridExtra)
    library(scales)

    ns <- session$ns

    # ================= REFRESH =================
    refresh_trigger <- reactiveVal(0)
    observeEvent(input$refresh_btn, {
      refresh_trigger(refresh_trigger() + 1)
    })

    # ================= PROGRAM COLORS =================
    program_colors <- c(
      "BSED" = "#1f77b4", "BIT" = "#ff7f0e", "BTLED" = "#2ca02c", "BSCE" = "#d62728",
      "BSCOME" = "#9467bd", "BSCRIM" = "#8c564b", "BSEE" = "#e377c2", "BSME" = "#7f7f7f",
      "BSFT" = "#bcbd22", "BSHM" = "#17becf", "BSTM" = "#6366f1", "BSIT" = "#f97316"
    )

    # ================= LOAD DATA =================
    # Year level is computed from first academic year in history: 1st, 2nd, 3rd (capped); auto-updates each school year.
    raw_data <- reactive({
      refresh_trigger()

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
        LEFT JOIN students s ON h.student_id = s.student_id
        WHERE h.model_type = 'model2'
      "

      df <- dbGetQuery(db_pool, sql)
      if (nrow(df) == 0) {
        return(df)
      }

      # GWA Category (Lower is better)
      df$gwa_cat <- case_when(
        df$gwa_numeric <= 1.5 ~ "Excellent",
        df$gwa_numeric <= 2.25 ~ "Average",
        is.na(df$gwa_numeric) ~ "Unknown",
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

      # Risk normalization
      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status %in% c("pass", "likely_pass")] <- "pass"
      df$risk_status[df$risk_status %in% c("fail", "at-risk", "at_risk")] <- "fail"

      # Semester label
      df$semester_cat <- ifelse(df$semester == 1, "1st", "2nd")

      # Capitalize Categories for display
      df$study_load <- gsub("_", " ", tools::toTitleCase(as.character(df$study_load)))
      df$is_irregular <- tools::toTitleCase(as.character(df$is_irregular))
      df$scholarship_status <- gsub("_", "-", tools::toTitleCase(as.character(df$scholarship_status)))

      df
    })

    # Populate academic year filter and apply filter
    observe({
      df <- raw_data()
      if (nrow(df) == 0) {
        return()
      }
      yrs <- sort(unique(as.character(df$academic_year)))
      cur <- isolate(input$filter_academic_year)
      updateSelectInput(session, "filter_academic_year", choices = c("All", yrs), selected = if (is.null(cur) || !cur %in% c("All", yrs)) "All" else cur)
    })

    # Filtered data by academic year (for display)
    filtered_data <- reactive({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(df)
      }
      if (is.null(input$filter_academic_year) || input$filter_academic_year == "All") {
        return(df)
      }
      df %>% filter(as.character(academic_year) == input$filter_academic_year)
    })

    latest_academic_year <- reactive({
      df <- raw_data()
      if (nrow(df) == 0) {
        return("unknown")
      }

      # If academic_year is like "2022-2023"
      yr <- as.character(df$academic_year)
      yr <- yr[!is.na(yr)]

      if (length(yr) == 0) {
        return("unknown")
      }

      substr(max(yr), 1, 4) # takes "2022" from "2022-2023"
    })


    # ================= KPI =================

    output$kpi_total <- renderValueBox({
      valueBox(
        value = n_distinct(filtered_data()$student_id),
        subtitle = "Total Students",
        color = "blue"
      )
    })

    output$kpi_fail <- renderValueBox({
      df <- filtered_data()
      n_fail_students <- df %>%
        filter(risk_status == "fail") %>%
        pull(student_id) %>%
        n_distinct()
      valueBox(
        value = n_fail_students,
        subtitle = "FAIL Students",
        color = "red"
      )
    })

    output$kpi_risk_rate <- renderValueBox({
      df <- filtered_data()
      n_total <- n_distinct(df$student_id)
      n_fail <- df %>%
        filter(risk_status == "fail") %>%
        pull(student_id) %>%
        n_distinct()
      rate <- if (n_total > 0) (n_fail / n_total) * 100 else 0
      col <- if (rate > 40) "red" else "green"

      valueBox(
        value = paste0(round(rate, 1), "%"),
        subtitle = "Institutional Risk Rate",
        color = col
      )
    })

    no_data_plot <- function() {
      plot.new()
      text(.5, .5, "No data available", cex = 1.2)
    }

    # ================= RISK BY PROGRAM =================
    risk_by_program <- reactive({
      df <- filtered_data()
      req(nrow(df) > 0)

      df %>%
        group_by(program) %>%
        summarise(
          total = n(),
          fail = sum(risk_status == "fail"),
          fail_percent = round(fail / total * 100, 1),
          .groups = "drop"
        ) %>%
        arrange(desc(fail_percent))
    })

    output$tbl_risk_programs <- renderDT({
      datatable(
        risk_by_program(),
        class = "display compact cell-border",
        options = list(pageLength = 10, autoWidth = TRUE, columnDefs = list(list(className = "dt-center", targets = "_all")))
      ) %>%
        formatStyle(
          "fail_percent",
          backgroundColor = styleInterval(
            c(20, 40),
            c("#10b981", "#facc15", "#ef4444")
          ),
          fontWeight = "bold"
        )
    })

    # ================= HEATMAP (FIXED) =================
    output$heatmap_program <- renderPlot({
      df <- risk_by_program()

      ggplot(df, aes(reorder(program, fail_percent), fail_percent, fill = fail_percent)) +
        geom_col(width = 0.7) +
        coord_flip() +
        geom_text(aes(label = paste0(fail_percent, "%")), hjust = -0.1, size = 5, fontface = "bold") +
        scale_fill_gradient2(low = "#10b981", mid = "#facc15", high = "#ef4444", midpoint = 35) +
        labs(x = "Program", y = "Fail Risk (%)") +
        theme_minimal(base_size = 14) +
        theme(
          panel.grid.minor = element_blank(),
          axis.title = element_text(face = "bold")
        )
    })

    # ================= RISK BY GWA CATEGORY =================
    output$plot_risk_gwa <- renderPlot({
      df <- filtered_data()
      req(nrow(df) > 0)

      df %>%
        group_by(gwa_cat, risk_status) %>%
        summarise(count = n(), .groups = "drop") %>%
        group_by(gwa_cat) %>%
        mutate(total = sum(count), percent = count / total * 100) %>%
        ggplot(aes(x = factor(gwa_cat, levels = c("excellent", "average", "poor")), y = percent, fill = risk_status)) +
        geom_bar(stat = "identity", position = "stack") +
        geom_text(aes(label = paste0(round(percent, 0), "%")), position = position_stack(vjust = 0.5), size = 5, color = "white", fontface = "bold") +
        scale_fill_manual(values = c("pass" = "#10b981", "fail" = "#ef4444")) +
        labs(x = "GWA Category", y = "Distribution (%)", fill = "Risk Status") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"), legend.position = "bottom")
    })

    # ================= RISK BY GENDER =================
    output$plot_risk_gender <- renderPlot({
      df <- filtered_data()
      req(nrow(df) > 0)

      df %>%
        group_by(gender) %>%
        summarise(
          total = n(),
          fail = sum(risk_status == "fail"),
          fail_percent = fail / total * 100,
          .groups = "drop"
        ) %>%
        ggplot(aes(gender, fail_percent, fill = gender)) +
        geom_col(width = 0.6) +
        geom_text(aes(label = paste0(round(fail_percent, 1), "%")), vjust = -0.5, size = 5, fontface = "bold") +
        scale_fill_manual(values = c("Male" = "#3b82f6", "Female" = "#f472b6")) +
        labs(x = "Gender", y = "Risk Rate (%)") +
        ylim(0, max(100, 0)) +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"), legend.position = "none")
    })

    # ================= RISK BY YEAR LEVEL =================
    output$plot_risk_year <- renderPlot({
      df <- filtered_data()
      req(nrow(df) > 0)

      df %>%
        group_by(yearlevel_cat) %>%
        summarise(
          total = n(),
          fail = sum(risk_status == "fail"),
          fail_percent = fail / total * 100,
          .groups = "drop"
        ) %>%
        ggplot(aes(x = factor(yearlevel_cat, levels = c("1st", "2nd", "3rd")), y = fail_percent, fill = yearlevel_cat)) +
        geom_col(width = 0.6) +
        geom_text(aes(label = paste0(round(fail_percent, 1), "%")), vjust = -0.5, size = 5, fontface = "bold") +
        scale_fill_brewer(palette = "Blues") +
        labs(x = "Year Level", y = "Risk Rate (%)") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"), legend.position = "none")
    })

    # ================= ORIGINAL CHARTS (UNCHANGED LOGIC) =================
    output$aa_pass_fail_year <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      df %>%
        group_by(academic_year, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        ggplot(aes(academic_year, n, fill = risk_status)) +
        geom_col(position = "dodge") +
        scale_fill_manual(values = c("fail" = "red", "pass" = "green")) +
        theme_minimal()
    })

    output$aa_pass_year_program <- renderPlot({
      df <- raw_data() %>% filter(risk_status == "pass")
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      ggplot(df, aes(academic_year, ..count.., group = program, color = program)) +
        geom_freqpoly(stat = "count") +
        theme_minimal()
    })

    output$aa_fail_year_program <- renderPlot({
      df <- raw_data() %>% filter(risk_status == "fail")
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      ggplot(df, aes(academic_year, fill = program)) +
        geom_bar(position = "dodge") +
        scale_fill_manual(values = program_colors) +
        theme_minimal()
    })

    output$aa_semester_combined <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      df %>%
        group_by(semester_cat, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        ggplot(aes(semester_cat, n, fill = risk_status)) +
        geom_bar(stat = "identity", position = "dodge") +
        scale_fill_manual(values = c("pass" = "green", "fail" = "red")) +
        theme_minimal()
    })

    output$aa_pass_semester_program <- renderPlot({
      df <- raw_data() %>% filter(risk_status == "pass")
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      ggplot(df, aes(semester_cat, fill = program)) +
        geom_bar(position = "dodge") +
        scale_fill_manual(values = program_colors) +
        theme_minimal()
    })

    output$aa_pass_fail_program <- renderPlot({
      df <- raw_data()
      if (nrow(df) == 0) {
        return(no_data_plot())
      }

      df %>%
        group_by(program, risk_status) %>%
        summarise(n = n(), .groups = "drop") %>%
        ggplot(aes(program, n, fill = risk_status)) +
        geom_bar(stat = "identity", position = "dodge") +
        scale_fill_manual(values = c("fail" = "red", "pass" = "green")) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })

    # ================= TABLES =================
    cols <- c(
      "student_id", "program", "gender", "age_cat",
      "yearlevel_cat", "semester_cat", "gwa_cat", "attendance_cat",
      "failures_cat", "study_load", "is_irregular", "scholarship_status",
      "academic_year", "risk_status"
    )

    output$m2_tbl_pass <- renderDT({
      datatable(
        filtered_data() %>% filter(risk_status == "pass") %>% select(all_of(cols)),
        class = "display compact cell-border",
        colnames = c(
          "Student ID", "Program", "Gender", "Age Group",
          "Year", "Sem", "GWA", "Attendance",
          "Failures", "Load", "Irregular?", "Scholarship",
          "A.Y.", "Risk Status"
        ),
        options = list(
          scrollX = TRUE,
          autoWidth = FALSE,
          pageLength = 10,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        )
      )
    })

    output$m2_tbl_fail <- renderDT({
      datatable(
        filtered_data() %>% filter(risk_status == "fail") %>% select(all_of(cols)),
        class = "display compact cell-border",
        colnames = c(
          "Student ID", "Program", "Gender", "Age Group",
          "Year", "Sem", "GWA", "Attendance",
          "Failures", "Load", "Irregular?", "Scholarship",
          "A.Y.", "Risk Status"
        ),
        options = list(
          scrollX = TRUE,
          autoWidth = FALSE,
          pageLength = 10,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        )
      )
    })

    # ================= MODAL HANDLERS =================
    observeEvent(input$view_pass_btn, {
      showModal(modalDialog(
        title = tagList(icon("thumbs-up"), "Predicted PASS Students List"),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close View"),
        DTOutput(ns("m2_tbl_pass"))
      ))
    })

    observeEvent(input$view_fail_btn, {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "Predicted FAIL Students List"),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close View"),
        DTOutput(ns("m2_tbl_fail"))
      ))
    })

    # ================= PDF EXPORT =================

    make_pdf_fast <- function(df, title_text, file, rows_per_page = 25) {
      if (nrow(df) == 0) {
        pdf(file)
        plot.new()
        text(.5, .5, "No records")
        dev.off()
        return()
      }

      df <- df %>%
        mutate(across(everything(), ~ as.character(replace_na(as.character(.), ""))))

      total_pages <- ceiling(nrow(df) / rows_per_page)

      pdf(file, width = 11, height = 8.5)

      for (page in seq_len(total_pages)) {
        start <- (page - 1) * rows_per_page + 1
        end <- min(page * rows_per_page, nrow(df))

        df_page <- df[start:end, ]

        grid.newpage()
        grid.arrange(
          textGrob(
            paste0(title_text, " (Page ", page, " of ", total_pages, ")"),
            gp = gpar(fontsize = 14, fontface = "bold")
          ),
          tableGrob(
            df_page,
            rows = NULL,
            theme = ttheme_minimal(
              core = list(fg_params = list(cex = 0.6)),
              colhead = list(fg_params = list(fontface = "bold", cex = 0.7))
            )
          ),
          heights = c(1, 10)
        )
      }

      dev.off()
    }


    cached_pass_pdf <- reactiveVal(NULL)
    cached_fail_pdf <- reactiveVal(NULL)

    observeEvent(input$refresh_btn, {
      df <- isolate(filtered_data())

      tmp_pass <- tempfile(fileext = ".pdf")
      tmp_fail <- tempfile(fileext = ".pdf")

      make_pdf_fast(
        df %>% filter(risk_status == "pass") %>% select(all_of(cols)),
        "PASS STUDENTS — MODEL 2",
        tmp_pass
      )

      make_pdf_fast(
        df %>% filter(risk_status == "fail") %>% select(all_of(cols)),
        "FAIL STUDENTS — MODEL 2",
        tmp_fail
      )

      cached_pass_pdf(tmp_pass)
      cached_fail_pdf(tmp_fail)
    })

    output$download_m2_pass_csv <- downloadHandler(
      filename = function() paste0("student_data_pass_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          filtered_data() %>% filter(risk_status == "pass") %>% select(all_of(cols)),
          file,
          row.names = FALSE
        )
      },
      contentType = "text/csv"
    )

    output$download_m2_fail_csv <- downloadHandler(
      filename = function() paste0("student_data_fail_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          filtered_data() %>% filter(risk_status == "fail") %>% select(all_of(cols)),
          file,
          row.names = FALSE
        )
      },
      contentType = "text/csv"
    )
  })
}
