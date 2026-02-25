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
    div(
      class = "page-header",
      h2("Incoming Students – Model 1 Analytics (NO GWA)"),
      div(
        class = "header-actions",
        actionButton(ns("refresh_btn"), "Refresh Data", icon = icon("sync"), class = "btn-secondary")
      )
    ),

    # ================= KPI =================
    # Use the grid for valueBoxes
    div(
      class = "analytics-row",
      valueBoxOutput(ns("kpi_total"), width = 12),
      valueBoxOutput(ns("kpi_atrisk"), width = 12),
      valueBoxOutput(ns("kpi_risk_rate"), width = 12)
    ),
    hr(),

    # ================= RISK RANKING =================
    div(
      class = "table-wrapper",
      h3("Programs Most At-Risk"),
      DTOutput(ns("tbl_risk_programs"))
    ),

    # ================= HEATMAP & ENTRY ANALYTICS =================
    div(
      class = "analytics-row",
      div(
        class = "table-wrapper",
        h3("Program Risk Heatmap"),
        plotOutput(ns("heatmap_program"), height = "400px")
      ),
      div(
        class = "table-wrapper",
        h3("Risk by SHS Strand"),
        plotOutput(ns("plot_risk_strand"), height = "400px")
      )
    ),
    div(
      class = "table-wrapper",
      h3("Risk by Family Income Category"),
      plotOutput(ns("plot_risk_income"), height = "400px")
    ),
    hr(),

    # ================= TABLES =================
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("Likely PASS Students"),
        div(
          style = "display: flex; gap: 10px;",
          downloadButton(ns("download_pass_csv"), "Download PASS (CSV)", class = "btn-sm"),
          actionButton(ns("view_pass_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-info")
        )
      )
    ),
    div(
      class = "table-wrapper",
      div(
        style = "display:flex; justify-content: space-between; align-items: center;",
        h3("AT-RISK Students"),
        div(
          style = "display: flex; gap: 10px;",
          downloadButton(ns("download_fail_csv"), "Download AT-RISK (CSV)", class = "btn-sm"),
          actionButton(ns("view_fail_btn"), "VIEW TABLE", icon = icon("table"), class = "btn-sm btn-danger")
        )
      )
    )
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

    ns <- session$ns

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
          sc.shs_strand,
          sc.parent_education,
          sc.commute_distance,
          sc.is_first_gen,
          p.risk_status,
          p.created_at
        FROM predictions p
        LEFT JOIN students s      ON p.student_id = s.student_id
        LEFT JOIN students_cat sc ON p.student_id = sc.student_id
        WHERE p.model_type = 'model1'
      "

      df <- dbGetQuery(db_pool, sql)
      if (nrow(df) == 0) {
        return(df)
      }

      df$risk_status <- tolower(df$risk_status)
      df$risk_status[df$risk_status == "pass"] <- "likely_pass"
      df$risk_status[df$risk_status %in% c("fail", "at-risk", "at_risk")] <- "at-risk"
      df$created_at <- as.Date(df$created_at)

      df
    })

    # ================= KPI =================
    output$kpi_total <- renderValueBox({
      valueBox(nrow(raw_data()), "Total Students", color = "blue")
    })

    output$kpi_atrisk <- renderValueBox({
      valueBox(sum(raw_data()$risk_status == "at-risk"),
        "At-Risk Students",
        color = "red"
      )
    })

    output$kpi_risk_rate <- renderValueBox({
      rate <- mean(raw_data()$risk_status == "at-risk") * 100
      valueBox(paste0(round(rate, 1), "%"), "Institutional Risk Rate",
        color = ifelse(rate > 40, "red", "green")
      )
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
      datatable(
        risk_by_program(),
        class = "display compact cell-border",
        options = list(
          pageLength = 10,
          autoWidth = TRUE,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        )
      ) %>%
        formatStyle(
          "risk_percent",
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
      req(nrow(df) > 0)

      ggplot(df, aes(x = reorder(program, risk_percent), y = risk_percent, fill = risk_percent)) +
        geom_col(width = 0.7) +
        geom_text(aes(label = paste0(round(risk_percent, 1), "%")),
          hjust = -0.1, fontface = "bold", size = 5
        ) +
        scale_fill_gradient2(
          low = "#10b981", mid = "#facc15", high = "#ef4444",
          midpoint = 30, limit = c(0, 100), name = "Risk %"
        ) +
        coord_flip() +
        labs(x = "Program", y = "Risk Rate (%)") +
        theme_minimal(base_size = 14) +
        theme(
          panel.grid.minor = element_blank(),
          axis.title = element_text(face = "bold"),
          axis.text.y = element_text(face = "bold", color = "#1e3a8a"),
          legend.position = "none",
          plot.margin = margin(10, 20, 10, 10)
        )
    })

    # ================= RISK BY SHS STRAND =================
    output$plot_risk_strand <- renderPlot({
      df <- raw_data()
      req(nrow(df) > 0)

      df %>%
        group_by(shs_strand) %>%
        summarise(
          total = n(),
          at_risk = sum(risk_status == "at-risk"),
          risk_percent = at_risk / total * 100,
          .groups = "drop"
        ) %>%
        ggplot(aes(x = reorder(shs_strand, risk_percent), y = risk_percent, fill = shs_strand)) +
        geom_col(width = 0.6) +
        geom_text(aes(label = paste0(round(risk_percent, 1), "%")), vjust = -0.5, fontface = "bold", size = 5) +
        scale_fill_brewer(palette = "Set2") +
        labs(x = "SHS Strand", y = "Risk Rate (%)") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"), legend.position = "none")
    })

    # ================= RISK BY INCOME =================
    output$plot_risk_income <- renderPlot({
      df <- raw_data()
      req(nrow(df) > 0)

      # Ensure income categories are ordered if possible
      income_levels <- c("8000", "12000", "18000", "25000", "35000", "50000")

      df %>%
        group_by(income_cat, risk_status) %>%
        summarise(count = n(), .groups = "drop") %>%
        group_by(income_cat) %>%
        mutate(total = sum(count), percent = count / total * 100) %>%
        ggplot(aes(x = factor(income_cat, levels = intersect(income_levels, unique(df$income_cat))), y = percent, fill = risk_status)) +
        geom_bar(stat = "identity", position = "stack") +
        geom_text(aes(label = paste0(round(percent, 0), "%")), position = position_stack(vjust = 0.5), fontface = "bold", color = "white", size = 4) +
        scale_fill_manual(values = c("likely_pass" = "#10b981", "at-risk" = "#ef4444")) +
        labs(x = "Family Monthly Income (PHP)", y = "Distribution (%)", fill = "Risk Group") +
        theme_minimal(base_size = 14) +
        theme(axis.title = element_text(face = "bold"), legend.position = "bottom")
    })

    # ================= TABLES =================
    cols <- c(
      "student_id", "program", "gender", "age_cat",
      "shs_cat", "admission_cat", "shs_strand",
      "income_cat", "parent_education", "commute_distance",
      "is_first_gen", "risk_status"
    )

    output$tbl_pass <- renderDT({
      datatable(
        raw_data() %>% filter(risk_status == "likely_pass") %>% select(all_of(cols)),
        class = "display compact cell-border",
        options = list(
          scrollX = TRUE,
          autoWidth = FALSE,
          pageLength = 10,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        )
      )
    })

    output$tbl_fail <- renderDT({
      datatable(
        raw_data() %>% filter(risk_status == "at-risk") %>% select(all_of(cols)),
        class = "display compact cell-border",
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
        title = tagList(icon("thumbs-up"), "Likely PASS Students List"),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close View"),
        DTOutput(ns("tbl_pass"))
      ))
    })

    observeEvent(input$view_fail_btn, {
      showModal(modalDialog(
        title = tagList(icon("exclamation-triangle"), "AT-RISK Students List"),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close View"),
        DTOutput(ns("tbl_fail"))
      ))
    })

    # ================= PDF EXPORT =================
    make_pdf <- function(df, title, file) {
      pdf(file, width = 11, height = 8.5)
      grid.arrange(
        textGrob(title, gp = gpar(fontsize = 16, fontface = "bold")),
        tableGrob(df),
        heights = c(1, 10)
      )
      dev.off()
    }


    output$download_pass_csv <- downloadHandler(
      filename = function() paste0("student_data_likely_pass_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          raw_data() %>% filter(risk_status == "likely_pass") %>% select(all_of(cols)),
          file,
          row.names = FALSE
        )
      },
      contentType = "text/csv"
    )

    output$download_fail_csv <- downloadHandler(
      filename = function() paste0("student_data_atrisk_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(
          raw_data() %>% filter(risk_status == "at-risk") %>% select(all_of(cols)),
          file,
          row.names = FALSE
        )
      },
      contentType = "text/csv"
    )
  })
}
