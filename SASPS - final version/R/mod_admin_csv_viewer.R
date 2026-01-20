# ============================================================
# FILE: mod_admin_csv_viewer.R — FINAL
# ============================================================

library(shiny)
library(DT)
library(DBI)

mod_admin_csv_viewer_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Faculty Uploaded Datasets",
       style="font-weight:700;color:#1b3e73;margin-bottom:12px;"),
    
    fluidRow(
      column(12,
             div(style="display:flex; align-items:center; gap:12px; margin-bottom:10px;",
                 actionButton(ns("refresh"), "Refresh", class="btn btn-primary")
             )
      )
    ),
    
    fluidRow(
      column(
        width=6,
        div(style="background:white;padding:20px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.1);height:520px;overflow:auto;",
            h4("📦 Uploaded CSV Files"),
            DTOutput(ns("dataset_table"))
        )
      ),
      
      column(
        width=6,
        div(style="background:white;padding:20px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.1);height:520px;overflow:auto;",
            h4("📄 CSV Preview"),
            DTOutput(ns("preview_table"))
        )
      )
    ),
    
    br(),
    
    fluidRow(
      column(12,
             downloadButton(
               ns("download_csv"),
               "⬇ Download Selected CSV",
               class="btn btn-success",
               style="width:100%;font-size:18px;padding:14px;"
             ))
    )
  )
}


mod_admin_csv_viewer_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    load_csv_list <- function() {
      DBI::dbGetQuery(db_pool,
                      "SELECT csv_id, file_name, uploader_name, uploader_department, uploaded_at
                       FROM csv_storage
                       ORDER BY uploaded_at DESC")
    }
    
    csv_list <- reactiveVal(load_csv_list())
    
    observeEvent(input$refresh, {
      csv_list(load_csv_list())
      showNotification("Refreshed.", type="message")
    })
    
    # TABLE
    output$dataset_table <- DT::renderDT({
      df <- csv_list()
      
      if (nrow(df) == 0)
        return(datatable(data.frame(Message="No uploaded files found.")))
      
      datatable(
        df,
        rownames=FALSE,
        selection="single",
        options=list(scrollX=TRUE, pageLength=10)
      )
    })
    
    # PREVIEW
    output$preview_table <- DT::renderDT({
      sel <- input$dataset_table_rows_selected
      df <- csv_list()
      
      if (is.null(sel) || length(sel)==0)
        return(datatable(data.frame(Message="Select a dataset to preview.")))
      
      row <- df[sel,]
      
      raw_row <- DBI::dbGetQuery(
        db_pool,
        "SELECT raw_csv FROM csv_storage WHERE csv_id = ?",
        params=list(row$csv_id)
      )
      
      raw <- raw_row$raw_csv[1]
      
      if (is.null(raw) || nchar(raw) == 0)
        return(datatable(data.frame(Error="CSV content missing.")))
      
      tmp <- tempfile(fileext=".csv")
      writeLines(raw, tmp)
      
      df_csv <- tryCatch(read.csv(tmp, stringsAsFactors=FALSE),
                         error=function(e) data.frame(Error="Unable to read CSV."))
      
      datatable(df_csv, options=list(scrollX=TRUE, pageLength=10))
    })
    
    # DOWNLOAD
    output$download_csv <- downloadHandler(
      filename = function() {
        df <- csv_list()
        sel <- input$dataset_table_rows_selected
        if (length(sel)==0) return("no-selection.csv")
        df$file_name[sel]
      },
      content = function(file) {
        df <- csv_list()
        sel <- input$dataset_table_rows_selected
        if (length(sel)==0) return(writeLines("", file))
        
        raw <- DBI::dbGetQuery(
          db_pool,
          "SELECT raw_csv FROM csv_storage WHERE csv_id = ?",
          params=list(df$csv_id[sel])
        )$raw_csv[1]
        
        writeLines(raw, file)
      }
    )
    
  })
}
