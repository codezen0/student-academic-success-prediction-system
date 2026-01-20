mod_uploaded_data_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Faculty Uploaded Datasets",
       style = "font-weight:700;color:#1b3e73;margin-bottom:12px;"),
    
    fluidRow(
      column(
        width = 12,
        div(style="display:flex; align-items:center; gap:12px; margin-bottom:10px;",
            tags$div(style="flex:1"),
            # Badge showing unseen new files
            tags$div(id = ns("new_badge_wrapper"),
                     style = "display:flex;align-items:center;gap:8px;",
                     tags$span(style="font-weight:600;color:#333;", "New files:"),
                     tags$span(id = ns("new_badge"),
                               class = "badge bg-danger",
                               style = "padding:8px 12px; font-size:14px; display:none;", "0"),
                     actionButton(ns("mark_seen"), "Mark all seen",
                                  class = "btn btn-outline-secondary", style="height:38px;")
            )
        )
      )
    ),
    
    fluidRow(
      # LEFT: Uploaded Files Table
      column(
        width = 6,
        div(style="background:white;padding:20px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.1);height:520px;overflow:auto;",
            
            h4("📦 Uploaded CSV Files"),
            DTOutput(ns("dataset_table"))
        )
      ),
      
      # RIGHT: Preview Table
      column(
        width = 6,
        div(style="background:white;padding:20px;border-radius:12px;
                 box-shadow:0 2px 6px rgba(0,0,0,0.1);height:520px;overflow:auto;",
            
            h4("📄 CSV Preview"),
            DTOutput(ns("preview_table"))
        )
      )
    ),
    
    br(),
    
    # FULL-WIDTH DOWNLOAD BUTTON
    fluidRow(
      column(
        12,
        downloadButton(
          ns("download_csv"),
          "⬇ Download Selected CSV",
          class="btn btn-success",
          style="width:100%;font-size:18px;padding:14px;"
        )
      )
    )
  )
}

mod_uploaded_data_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Load metadata from csv_storage table
    csv_list <- reactive({
      df <- DBI::dbGetQuery(db_pool, "
        SELECT csv_id, file_name, uploader_name, uploader_department, uploaded_at
        FROM csv_storage ORDER BY uploaded_at DESC
      ")
      df
    })
    
    # Render table of uploaded files
    output$dataset_table <- DT::renderDT({
      df <- csv_list()
      
      if (nrow(df) == 0) {
        return(DT::datatable(data.frame(Message="No CSV uploads found."),
                             options=list(dom="t")))
      }
      
      DT::datatable(
        df,
        selection="single",
        rownames=FALSE,
        options=list(pageLength=10, scrollX=TRUE)
      )
    })
    
    
    # Preview selected CSV
    output$preview_table <- DT::renderDT({
      df <- csv_list()
      sel <- input$dataset_table_rows_selected
      
      if (is.null(sel) || length(sel)==0) {
        return(DT::datatable(data.frame(Message="Select a dataset to preview."),
                             options=list(dom="t")))
      }
      
      row <- df[sel,]
      
      # Fetch raw CSV text
      raw_row <- DBI::dbGetQuery(
        db_pool,
        paste0("SELECT raw_csv FROM csv_storage WHERE csv_id = ", row$csv_id)
      )
      
      if (nrow(raw_row)==0 || is.na(raw_row$raw_csv[1])) {
        return(DT::datatable(data.frame(Error="CSV data not found."),
                             options=list(dom="t")))
      }
      
      # Save to temp file
      tmp <- tempfile(fileext = ".csv")
      writeLines(raw_row$raw_csv[1], tmp)
      
      # Read CSV
      df_csv <- tryCatch(
        read.csv(tmp, stringsAsFactors = FALSE),
        error = function(e) data.frame(Error=paste("Failed to parse CSV:", e$message))
      )
      
      DT::datatable(df_csv, options=list(scrollX=TRUE, pageLength=10))
    })
    
    
    # Download selected CSV
    output$download_csv <- downloadHandler(
      filename = function() {
        df <- csv_list()
        sel <- input$dataset_table_rows_selected
        if (is.null(sel)) return("no_selection.csv")
        df$file_name[sel]
      },
      content = function(file) {
        df <- csv_list()
        sel <- input$dataset_table_rows_selected
        csv_id <- df$csv_id[sel]
        
        raw_row <- DBI::dbGetQuery(
          db_pool,
          paste0("SELECT raw_csv FROM csv_storage WHERE csv_id = ", csv_id)
        )
        
        writeLines(raw_row$raw_csv[1], file)
      }
    )
    
  })
}

