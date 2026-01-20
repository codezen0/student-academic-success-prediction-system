# ============================================================
# mod_academic_data.R — CLEANED & FIXED (with success notify)
# ============================================================

library(shiny)
library(DT)
library(DBI)
library(jsonlite)

mod_faculty_upload_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Manage Academic Data",
       style = "font-weight:700;color:#1b3e73;margin-bottom:12px;"),
    
    fluidRow(
      column(4,
             div(class="plot-box",
                 h4("Semester & Dataset"),
                 
                 selectInput(ns("select_semester"), "Select Semester", choices="Loading..."),
                 actionButton(ns("create_sem_btn"), "Create New Semester",
                              class="btn btn-outline-secondary", style="width:100%;margin-top:6px;"),
                 
                 br(), br(),
                 
                 fileInput(ns("upload_file"), "Upload CSV", accept=".csv"),
                 
                 actionButton(ns("upload_dataset_btn"), "Upload & Insert",
                              class="btn btn-primary", style="width:100%;"),
                 
                 br(), br(),
                 verbatimTextOutput(ns("upload_status")),   # <= 🔥 ADDED HERE
                 
                 tags$small("Admin will later download the CSV and use it for predictions.")
             )
      ),
      
      column(8,
             div(class="plot-box",
                 h4("Uploaded Datasets"),
                 DTOutput(ns("datasets_table")),
                 br(),
                 actionButton(ns("download_csv_btn"), "Download Selected CSV",
                              class="btn btn-success", style="width:100%;"),
                 br(), br(),
                 tags$small("Select a dataset above and click download.")
             )
      )
    )
  )
}

# ============================================================
# SERVER
# ============================================================
mod_faculty_upload_server <- function(id, db_pool, user_info=NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    safe_query <- function(query, params=list(), silent=FALSE) {
      tryCatch({
        if (length(params)==0) dbGetQuery(db_pool, query)
        else dbGetQuery(db_pool, sqlInterpolate(db_pool, query, .dots=params))
      }, error=function(e) {
        if (!silent) showNotification(paste("DB Error:", e$message), type="error")
        data.frame()
      })
    }
    
    semesters_reactive <- reactiveVal(NULL)
    refresh_sem_counter <- reactiveVal(0)
    
    load_semesters <- function() {
      safe_query("
        SELECT semester_key,
               CONCAT(semester_name,' ',academic_year) AS label
        FROM dim_semester
        WHERE is_active=1
        ORDER BY start_date DESC
      ")
    }
    
    observe({
      refresh_sem_counter()
      sems <- load_semesters()
      semesters_reactive(sems)
      if (nrow(sems)==0) {
        updateSelectInput(session, "select_semester", choices=list("No semesters"=""))
      } else {
        updateSelectInput(session, "select_semester", choices=setNames(sems$semester_key, sems$label))
      }
    })
    
    reload_semesters <- function() refresh_sem_counter(isolate(refresh_sem_counter()) + 1)
    
    datasets_reactive <- reactive({
      req(input$select_semester)
      safe_query("
        SELECT csv_id AS dataset_key,
               file_name,
               uploader_name,
               uploader_department,
               uploaded_at
        FROM csv_storage
        WHERE semester_key = ?sk
        ORDER BY uploaded_at DESC
      ", list(sk = as.integer(input$select_semester)))
    })
    
    output$datasets_table <- renderDT({
      df <- datasets_reactive()
      if (nrow(df)==0)
        return(datatable(data.frame(Message="No datasets uploaded."), options=list(dom="t")))
      
      datatable(df, selection="single", options=list(pageLength=8, scrollX=TRUE),
                rownames=FALSE)
    })
    
    observeEvent(input$upload_dataset_btn, {
      req(input$upload_file)
      showModal(modalDialog(
        title="Uploader Information",
        textInput(ns("uploader_name_modal"), "Uploader Name"),
        textInput(ns("uploader_dept_modal"), "Uploader Department"),
        footer = tagList(
          actionButton(ns("confirm_upload_modal"), "Upload", class="btn btn-success"),
          modalButton("Cancel")
        ),
        easyClose=TRUE
      ))
    })
    
    observeEvent(input$confirm_upload_modal, {
      removeModal()
      req(input$upload_file)
      
      uploader_name <- trimws(input$uploader_name_modal)
      uploader_dept <- toupper(trimws(input$uploader_dept_modal))
      
      if (uploader_name=="" || uploader_dept=="") {
        showNotification("Uploader name & department are required.", type="error")
        return()
      }
      if (is.null(input$select_semester) || input$select_semester=="") {
        showNotification("Please select a semester first.", type="error")
        return()
      }
      
      raw_lines <- tryCatch(readLines(input$upload_file$datapath, warn=FALSE), error=function(e) NULL)
      if (is.null(raw_lines)) {
        showNotification("Failed to read CSV.", type="error")
        return()
      }
      raw_csv_text <- paste(raw_lines, collapse="\n")
      
      parsed_df <- tryCatch(read.csv(input$upload_file$datapath, stringsAsFactors=FALSE), error=function(e) NULL)
      if (is.null(parsed_df)) {
        showNotification("Could not parse CSV.", type="error")
        return()
      }
      
      parsed_meta <- list(
        columns = names(parsed_df),
        row_count = nrow(parsed_df)
      )
      parsed_meta_json <- toJSON(parsed_meta, auto_unbox=TRUE)
      
      tryCatch({
        dbExecute(db_pool, sqlInterpolate(db_pool, "
          INSERT INTO csv_storage
            (semester_key, file_name, uploader_name, uploader_department,
             raw_csv, parsed_json, row_count, uploaded_at)
          VALUES (?sk, ?file, ?uname, ?udept, ?raw, ?pjson, ?rcount, NOW())
        ",
                                          sk = as.integer(input$select_semester),
                                          file = input$upload_file$name,
                                          uname = uploader_name,
                                          udept = uploader_dept,
                                          raw = raw_csv_text,
                                          pjson = parsed_meta_json,
                                          rcount = parsed_meta$row_count
        ))
        
        showNotification("CSV uploaded successfully!", type="message")
        output$upload_status <- renderText("Upload successful!")   # <= 🔥 FIX
        updateFileInput(session, "upload_file")                    # <= 🔥 RESET INPUT
        
      }, error=function(e) {
        showNotification(paste("DB Insert Error:", e$message), type="error")
      })
    })
    
  })
}
