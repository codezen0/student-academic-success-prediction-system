# ============================================================
# mod_academic_data.R — Full Module (UI + Server)
# Converts numeric → categorical (GWA, SHS, Admission Test, Family Income)
# Preview before upload; create semester; refresh table; save converted CSV
# ============================================================

library(shiny)
library(DT)
library(DBI)
library(jsonlite)

# ---------------------------
# UI
# ---------------------------
# ============================================================
# UI — Academic Data Module (Preview Only, No Uploaded Table)
# ============================================================

# ============================================================
# UI — Academic Data Module (Preview Only)
# ============================================================

mod_academic_data_ui <- function(id) {
  ns <- NS(id)
  
  tags$head(
    tags$style(HTML("
    /* Add spacing between column headers and cells */
    table.dataTable th, table.dataTable td {
      padding-right: 10px !important;
      padding-left: 5px !important;
    }

    /* Force header spacing */
    table.dataTable th {
      white-space: nowrap;
      font-weight: 600;
      font-size: 13px;
    }

    /* Ensure table scrolls cleanly */
    .dataTables_wrapper .dataTables_scrollBody {
      overflow-x: auto !important;
    }
  "))
  )
  
  
  
  tagList(
    h2("Manage Academic Data",
       style="font-weight:700;color:#1b3e73;margin-bottom:12px;"),
    
    fluidRow(
      # LEFT PANEL
      column(4,
             div(class="plot-box",
                 h4("Semester Setup"),
                 
                 selectInput(ns("select_semester"), "Select Semester", choices = "Loading..."),
                 
                 actionButton(
                   ns("create_sem_btn"), 
                   "Create New Semester",
                   class="btn btn-outline-secondary",
                   style="width:100%;margin-top:8px;"
                 ),
                 
                 br(), br(),
                 
                 fileInput(ns("upload_file"), "Choose CSV", accept = ".csv"),
                 
                 actionButton(
                   ns("inspect_btn"), 
                   "Inspect & Convert", 
                   class="btn btn-primary", 
                   style="width:100%;margin-top:6px;"
                 ),
                 
                 br(), br(),
                 
                 actionButton(
                   ns("upload_dataset_btn"), 
                   "Upload Converted CSV", 
                   class="btn btn-success", 
                   style="width:100%;"
                 ),
                 
                 br(), br(),
                 tags$small("Inspect first, check Converted tab, then upload.")
             )
      ),
      
      # RIGHT PANEL — PREVIEW ONLY
      column(8,
             div(class="plot-box",
                 h4("Preview Uploaded File"),
                 
                 tabsetPanel(
                   id = ns("preview_tabs"),
                   tabPanel("Original", DTOutput(ns("preview_orig"))),
                   tabPanel("Converted", DTOutput(ns("preview_conv"))),
                   tabPanel("Detected Info", verbatimTextOutput(ns("preview_meta")))
                 )
             )
      )
    )
  )
}



# ---------------------------
# SERVER
# ---------------------------
# ============================================================
# SERVER — Academic Data Module (Preview Only Version)
# ============================================================

# ============================================================
# SERVER — Academic Data Module (Preview Only Version)
# ============================================================

mod_academic_data_server <- function(id, db_pool, user_info = NULL) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    safe_query <- function(q, params=list()) {
      tryCatch({
        if (length(params)==0)
          dbGetQuery(db_pool, q)
        else
          dbGetQuery(db_pool, sqlInterpolate(db_pool, q, .dots=params))
      }, error=function(e){
        showNotification(paste("DB Error:", e$message), type="error")
        data.frame()
      })
    }
    
    # -----------------------------------------------------
    # Load Semesters
    # -----------------------------------------------------
    observe({
      sem <- safe_query("
        SELECT semester_key, CONCAT(semester_name,' ',academic_year) AS label
        FROM dim_semester
        WHERE is_active = 1
        ORDER BY start_date DESC
      ")
      
      if (nrow(sem)==0)
        updateSelectInput(session,"select_semester",choices=list("No semesters"=""))
      else
        updateSelectInput(session,"select_semester",
                          choices=setNames(sem$semester_key, sem$label))
    })
    
    # -----------------------------------------------------
    # Converters
    # -----------------------------------------------------
    convert_gwa_single <- function(x){
      num <- suppressWarnings(as.numeric(x))
      if (!is.na(num)){
        if (num >= 1.0 && num <= 1.5) return("excellent")
        if (num >= 1.6 && num <= 2.6) return("average")
        if (num >= 2.7 && num <= 5.0) return("poor")
      }
      NA_character_
    }
    
    convert_shs_single <- function(x){
      num <- suppressWarnings(as.numeric(x))
      if (!is.na(num)){
        if (num >= 90) return("high")
        if (num >= 80) return("mid")
        return("low")
      }
      NA_character_
    }
    
    convert_admission_single <- function(x){
      num <- suppressWarnings(as.numeric(x))
      if (!is.na(num)){
        if (num >= 85) return("qualified")
        if (num >= 70) return("borderline")
        return("not_qualified")
      }
      NA_character_
    }
    
    convert_income_single <- function(x){
      num <- suppressWarnings(as.numeric(x))
      if (!is.na(num)){
        if (num >= 30000) return("high")
        if (num >= 10000) return("mid")
        return("low")
      }
      NA_character_
    }
    
    cv_gwa <- function(v) vapply(v, convert_gwa_single, FUN.VALUE=character(1))
    cv_shs <- function(v) vapply(v, convert_shs_single, FUN.VALUE=character(1))
    cv_adm <- function(v) vapply(v, convert_admission_single, FUN.VALUE=character(1))
    cv_inc <- function(v) vapply(v, convert_income_single, FUN.VALUE=character(1))
    
    # -----------------------------------------------------
    # Inspect File
    # -----------------------------------------------------
    inspected <- reactiveVal(list(orig=NULL, conv=NULL, meta=NULL))
    
    observeEvent(input$inspect_btn, {
      req(input$upload_file)
      
      df <- tryCatch(read.csv(input$upload_file$datapath, stringsAsFactors=FALSE),
                     error=function(e) NULL)
      if (is.null(df)){
        showNotification("Invalid CSV.", type="error")
        return()
      }
      
      df2 <- df
      ln <- tolower(names(df2))
      
      if ("gwa" %in% ln)
        df2[[which(ln=="gwa")]] <- cv_gwa(df2[[which(ln=="gwa")]])
      
      if ("shs_gpa" %in% ln)
        df2[[which(ln=="shs_gpa")]] <- cv_shs(df2[[which(ln=="shs_gpa")]])
      
      if ("admission_test" %in% ln)
        df2[[which(ln=="admission_test")]] <- cv_adm(df2[[which(ln=="admission_test")]])
      
      if ("family_income" %in% ln)
        df2[[which(ln=="family_income")]] <- cv_inc(df2[[which(ln=="family_income")]])
      
      meta <- list(
        rows = nrow(df),
        columns = names(df),
        converted_columns = names(df2)[df2 != df]
      )
      
      inspected(list(orig=df, conv=df2, meta=meta))
      
      output$preview_orig <- renderDT({
        datatable(df,
                  options=list(scrollX=TRUE, autoWidth=TRUE, pageLength=8),
                  class="compact nowrap"
        )
      })
      
      output$preview_conv <- renderDT({
        datatable(df2,
                  options=list(scrollX=TRUE, autoWidth=TRUE, pageLength=8),
                  class="compact nowrap"
        )
      })
      
      output$preview_meta <- renderText(
        jsonlite::toJSON(meta, auto_unbox=TRUE, pretty=TRUE)
      )
      
      showNotification("File inspected & converted!", type="message")
    })
    
    # -----------------------------------------------------
    # Upload Converted CSV
    # -----------------------------------------------------
    observeEvent(input$upload_dataset_btn, {
      if (is.null(inspected()$conv)) {
        showNotification("Inspect a file first.", type="error")
        return()
      }
      
      showModal(modalDialog(
        title="Uploader Information",
        textInput(ns("u_name"), "Uploader Name"),
        textInput(ns("u_dept"), "Uploader Department"),
        footer=tagList(
          actionButton(ns("confirm_upload"), "Upload", class="btn btn-success"),
          modalButton("Cancel")
        ),
        easyClose=TRUE
      ))
    })
    
    observeEvent(input$confirm_upload, {
      removeModal()
      pr <- inspected()
      df <- pr$conv
      
      uploader <- trimws(input$u_name)
      dept <- trimws(input$u_dept)
      
      if (uploader=="" || dept==""){
        showNotification("Complete uploader info.", type="error")
        return()
      }
      
      tmp <- tempfile(fileext=".csv")
      write.csv(df, tmp, row.names=FALSE)
      csv_text <- paste(readLines(tmp), collapse="\n")
      
      dbExecute(db_pool, sqlInterpolate(db_pool,"
        INSERT INTO csv_storage
          (semester_key, file_name, uploader_name, uploader_department,
           raw_csv, row_count, uploaded_at)
        VALUES
          (?sk, ?fn, ?un, ?ud, ?raw, ?rows, NOW())
      ",
                                        sk = as.integer(input$select_semester),
                                        fn = input$upload_file$name,
                                        un = uploader,
                                        ud = dept,
                                        raw = csv_text,
                                        rows = nrow(df)
      ))
      
      showNotification("Converted CSV uploaded!", type="message")
      
      inspected(list(orig=NULL, conv=NULL, meta=NULL))
      
      output$preview_orig <- renderDT({
        datatable(
          df,
          rownames = FALSE,   # 👈 removes the numbers
          options = list(
            scrollX = TRUE,
            autoWidth = TRUE,
            pageLength = 10,
            columnDefs = list(list(className = "dt-left", targets = "_all"))
          ),
          class = "compact stripe nowrap"
        )
      })
      
      
      
      output$preview_conv <- renderDT({
        datatable(
          df2,
          rownames = FALSE,   # 👈 removes the numbers
          options = list(
            scrollX = TRUE,
            autoWidth = TRUE,
            pageLength = 10,
            columnDefs = list(list(className = "dt-left", targets = "_all"))
          ),
          class = "compact stripe nowrap"
        )
      })
      
      
      
      output$preview_meta <- renderText("")
    })
    
    # -----------------------------------------------------
    # Create Semester
    # -----------------------------------------------------
    observeEvent(input$create_sem_btn, {
      showModal(modalDialog(
        title="Create Semester",
        selectInput(ns("snum"), "Semester Number", choices=c(1,2)),
        textInput(ns("ay"), "Academic Year (e.g. 2025-2026)"),
        textInput(ns("scode"), "Semester Code"),
        dateInput(ns("sstart"), "Start Date"),
        dateInput(ns("send"), "End Date"),
        checkboxInput(ns("sactive"), "Active?", TRUE),
        footer=tagList(
          actionButton(ns("create_sem_confirm"), "Create", class="btn btn-success"),
          modalButton("Cancel")
        ),
        easyClose=TRUE
      ))
    })
    
    observeEvent(input$create_sem_confirm, {
      removeModal()
      
      semname <- ifelse(input$snum==1, "1st Semester", "2nd Semester")
      
      dbExecute(db_pool, sqlInterpolate(db_pool,"
        INSERT INTO dim_semester
          (semester_code, semester_name, academic_year,
           semester_number, start_date, end_date, is_active)
        VALUES
          (?code, ?name, ?ay, ?num, ?start, ?end, ?act)
      ",
                                        code=input$scode,
                                        name=semname,
                                        ay=input$ay,
                                        num=as.integer(input$snum),
                                        start=as.character(input$sstart),
                                        end=as.character(input$send),
                                        act=as.integer(input$sactive)
      ))
      
      showNotification("Semester created!", type="message")
    })
    
  }) # end moduleServer
}


