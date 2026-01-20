# ======================================================
# mod_prediction_pipeline.R — FINAL DW Schema Version
# ======================================================

library(shiny)
library(DBI)
library(pool)

mod_prediction_pipeline_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    textOutput(ns("current_semester_label")),
    br(),
    
    div(class="alert alert-info",
        "Predictions will be saved to the CURRENT semester automatically."
    ),
    
    actionButton(ns("save_preds"),
                 "Save Prediction Batch",
                 class="btn btn-success",
                 style="width:100%;"),
    
    br(), br(),
    textOutput(ns("pipeline_status"))
  )
}


mod_prediction_pipeline_server <- function(id,
                                           get_uploaded_df,
                                           get_uploaded_file,
                                           model,
                                           user_info,
                                           db_pool) {
  
  cat("mod_prediction_pipeline_server() LOADED\n")
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    if (missing(db_pool) || is.null(db_pool))
      stop("db_pool is required in mod_prediction_pipeline_server()")
    
    # --------------------------------------------------
    # Current semester
    # --------------------------------------------------
    current_semester <- reactiveVal(NULL)
    
    observe({
      q <- "
        SELECT semester_key,
               CONCAT(semester_name, ' ', academic_year) AS label
        FROM dim_semester
        WHERE is_current = 1
        LIMIT 1;
      "
      res <- try(dbGetQuery(db_pool, q), silent = TRUE)
      
      if (!inherits(res, "try-error") && nrow(res) == 1) {
        current_semester(list(
          key   = res$semester_key[1],
          label = res$label[1]
        ))
      } else current_semester(NULL)
    })
    
    output$current_semester_label <- renderText({
      cs <- current_semester()
      if (is.null(cs)) "NO CURRENT SEMESTER FOUND!"
      else paste("Current Semester:", cs$label)
    })
    
    output$pipeline_status <- renderText("")
    
    # --------------------------------------------------
    # Helper: Insert Upload Record
    # --------------------------------------------------
    insert_upload_record <- function(conn, user_key, semester_key, file_obj) {
      sql <- "
        INSERT INTO fact_csv_upload
          (uploaded_by_user_key, semester_key,
           original_filename, file_size_bytes,
           storage_path, upload_status, uploaded_at)
        VALUES (?, ?, ?, ?, ?, 'UPLOADED', NOW());
      "
      
      dbExecute(conn, sql, params=list(
        user_key,
        semester_key,
        file_obj$name,
        file.info(file_obj$datapath)$size,
        file_obj$datapath
      ))
      
      dbGetQuery(conn, "SELECT LAST_INSERT_ID() AS id")$id[1]
    }
    
    # --------------------------------------------------
    # Helper: Insert Staging Rows (MATCHES SCHEMA)
    # --------------------------------------------------
    insert_staging_rows <- function(conn, upload_key, df) {
      if (nrow(df) == 0) return()
      
      staging <- data.frame(
        upload_key       = upload_key,
        csv_row_number   = seq_len(nrow(df)),
        student_id_raw   = df$student_id,
        department_raw   = df$department,
        program_raw      = df$program,
        yearlevel_raw    = df$yearlevel,
        shs_gpa_raw      = df$shs_gpa,
        pat_score_raw    = df$pat_score,   # FIXED
        gwa_raw          = df$gwa,
        income_raw       = df$income,
        algorithm_raw    = "C4.5",
        is_valid         = 0,
        stringsAsFactors = FALSE
      )
      
      dbWriteTable(conn, "staging_student_import", staging,
                   append = TRUE, row.names = FALSE)
    }
    
    # --------------------------------------------------
    # Helper: Validate staging rows
    # --------------------------------------------------
    validate_staging_rows <- function(conn, upload_key) {
      sql <- paste0("
        UPDATE staging_student_import
        SET is_valid = 1
        WHERE upload_key = ", upload_key, "
          AND student_id_raw IS NOT NULL
          AND TRIM(student_id_raw) <> '';
      ")
      
      dbExecute(conn, sql)
      
      dbGetQuery(conn, paste0("
        SELECT COUNT(*) AS n
        FROM staging_student_import
        WHERE upload_key = ", upload_key, " AND is_valid = 1;
      "))$n[1]
    }
    
    # --------------------------------------------------
    # Helper: Create prediction batch
    # --------------------------------------------------
    insert_prediction_batch <- function(conn, upload_key, semester_key, user_key) {
      sql <- "
        INSERT INTO fact_prediction_batch
          (upload_key, semester_key, created_by_user_key,
           created_at, total_predicted)
        VALUES (?, ?, ?, NOW(), 0);
      "
      
      dbExecute(conn, sql, params=list(upload_key, semester_key, user_key))
      
      dbGetQuery(conn, "SELECT LAST_INSERT_ID() AS id")$id[1]
    }
    
    # --------------------------------------------------
    # Helper: Insert prediction result (MATCH SCHEMA)
    # --------------------------------------------------
    insert_prediction_result <- function(conn, batch_key, student_id, pred) {
      sql <- "
        INSERT INTO fact_prediction_result
          (batch_key, student_id_nat, predicted_label, created_at)
        VALUES (?, ?, ?, NOW());
      "
      
      dbExecute(conn, sql, params=list(batch_key, student_id, pred))
    }
    
    # --------------------------------------------------
    # MAIN PIPELINE SAVE
    # --------------------------------------------------
    observeEvent(input$save_preds, {
      
      req(get_uploaded_df())
      req(get_uploaded_file())
      
      df <- get_uploaded_df()
      file_obj <- get_uploaded_file()
      
      cs <- current_semester()
      if (is.null(cs)) {
        showNotification("No CURRENT semester!", type="error")
        return()
      }
      
      uinfo <- user_info()
      user_key <- if (!is.null(uinfo$id)) uinfo$id else 1L
      
      output$pipeline_status <- renderText("Saving batch...")
      
      tryCatch({
        
        poolWithTransaction(db_pool, function(conn) {
          
          # 1) UPLOAD RECORD
          upload_key <- insert_upload_record(conn, user_key, cs$key, file_obj)
          
          # 2) STAGING IMPORT
          insert_staging_rows(conn, upload_key, df)
          
          # 3) VALIDATION
          valid_count <- validate_staging_rows(conn, upload_key)
          if (valid_count == 0)
            stop("No valid rows after validation.")
          
          # 4) CREATE BATCH
          batch_key <- insert_prediction_batch(conn, upload_key, cs$key, user_key)
          
          # 5) GET VALIDATED STAGING rows
          stg <- dbGetQuery(conn, paste0("
            SELECT
              student_id_raw,
              department_raw,
              program_raw,
              yearlevel_raw,
              shs_gpa_raw,
              pat_score_raw,
              gwa_raw,
              income_raw
            FROM staging_student_import
            WHERE upload_key = ", upload_key, " AND is_valid = 1
            ORDER BY csv_row_number;
          "))
          
          # 6) PREDICT EACH ROW
          model_obj <- if (is.reactive(model)) model() else model
          
          for (i in seq_len(nrow(stg))) {
            r <- stg[i,]
            
            pred_df <- data.frame(
              department = r$department_raw,
              program    = r$program_raw,
              yearlevel  = r$yearlevel_raw,
              shs_gpa    = r$shs_gpa_raw,
              pat_score  = r$pat_score_raw,
              gwa        = r$gwa_raw,
              income     = r$income_raw,
              stringsAsFactors = TRUE
            )
            
            pred <- tryCatch(
              as.character(predict(model_obj, pred_df)),
              error = function(e) NA_character_
            )
            
            insert_prediction_result(conn, batch_key,
                                     r$student_id_raw, pred)
          }
          
          # 7) Update total count
          dbExecute(conn, "
            UPDATE fact_prediction_batch
            SET total_predicted =
              (SELECT COUNT(*) FROM fact_prediction_result WHERE batch_key = ?)
            WHERE batch_key = ?;
          ", params=list(batch_key, batch_key))
          
        })
        
        showNotification("Prediction batch saved!", type="message")
        output$pipeline_status <- renderText("Batch saved successfully.")
        
      }, error = function(e) {
        showNotification(paste("Pipeline error:", e$message), type="error")
        output$pipeline_status <- renderText(paste("ERROR:", e$message))
      })
    })
  })
}
