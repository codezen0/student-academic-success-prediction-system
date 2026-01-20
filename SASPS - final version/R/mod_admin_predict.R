mod_admin_predict_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$head(
      tags$style(HTML("
        .predict-card {
          background: white;
          border-radius: 12px;
          padding: 20px;
          box-shadow: 0 2px 8px rgba(0,0,0,0.08);
          border-left: 6px solid #1b3e73;
          margin-bottom: 20px;
        }
        .card-blue { border-left-color: #1b3e73; background:#eef5ff; }
        .card-cyan { border-left-color: #0099b5; background:#e7faff; }
        .card-green { border-left-color: #28a745; background:#e8fdea; }
        .card-orange { border-left-color: #ff9800; background:#fff7e6; }
        .step-title {
          font-weight: 700; 
          color: #1b3e73;
          margin-bottom: 12px;
        }
      "))
    ),
    
    h2("Admin Prediction",
       style = "font-weight:700; color:#1b3e73; margin-bottom:25px;"
    ),
    
    fluidRow(
      # ---------------------------------------------------------
      # STEP 1 — LOAD MODEL
      # ---------------------------------------------------------
      column(
        3,
        div(class = "predict-card card-blue",
            h4("📦 Step 1 — Load Model", class = "step-title"),
            
            uiOutput(ns("model_selector_ui")),
            br(),
            actionButton(
              ns("btn_load_model"),
              "Load Selected Model",
              class = "btn btn-primary",
              width = "100%"
            ),
            br(), br(),
            uiOutput(ns("model_status"))
        )
      ),
      
      # ---------------------------------------------------------
      # STEP 2 — LOAD DATASET
      # ---------------------------------------------------------
      column(
        3,
        div(class = "predict-card card-cyan",
            h4("🗂 Step 2 — Load Dataset", class = "step-title"),
            
            fileInput(
              ns("predict_file"),
              "Upload CSV for prediction",
              accept = ".csv",
              width = "100%"
            ),
            
            p("Or load dataset from database:", style="margin-top:5px;"),
            actionButton(
              ns("btn_load_testdata"),
              "Load Test Data from DB",
              class = "btn btn-info",
              width = "100%"
            ),
            hr(),
            
            radioButtons(
              ns("preview_rows"),
              "Preview rows:",
              choices = c("10", "20", "50", "All"),
              selected = "20"
            ),
            
            DTOutput(ns("predict_preview")) %>% withSpinner()
        )
      ),
      
      # ---------------------------------------------------------
      # STEP 3 — RUN PREDICTIONS
      # ---------------------------------------------------------
      column(
        6,
        div(class = "predict-card card-green",
            h4("🤖 Step 3 — Run Predictions", class = "step-title"),
            
            p("If no model is loaded manually, the system will auto-select the latest matching model (GWA or non-GWA)."),
            
            actionButton(
              ns("btn_predict"),
              "Run Predictions (Preview)",
              class = "btn btn-success",
              width = "100%"
            ),
            br(), br(),
            
            DTOutput(ns("prediction_results")) %>% withSpinner()
        )
      )
    ),
    
    # ---------------------------------------------------------
    # STEP 4 — SAVE RESULTS TO DW
    # ---------------------------------------------------------
    fluidRow(
      column(
        12,
        div(class = "predict-card card-orange",
            h4("💾 Save Predictions to Data Warehouse", class = "step-title"),
            
            actionButton(
              ns("btn_save_db"),
              "Save Predictions to DW",
              class = "btn btn-warning",
              width = "100%"
            ),
            br(),
            textOutput(ns("save_status"))
        )
      )
    )
  )
}



# -----------------------------------------------------------------------------
# mod_admin_predict_server.R
# Admin Prediction Server — STRICT (mod_test copy) + Admin features + Save to DW
# Behavior:
#  - Prediction logic follows mod_test_server strictly (missing columns -> error,
#    unseen factor values -> error, RWeka NULL-pointer -> attempt rebuild from metadata).
#  - Manual model load is supported and takes priority if used.
#  - Save predictions to DW included (Option A gwa handling).
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# mod_admin_predict_server.R
# Admin Prediction Server — STRICT prediction logic (mod_test) + Admin features +
# Save to DW with validation, safe mapping, GWA normalization, and AUTO column name normalization.
# Option B chosen: uploaded column names will be auto-normalized to snake_case-like keys.
# -----------------------------------------------------------------------------

mod_admin_predict_server <- function(id, db_pool, default_user_id = 1) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    uploaded_df  <- reactiveVal(NULL)
    loaded_model <- reactiveVal(NULL)
    loaded_meta  <- reactiveVal(NULL)
    predictions  <- reactiveVal(NULL)
    
    # ================================================================
    # Utility: Auto-normalize column names (Option B)
    # ================================================================
    normalize_names <- function(df) {
      n <- names(df)
      n <- tolower(n)
      n <- gsub("[^a-z0-9]+", "_", n)
      n <- gsub("_+", "_", n)
      n <- gsub("^_|_$", "", n)
      names(df) <- n
      df
    }
    
    
    # ================================================================
    # Utility: Sanitizer (convert lists/factors to plain values)
    # ================================================================
    sanitize_df <- function(df) {
      if (is.null(df)) return(NULL)
      df[] <- lapply(df, function(col) {
        if (is.list(col)) return(as.character(unlist(col)))
        if (is.factor(col)) return(as.character(col))
        col
      })
      as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
    }
    
    try_init_java <- function() {
      if (requireNamespace("rJava", quietly = TRUE)) 
        try(rJava::.jinit(), silent = TRUE)
    }
    
    # ================================================================
    # Load latest model by uses_gwa flag
    # ================================================================
    load_latest_model <- function(uses_gwa) {
      sql <- "SELECT * FROM model WHERE uses_gwa = ? ORDER BY trained_at DESC LIMIT 1"
      res <- tryCatch(dbGetQuery(db_pool, sql, params=list(uses_gwa)),
                      error=function(e) NULL)
      if (is.null(res) || nrow(res)==0) return(NULL)
      
      tmp <- tempfile(fileext=".rds")
      writeBin(res$model_blob[[1]], tmp)
      model_obj <- tryCatch(readRDS(tmp), error=function(e) NULL)
      meta      <- tryCatch(jsonlite::fromJSON(res$metadata_json[[1]]),
                            error=function(e) NULL)
      
      list(model=model_obj, meta=meta, db_row=res[1,])
    }
    
    # ================================================================
    # Attempt rebuild of RWeka models from metadata
    # ================================================================
    attempt_rebuild_from_meta <- function(meta) {
      td <- meta$training_data %||% meta$train_data
      if (is.null(td)) return(NULL)
      
      train_df <- tryCatch(as.data.frame(td, stringsAsFactors=FALSE),
                           error=function(e) NULL)
      if (is.null(train_df)) return(NULL)
      
      train_df <- normalize_names(train_df)
      train_df[] <- lapply(train_df, function(x) {
        if (is.character(x)) factor(x) else x
      })
      
      features <- unlist(meta$features)
      target   <- as.character(meta$target)
      algo     <- toupper(meta$algorithm)
      
      if (!all(c(features, target) %in% names(train_df))) return(NULL)
      
      formula <- as.formula(paste(target, "~", paste(features, collapse="+")))
      
      try_init_java()
      
      rebuilt <- tryCatch({
        if (grepl("J48|C4.5", algo)) {
          RWeka::J48(formula, data=train_df)
        } else if (grepl("C5.0", algo)) {
          C50::C5.0(train_df[, features, drop=FALSE], train_df[[target]])
        } else NULL
      }, error=function(e) NULL)
      
      if (is.null(rebuilt)) return(NULL)
      
      meta$levels <- lapply(train_df[, features, drop=FALSE], levels)
      
      list(model=rebuilt, meta=meta)
    }
    
    # ================================================================
    # UI: Model selector
    # ================================================================
    output$model_selector_ui <- renderUI({
      models <- tryCatch(
        dbGetQuery(db_pool, "SELECT model_id, model_name, algorithm, trained_at FROM model ORDER BY trained_at DESC"),
        error = function(e) NULL
      )
      if (is.null(models) || nrow(models)==0)
        return(div(tags$em("❌ No models found.")))
      
      labels <- paste0(
        "Model #", models$model_id, " — ",
        models$model_name, " (", models$algorithm, ") — ", models$trained_at
      )
      
      selectInput(ns("model_select"), "Available Models",
                  choices = setNames(models$model_id, labels))
    })
    
    # ================================================================
    # Load dataset (CSV or DB)
    # ================================================================
    observeEvent(input$predict_file, {
      df <- tryCatch(read.csv(input$predict_file$datapath, stringsAsFactors=FALSE),
                     error=function(e) {
                       session$sendCustomMessage("sweetalert",
                                                 list(type="error", title="CSV Error", text=e$message))
                       NULL
                     })
      if (!is.null(df)) {
        df <- normalize_names(df)
        uploaded_df(sanitize_df(df))
        predictions(NULL)
      }
    })
    
    observeEvent(input$btn_load_testdata, {
      df <- tryCatch(dbGetQuery(db_pool, "SELECT * FROM teststudentdata"),
                     error=function(e) NULL)
      if (!is.null(df)) {
        df <- normalize_names(df)
        uploaded_df(sanitize_df(df))
        predictions(NULL)
        session$sendCustomMessage("sweetalert",
                                  list(type="info", title="Loaded", text="Loaded teststudentdata from DB."))
      }
    })
    
    output$predict_preview <- renderDT({
      req(uploaded_df())
      df <- uploaded_df()
      if (input$preview_rows != "All")
        df <- head(df, as.numeric(input$preview_rows))
      datatable(df, options=list(scrollX=TRUE))
    })
    
    # ================================================================
    # Manual MODEL LOAD (Admin)
    # ================================================================
    observeEvent(input$btn_load_model, {
      req(input$model_select)
      res <- tryCatch(
        dbGetQuery(db_pool, "SELECT * FROM model WHERE model_id=?",
                   params=list(as.integer(input$model_select))),
        error=function(e) NULL
      )
      if (is.null(res) || nrow(res)==0) {
        output$model_status <- renderUI(div(class="alert alert-danger","Model not found."))
        return()
      }
      
      meta <- tryCatch(jsonlite::fromJSON(res$metadata_json[[1]]), error=function(e) NULL)
      tmp  <- tempfile(fileext=".rds")
      writeBin(res$model_blob[[1]], tmp)
      mdl  <- tryCatch(readRDS(tmp), error=function(e) NULL)
      
      # If model loads correctly
      if (!is.null(mdl)) {
        loaded_model(mdl)
        loaded_meta(meta)
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="Model Loaded", text="Loaded from blob."))
        return()
      }
      
      # Else try rebuild
      rebuilt <- attempt_rebuild_from_meta(meta)
      if (!is.null(rebuilt)) {
        loaded_model(rebuilt$model)
        loaded_meta(rebuilt$meta)
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="Rebuilt", text="RWeka model rebuilt."))
        return()
      }
      
      session$sendCustomMessage("sweetalert",
                                list(type="error", title="Load Error", text="Cannot load or rebuild model."))
    })
    
    # ================================================================
    # PREDICT
    # ================================================================
    observeEvent(input$btn_predict, {
      req(uploaded_df())
      df <- normalize_names(uploaded_df())
      
      # Use manually loaded model if present
      if (!is.null(loaded_model())) {
        mdl  <- loaded_model()
        meta <- loaded_meta()
      } else {
        # auto-detect GWA
        uses_gwa <- "gwa" %in% names(df)
        mdl_info <- load_latest_model(as.integer(uses_gwa))
        if (is.null(mdl_info)) {
          session$sendCustomMessage("sweetalert",
                                    list(type="error", title="No Model", text="No matching model found."))
          return()
        }
        
        mdl  <- mdl_info$model
        meta <- mdl_info$meta
        
        if (is.null(mdl)) {
          rebuilt <- attempt_rebuild_from_meta(meta)
          if (is.null(rebuilt)) {
            session$sendCustomMessage("sweetalert",
                                      list(type="error", title="Model Error", text="Cannot load or rebuild model."))
            return()
          }
          mdl  <- rebuilt$model
          meta <- rebuilt$meta
        }
        
        loaded_model(mdl)
        loaded_meta(meta)
      }
      
      # Feature check
      required <- unlist(meta$features)
      missing  <- setdiff(required, names(df))
      if (length(missing) > 0) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Missing Columns",
                                       text=paste("Missing:", paste(missing, collapse=", "))))
        return()
      }
      
      df_ordered <- df[, required, drop=FALSE]
      
      # Factor-level enforcement
      if (!is.null(meta$levels)) {
        for (col in names(df_ordered)) {
          if (!is.null(meta$levels[[col]])) {
            unseen <- setdiff(unique(df_ordered[[col]]), meta$levels[[col]])
            if (length(unseen) > 0 && any(!is.na(unseen))) {
              session$sendCustomMessage("sweetalert",
                                        list(type="error", title="Unseen Category",
                                             text=paste0("Column ", col, " has values not in training: ",
                                                         paste(unseen, collapse=", "))))
              return()
            }
            df_ordered[[col]] <- factor(df_ordered[[col]],
                                        levels=meta$levels[[col]])
          } else if (is.character(df_ordered[[col]])) {
            df_ordered[[col]] <- factor(df_ordered[[col]])
          }
        }
      }
      
      try_init_java()
      
      preds <- tryCatch(predict(mdl, df_ordered), error=function(e) {
        msg <- conditionMessage(e)
        
        if (grepl("NULL object", msg, ignore.case=TRUE)) {
          rebuilt <- attempt_rebuild_from_meta(meta)
          if (!is.null(rebuilt)) {
            try_init_java()
            preds2 <- tryCatch(predict(rebuilt$model, df_ordered),
                               error=function(e2) NULL)
            if (!is.null(preds2)) {
              loaded_model(rebuilt$model)
              loaded_meta(rebuilt$meta)
              session$sendCustomMessage("sweetalert",
                                        list(type="info", title="Rebuilt", text="Model rebuilt from metadata."))
              return(preds2)
            }
          }
        }
        
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Prediction Error", text=msg))
        NULL
      })
      
      if (is.null(preds)) return()
      
      df$prediction <- preds
      predictions(df)
      
      output$prediction_results <- renderDT({
        datatable(df, options=list(scrollX=TRUE), rownames=FALSE)
      })
      
      session$sendCustomMessage("sweetalert",
                                list(type="success", title="Done", text="Prediction complete."))
    })
    
    # ================================================================
    # SAVE PREDICTIONS TO DATA WAREHOUSE
    # ================================================================
    observeEvent(input$btn_save_db, {
      req(predictions())
      df <- normalize_names(sanitize_df(predictions()))
      
      has_gwa <- "gwa" %in% names(df)
      
      # -----------------------------
      # VALIDATION RULES
      # -----------------------------
      required_base <- c("student_id", "prediction", "semester", "academic_year",
                         "yearlevel", "program", "gender", "age")
      
      if (has_gwa) {
        required_cols <- required_base
      } else {
        required_cols <- c(required_base,
                           "family_income", "shs_grade", "admission_test_result")
      }
      
      missing <- setdiff(required_cols, names(df))
      if (length(missing) > 0) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Save Validation Error",
                                       text=paste("Dataset missing:", paste(missing, collapse=", "))))
        return()
      }
      
      # -----------------------------
      # MAPPING LOGIC
      # -----------------------------
      if (has_gwa) {
        df$income    <- NA
        df$shs_gpa   <- NA
        df$pat_score <- NA
      } else {
        income_map <- c(low=1, average=2, high=3)
        shs_map    <- c(poor=75, average=85, excellent=95)
        pat_map    <- c(poor=60, average=75, good=85, excellent=95)
        
        df$income    <- unname(income_map[df$family_income])
        df$shs_gpa   <- unname(shs_map[df$shs_grade])
        df$pat_score <- unname(pat_map[df$admission_test_result])
      }
      
      # -----------------------------
      # GWA normalization
      # -----------------------------
      df$gwa <- if (!has_gwa) {
        NA_real_
      } else {
        sapply(df$gwa, function(x) {
          if (is.null(x) || length(x)==0) return(NA_real_)
          if (is.list(x)) return(as.numeric(x[[1]]))
          return(as.numeric(x[1]))
        })
      }
      
      # -----------------------------
      # INSERT batch + results
      # -----------------------------
      tryCatch({
        dbExecute(db_pool, "
          INSERT INTO fact_prediction_batch
          (created_by_user_key, created_at, total_predicted)
          VALUES (?, NOW(), ?)",
                  params=list(default_user_id, nrow(df))
        )
        
        batch_id <- dbGetQuery(db_pool, "SELECT LAST_INSERT_ID() AS id")$id[1]
        
        insert_q <- "
          INSERT INTO fact_prediction_result
          (batch_key, student_id, prediction, confidence,
           semester, academic_year, yearlevel, program, gender, age,
           income, shs_gpa, admission_test_results, gwa, created_at)
          VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NOW())
        "
        
        for (i in seq_len(nrow(df))) {
          params <- list(
            batch_id,
            df$student_id[i],
            df$prediction[i],
            NA,
            df$semester[i],
            df$academic_year[i],
            df$yearlevel[i],
            df$program[i],
            df$gender[i],
            df$age[i],
            df$income[i],
            df$shs_gpa[i],
            df$pat_score[i],
            df$gwa[i]
          )
          dbExecute(db_pool, insert_q, params=params)
        }
        
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="Saved",
                                       text=paste("Saved", nrow(df), "predictions (batch:", batch_id, ")")))
      },
      error=function(e) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Save error", text=e$message))
      })
    })
  })
}



