# ======================================================================
# mod_predict.R — FINAL VERSION (REMOVE AGE + GWA ONLY)
# ======================================================================

library(shiny)
library(DT)
library(pool)

cat("LOADED: mod_predict.R (REMOVE AGE + GWA)\n")

mod_predict_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("Student Academic Success Prediction",
       style="font-weight:700;color:#1b3e73;margin-bottom:20px;"),
    
    # UPLOAD AND PREVIEW
    fluidRow(
      column(4,
             div(class="plot-box",
                 h4("Upload Dataset"),
                 fileInput(ns("file"), "Upload CSV", accept=".csv"),
                 actionButton(ns("run_model"), "Run Prediction",
                              class="btn btn-primary", style="width:100%;"),
                 br(), br(),
                 tags$small("CSV must include: student_id, department, program, yearlevel, shs_gpa, pat_score, income")
             )
      ),
      column(8,
             div(class="plot-box",
                 h4("Uploaded Data Preview"),
                 DTOutput(ns("preview"))
             )
      )
    ),
    
    br(),
    
    # RESULTS
    fluidRow(
      column(12,
             div(class="plot-box",
                 h4("Prediction Results"),
                 DTOutput(ns("results")),
                 br(),
                 downloadButton(ns("download_results"), "Download Predictions", style="width:100%;"),
                 br(), br(),
                 actionButton(ns("save_simple"), "Save Predictions to DW",
                              class="btn btn-success", style="width:100%;"),
                 br(),
                 uiOutput(ns("save_status"))
             )
      )
    ),
    
    br(),
    
    # METRICS
    fluidRow(
      column(4, div(class="plot-box", h4("Accuracy"), textOutput(ns("accuracy")))),
      column(4, div(class="plot-box", h4("Sensitivity"), textOutput(ns("sens")))),
      column(4, div(class="plot-box", h4("Specificity"), textOutput(ns("spec"))))
    ),
    
    br(),
    
    fluidRow(
      column(12,
             div(class="plot-box",
                 h4("Decision Tree (J48)"),
                 pre(textOutput(ns("tree_output")),
                     style="max-height:400px;overflow-y:auto;")
             ))
    )
  )
}

# ======================================================================
# SERVER — REMOVE AGE + GWA ONLY
# ======================================================================

mod_predict_server <- function(id, db_pool, user_info) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # -------------------------------
    # LOAD TRAINED MODEL
    # -------------------------------
    if (!file.exists("c45_model.rds"))
      stop("ERROR: Missing c45_model.rds — run model.R first.")
    
    model <- readRDS("c45_model.rds")
    acc   <- readRDS("c45_accuracy.rds")
    cm    <- readRDS("c45_confusion_matrix.rds")
    tree_txt <- paste(readLines("c45_model_tree.txt"), collapse="\n")
    
    # -------------------------------
    # READ CSV
    # -------------------------------
    uploaded_data <- reactive({
      req(input$file)
      read.csv(input$file$datapath, stringsAsFactors = FALSE)
    })
    
    output$preview <- renderDT({
      datatable(uploaded_data(), options=list(pageLength=10, scrollX=TRUE))
    })
    
    # -------------------------------
    # PREDICTION FUNCTION
    # -------------------------------
    predict_df <- function(df) {
      
      # Require student_id for DW mapping
      if (!"student_id" %in% names(df))
        stop("CSV missing required column: student_id")
      
      # Keep ID
      student_ids <- df$student_id
      
      # Remove age + gwa (your request)
      df$age <- NULL
      df$gwa <- NULL
      
      # Remove student_id before running model
      df$student_id <- NULL
      
      # Convert characters → factors
      df[] <- lapply(df, function(x)
        if (is.character(x)) factor(x) else x)
      
      # Align factor levels with model
      trained <- names(model$trainingData)
      for (c in intersect(names(df), trained)) {
        if (is.factor(model$trainingData[[c]]))
          df[[c]] <- factor(df[[c]], levels = levels(model$trainingData[[c]]))
      }
      
      # RUN PREDICTION
      df$Predicted <- predict(model, df)
      
      # Confidence placeholder
      df$confidence <- 0.85
      
      # RETURN student_id
      df$student_id <- student_ids
      df <- df %>% dplyr::relocate(student_id)
      
      return(df)
    }
    
    # RUN MODEL
    predicted <- eventReactive(input$run_model, {
      predict_df(uploaded_data())
    })
    
    output$results <- renderDT({
      datatable(predicted(), options=list(pageLength=15, scrollX=TRUE))
    })
    
    # DOWNLOAD
    output$download_results <- downloadHandler(
      filename=function() paste0("predicted_", Sys.Date(), ".csv"),
      content=function(f) write.csv(predicted(), f, row.names=FALSE)
    )
    
    # ======================================================================
    # SAVE TO DATA WAREHOUSE — MATCHES YOUR TABLE (NO GWA, NO AGE)
    # ======================================================================
    
    observeEvent(input$save_simple, {
      req(predicted())
      df <- predicted()
      
      # fact_prediction_result columns:
      # student_id_nat, predicted_label, confidence,
      # department, program, yearlevel, shs_gpa, pat_score, income
      
      insert_sql <- "
        INSERT INTO fact_prediction_result
        (student_id_nat, predicted_label, confidence,
         department, program, yearlevel, shs_gpa, pat_score, income)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
      "
      
      n <- nrow(df)
      for (i in 1:n) {
        dbExecute(db_pool, insert_sql,
                  params=list(
                    df$student_id[i],
                    df$Predicted[i],
                    df$confidence[i],
                    df$department[i],
                    df$program[i],
                    df$yearlevel[i],
                    df$shs_gpa[i],
                    df$pat_score[i],
                    df$income[i]
                  ))
      }
      
      output$save_status <- renderUI({
        div(style="background:#e8ffe8;padding:12px;border-left:5px solid #27ae60;",
            paste("✔ Saved", n, "prediction records"))
      })
      
      showNotification("Predictions successfully saved!", type="message")
    })
    
    # METRICS
    output$accuracy <- renderText(paste0(round(acc*100,2),"%"))
    output$sens     <- renderText(round(cm$byClass["Sensitivity"]*100,2))
    output$spec     <- renderText(round(cm$byClass["Specificity"]*100,2))
    output$tree_output <- renderText(tree_txt)
    
  })
}
