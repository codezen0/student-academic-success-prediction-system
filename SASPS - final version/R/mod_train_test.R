# R/mod_train_test.R
# ========================================================
#  TRAIN / TEST MODULE — UI + SERVER (admin train/test integrated)
# ========================================================

library(shiny)
library(shinydashboard)
library(DT)
library(caret)
library(RWeka)     # J48
library(C50)       # C5.0
library(ggplot2)
library(pROC)
library(jsonlite)
library(DBI)
library(RMariaDB)
library(shinycssloaders)

# -------------------------
# UI
# -------------------------
mod_train_test_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "train-test-wrapper",
        fluidRow(
          column(
            width = 6,
            box(
              title = "Upload & Preview",
              width = 12,
              status = "primary",
              solidHeader = TRUE,
              
              fileInput(ns("upload_dataset"), "Upload CSV", accept = ".csv"),
              
              radioButtons(
                ns("preview_rows"), "Preview Rows",
                choices = c("10", "20", "100", "All"),
                selected = "20",
                inline = TRUE
              ),
              
              div(
                class = "preview-scroll",
                DTOutput(ns("preview_dt")) %>% withSpinner()
              )
            )
          ),
          
          column(
            width = 6,
            box(
              title = "Model Settings",
              width = 12,
              status = "primary",
              solidHeader = TRUE,
              
              selectInput(ns("target_col"), "Target Column", choices = NULL),
              
              uiOutput(ns("feature_select_ui")),
              
              radioButtons(
                ns("algo_choice"), "Algorithm",
                choices = c("C4.5 (J48)" = "C4.5", "C5.0" = "C5.0")
              ),
              
              sliderInput(ns("train_split"), "Train Split (%)",
                          min = 50, max = 90, value = 70, step = 5),
              
              # Admin-specific controls (model slot + train/test actions)
              radioButtons(ns("model_slot"), "Model Slot to Save / Use",
                           choices = c("1", "2"), selected = "1", inline = TRUE),
              
              fluidRow(
                column(6, actionButton(ns("btn_train_data_admin"), "Train Data (Admin)",
                                       icon = icon("play"), class = "btn-success", width = "100%")),
                column(6, actionButton(ns("btn_test_data_admin"), "Test Data (Admin)",
                                       icon = icon("vial"), class = "btn-info", width = "100%"))
              ),
              
              br(),
              actionButton(ns("btn_train"), "Train Model (Local)", # legacy / local training
                           icon = icon("bolt"), class = "btn-default", width = "100%"),
              
              br(), br(),
              # Save Model will save with the selected model_slot
              actionButton(ns("btn_save_model"), "Save Model to DB",
                           icon = icon("save"), class = "btn-warning", width = "100%")
            )
          )
        ),
        
        # METRICS
        fluidRow(
          column(3, valueBoxOutput(ns("vb_accuracy"))),
          column(3, valueBoxOutput(ns("vb_precision"))),
          column(3, valueBoxOutput(ns("vb_recall"))),
          column(3, valueBoxOutput(ns("vb_f1")))
        ),
        
        # MATRICES + PLOTS
        fluidRow(
          column(
            width = 6,
            box(
              title = "Confusion Matrix",
              width = 12,
              status = "info",
              solidHeader = TRUE,
              plotOutput(ns("confusion_heatmap"), height = "330px") %>% withSpinner()
            )
          ),
          column(
            width = 6,
            box(
              title = "Confidence & ROC",
              width = 12,
              status = "info",
              solidHeader = TRUE,
              plotOutput(ns("confidence_plot"), height = "150px"),
              plotOutput(ns("roc_plot"), height = "150px")
            )
          )
        ),
        
        # MANUAL PREDICT + EXPORT + Test Results
        fluidRow(
          column(
            width = 6,
            box(
              title = "Manual Prediction",
              width = 12,
              status = "warning",
              solidHeader = TRUE,
              uiOutput(ns("single_row_ui")),
              actionButton(ns("btn_predict_row"), "Predict Row",
                           class = "btn-primary", width = "100%"),
              hr(),
              verbatimTextOutput(ns("single_pred"))
            )
          ),
          
          column(
            width = 6,
            box(
              title = "Train/Test Export & Test Results",
              width = 12,
              status = "warning",
              solidHeader = TRUE,
              
              fluidRow(
                column(6, downloadButton(ns("download_train"), "Download Training Set", width = "100%")),
                column(6, downloadButton(ns("download_test"), "Download Test Set", width = "100%"))
              ),
              
              hr(),
              verbatimTextOutput(ns("train_info")),
              hr(),
              h4("Test Results (Admin)"),
              DTOutput(ns("test_results")) %>% withSpinner()
            )
          )
        )
    )
  )
}

# -------------------------
# SERVER
# -------------------------
mod_train_test_server <- function(id,
                                  db_config = list(host="127.0.0.1", port=3306, user="root", password="root", dbname="sasps_db"),
                                  default_user_id = 1) {
  
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive storage
    uploaded_df <- reactiveVal(NULL)
    train_df <- reactiveVal(NULL)
    test_df <- reactiveVal(NULL)
    trained_model <- reactiveVal(NULL)
    model_meta <- reactiveVal(NULL)  # list: cm, preds, probs, acc, features, factor_levels, algorithm, target, train_split
    
    # DB connector
    db_connect <- function() {
      dbConnect(
        RMariaDB::MariaDB(),
        host = db_config$host,
        port = db_config$port,
        user = db_config$user,
        password = db_config$password,
        dbname = db_config$dbname
      )
    }
    
    # -------------------------
    # FILE UPLOAD
    # -------------------------
    observeEvent(input$upload_dataset, {
      req(input$upload_dataset)
      df <- tryCatch(
        read.csv(input$upload_dataset$datapath, stringsAsFactors = FALSE),
        error = function(e) {
          showNotification("Error reading CSV.", type = "error")
          NULL
        }
      )
      if (is.null(df)) return()
      names(df) <- as.character(names(df))
      uploaded_df(df)
      updateSelectInput(session, "target_col", choices = names(df), selected = tail(names(df), 1))
    })
    
    # -------------------------
    # FEATURE SELECT UI
    # -------------------------
    output$feature_select_ui <- renderUI({
      req(uploaded_df())
      cols <- names(uploaded_df())
      default_feats <- if (!is.null(input$target_col)) setdiff(cols, input$target_col) else cols
      default_feats <- setdiff(default_feats, "student_id")
      selectizeInput(ns("feature_cols"), "Features", choices = cols, multiple = TRUE, selected = default_feats)
    })
    
    # -------------------------
    # PREVIEW
    # -------------------------
    output$preview_dt <- renderDT({
      req(uploaded_df())
      df <- uploaded_df()
      if (!is.null(input$preview_rows) && input$preview_rows != "All") {
        df <- head(df, as.numeric(input$preview_rows))
      }
      datatable(df, options = list(scrollX = TRUE), rownames = FALSE)
    })
    
    # -------------------------
    # Helpers for preds/probs
    # -------------------------
    clean_predictions <- function(pred_raw, train_levels = NULL) {
      if (is.null(pred_raw)) return(NULL)
      if (is.list(pred_raw) && !is.data.frame(pred_raw)) pred_raw <- unlist(pred_raw)
      if (is.data.frame(pred_raw) && ncol(pred_raw) == 1) pred_raw <- pred_raw[[1]]
      if (is.matrix(pred_raw) && ncol(pred_raw) == 1) pred_raw <- pred_raw[,1]
      pred_vec <- as.character(pred_raw)
      if (!is.null(train_levels)) {
        pred_vec <- factor(pred_vec, levels = train_levels)
      } else {
        pred_vec <- factor(pred_vec)
      }
      return(pred_vec)
    }
    
    clean_probabilities <- function(prob_raw) {
      if (is.null(prob_raw)) return(NULL)
      if (is.list(prob_raw) && !is.matrix(prob_raw) && !is.data.frame(prob_raw)) {
        prob_raw <- do.call(rbind, prob_raw)
      }
      if (is.vector(prob_raw) && !is.matrix(prob_raw)) {
        prob_raw <- matrix(prob_raw, ncol = 1)
      }
      if (is.data.frame(prob_raw)) prob_raw <- as.matrix(prob_raw)
      if (is.matrix(prob_raw)) return(prob_raw)
      return(NULL)
    }
    
    # -------------------------
    # TRAINING HELPER (refactored)
    # Returns list(success=TRUE/FALSE, model=..., meta=...)
    # -------------------------
    train_model_from_uploaded <- function(train_split_pct = NULL, algo_choice = NULL) {
      df_all <- uploaded_df()
      if (is.null(df_all)) {
        showNotification("No dataset uploaded.", type = "error")
        return(list(success = FALSE))
      }
      features <- intersect(setdiff(input$feature_cols, "student_id"), names(df_all))
      if (length(features) == 0) {
        showNotification("No valid features selected.", type = "error")
        return(list(success = FALSE))
      }
      target <- input$target_col
      if (is.null(target) || !(target %in% names(df_all))) {
        showNotification("Target column not in data.", type = "error")
        return(list(success = FALSE))
      }
      df <- df_all[, unique(c(features, target)), drop = FALSE]
      
      # coerce features
      for (col in features) {
        if (is.numeric(df[[col]])) next
        if (all(grepl("^[+-]?[0-9]*\\.?[0-9]+$", as.character(df[[col]])), na.rm = TRUE)) {
          df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
        } else {
          df[[col]] <- as.factor(as.character(df[[col]]))
        }
      }
      df[[target]] <- as.factor(as.character(df[[target]]))
      
      # clean NAs
      if (any(is.na(df[[target]]))) {
        n_na <- sum(is.na(df[[target]]))
        showNotification(paste("Removed", n_na, "rows with missing target."), type = "warning")
        df <- df[!is.na(df[[target]]), , drop = FALSE]
      }
      if (nrow(df) == 0) {
        showNotification("No rows available after cleaning.", type = "error")
        return(list(success = FALSE))
      }
      na_rows <- apply(df[, features, drop = FALSE], 1, function(x) all(is.na(x)))
      if (any(na_rows)) df <- df[!na_rows, , drop = FALSE]
      if (nrow(df) < 2) {
        showNotification("Not enough rows to train.", type = "error")
        return(list(success = FALSE))
      }
      if (length(levels(df[[target]])) < 2) {
        showNotification("Target must have at least 2 classes.", type = "error")
        return(list(success = FALSE))
      }
      
      # split
      set.seed(999)
      split_pct <- if (!is.null(train_split_pct)) train_split_pct else input$train_split
      idx <- tryCatch({
        createDataPartition(df[[target]], p = split_pct/100, list = FALSE)
      }, error = function(e) {
        sample(seq_len(nrow(df)), size = round(nrow(df) * split_pct/100))
      })
      train <- df[idx, , drop = FALSE]
      test <- df[-idx, , drop = FALSE]
      
      # align factor levels
      for (col in features) {
        if (is.factor(train[[col]])) {
          test[[col]] <- factor(as.character(test[[col]]), levels = levels(train[[col]]))
        }
      }
      test[[target]] <- factor(as.character(test[[target]]), levels = levels(train[[target]]))
      
      # train model
      algo <- if (!is.null(algo_choice)) algo_choice else input$algo_choice
      model_obj <- NULL
      tryCatch({
        if (algo == "C4.5") {
          model_obj <- RWeka::J48(as.formula(paste(target, "~ .")), data = train[, c(features, target), drop = FALSE])
        } else {
          model_obj <- C50::C5.0(train[, features, drop = FALSE], train[[target]])
        }
      }, error = function(e) {
        showNotification(paste("Training error:", e$message), type = "error")
      })
      if (is.null(model_obj)) return(list(success = FALSE))
      
      # predictions
      preds_raw <- tryCatch(predict(model_obj, test), error = function(e) { showNotification(paste("Predict error:", e$message), type="error"); NULL })
      preds <- clean_predictions(preds_raw, train_levels = levels(train[[target]]))
      probs_raw <- tryCatch(predict(model_obj, test, type = "prob"), error = function(e) NULL)
      probs <- clean_probabilities(probs_raw)
      if (is.null(preds)) {
        showNotification("Prediction failed; cannot compute metrics.", type = "error")
        return(list(success = FALSE))
      }
      
      actual <- factor(as.character(test[[target]]), levels = levels(train[[target]]))
      predicted <- factor(as.character(preds), levels = levels(train[[target]]))
      cm_obj <- tryCatch({
        caret::confusionMatrix(predicted, actual)
      }, error = function(e) {
        tbl <- table(Predicted = predicted, Actual = actual)
        list(table = tbl, overall = c(Accuracy = sum(diag(tbl))/sum(tbl)), byClass = NA)
      })
      
      acc_val <- NA
      if (inherits(cm_obj, "confusionMatrix")) {
        acc_val <- round(cm_obj$overall["Accuracy"] * 100, 2)
      } else if (is.list(cm_obj) && !is.null(cm_obj$overall)) {
        acc_val <- round(as.numeric(cm_obj$overall["Accuracy"]) * 100, 2)
      }
      
      # factor levels map
      factor_levels <- list()
      for (f in features) {
        if (is.factor(train[[f]])) factor_levels[[f]] <- levels(train[[f]])
      }
      
      meta <- list(
        cm = cm_obj,
        preds = predicted,
        probs = probs,
        acc = acc_val,
        features = features,
        factor_levels = factor_levels,
        algorithm = algo,
        target = target,
        train_split = split_pct
      )
      
      # set reactives
      train_df(train); test_df(test)
      trained_model(model_obj)
      model_meta(meta)
      
      return(list(success = TRUE, model = model_obj, meta = meta, train = train, test = test))
    }
    
    # -------------------------
    # TRAIN (legacy local button)
    # -------------------------
    observeEvent(input$btn_train, {
      train_model_from_uploaded()
      showNotification("Local training complete (see metrics).", type = "message")
    })
    
    # -------------------------
    # Train Data (admin) — same training but shows explicit admin message
    # -------------------------
    observeEvent(input$btn_train_data_admin, {
      res <- train_model_from_uploaded()
      if (!is.null(res) && isTRUE(res$success)) {
        showNotification("Admin Train Data: Training completed. Review metrics and save model if desired.", type = "message")
      }
    })
    
    # -------------------------
    # Metrics helpers (same as before)
    # -------------------------
    compute_metrics_from_table <- function(tbl) {
      if (is.null(tbl)) return(NULL)
      mat <- as.matrix(tbl)
      classes <- rownames(mat)
      if (is.null(classes) || is.null(colnames(mat))) return(NULL)
      classes_pos <- intersect(rownames(mat), colnames(mat))
      ncls <- length(classes_pos)
      if (ncls == 0) return(NULL)
      prec <- numeric(ncls); rec <- numeric(ncls); f1 <- numeric(ncls)
      for (i in seq_along(classes_pos)) {
        pos <- classes_pos[i]
        TP <- ifelse(pos %in% rownames(mat) && pos %in% colnames(mat), mat[pos, pos], 0)
        FP <- sum(mat[pos, setdiff(colnames(mat), pos)])
        FN <- sum(mat[setdiff(rownames(mat), pos), pos])
        prec[i] <- if ((TP + FP) == 0) NA else TP / (TP + FP)
        rec[i] <- if ((TP + FN) == 0) NA else TP / (TP + FN)
        f1[i] <- if (is.na(prec[i]) || is.na(rec[i]) || (prec[i] + rec[i]) == 0) NA else 2*prec[i]*rec[i]/(prec[i]+rec[i])
      }
      list(precision = prec, recall = rec, f1 = f1)
    }
    
    extract_metrics_safe <- function(cm_obj) {
      acc <- NA; pr <- NA; rc <- NA; f1 <- NA
      if (is.null(cm_obj)) return(list(acc=NA, pr=NA, rc=NA, f1=NA))
      if (inherits(cm_obj, "confusionMatrix")) {
        if (!is.null(cm_obj$overall["Accuracy"])) acc <- round(as.numeric(cm_obj$overall["Accuracy"]) * 100, 2)
        byClass <- cm_obj$byClass
        if (!is.null(byClass)) {
          if (is.matrix(byClass)) {
            if ("Precision" %in% colnames(byClass)) pr <- round(mean(byClass[, "Precision"], na.rm = TRUE) * 100, 2)
            else if ("Pos Pred Value" %in% colnames(byClass)) pr <- round(mean(byClass[, "Pos Pred Value"], na.rm = TRUE) * 100, 2)
            if ("Recall" %in% colnames(byClass)) rc <- round(mean(byClass[, "Recall"], na.rm = TRUE) * 100, 2)
            else if ("Sensitivity" %in% colnames(byClass)) rc <- round(mean(byClass[, "Sensitivity"], na.rm = TRUE) * 100, 2)
            if ("F1" %in% colnames(byClass)) f1 <- round(mean(byClass[, "F1"], na.rm = TRUE) * 100, 2)
            if (is.na(f1) && !is.na(pr) && !is.na(rc) && (pr + rc) > 0) {
              f1 <- round(2*(pr/100)*(rc/100)/((pr/100)+(rc/100)) * 100, 2)
            }
          } else if (is.numeric(byClass) && !is.null(names(byClass))) {
            if ("Precision" %in% names(byClass)) pr <- round(as.numeric(byClass["Precision"]) * 100, 2)
            else if ("Pos Pred Value" %in% names(byClass)) pr <- round(as.numeric(byClass["Pos Pred Value"]) * 100, 2)
            if ("Recall" %in% names(byClass)) rc <- round(as.numeric(byClass["Recall"]) * 100, 2)
            else if ("Sensitivity" %in% names(byClass)) rc <- round(as.numeric(byClass["Sensitivity"]) * 100, 2)
            if ("F1" %in% names(byClass)) f1 <- round(as.numeric(byClass["F1"]) * 100, 2)
            else if (!is.na(pr) && !is.na(rc) && (pr + rc) > 0) f1 <- round(2*(pr/100)*(rc/100)/((pr/100)+(rc/100)) * 100, 2)
          }
        }
        return(list(acc = acc, pr = pr, rc = rc, f1 = f1))
      }
      if (is.list(cm_obj) && !is.null(cm_obj$table)) {
        tbl <- as.matrix(cm_obj$table)
        total <- sum(tbl)
        acc <- if (total > 0) round(sum(diag(tbl)) / total * 100, 2) else NA
        metrics <- compute_metrics_from_table(tbl)
        if (!is.null(metrics)) {
          pr <- ifelse(all(is.na(metrics$precision)), NA, round(mean(metrics$precision, na.rm = TRUE) * 100, 2))
          rc <- ifelse(all(is.na(metrics$recall)), NA, round(mean(metrics$recall, na.rm = TRUE) * 100, 2))
          f1 <- ifelse(all(is.na(metrics$f1)), NA, round(mean(metrics$f1, na.rm = TRUE) * 100, 2))
        }
        return(list(acc = acc, pr = pr, rc = rc, f1 = f1))
      }
      return(list(acc = NA, pr = NA, rc = NA, f1 = NA))
    }
    
    # -------------------------
    # Metric boxes
    # -------------------------
    output$vb_accuracy <- renderValueBox({
      mm <- model_meta()
      metrics <- extract_metrics_safe(if (!is.null(mm)) mm$cm else NULL)
      acc_text <- ifelse(is.na(metrics$acc), "N/A", paste0(metrics$acc, "%"))
      valueBox(acc_text, "Accuracy", color = "green")
    })
    output$vb_precision <- renderValueBox({
      mm <- model_meta()
      metrics <- extract_metrics_safe(if (!is.null(mm)) mm$cm else NULL)
      pr_text <- ifelse(is.na(metrics$pr), "N/A", paste0(metrics$pr, "%"))
      valueBox(pr_text, "Precision", color = "yellow")
    })
    output$vb_recall <- renderValueBox({
      mm <- model_meta()
      metrics <- extract_metrics_safe(if (!is.null(mm)) mm$cm else NULL)
      rc_text <- ifelse(is.na(metrics$rc), "N/A", paste0(metrics$rc, "%"))
      valueBox(rc_text, "Recall", color = "purple")
    })
    output$vb_f1 <- renderValueBox({
      mm <- model_meta()
      metrics <- extract_metrics_safe(if (!is.null(mm)) mm$cm else NULL)
      f1_text <- ifelse(is.na(metrics$f1), "N/A", paste0(metrics$f1, "%"))
      valueBox(f1_text, "F1 Score", color = "blue")
    })
    
    # -------------------------
    # Plots
    # -------------------------
    output$confusion_heatmap <- renderPlot({
      mm <- model_meta()
      if (is.null(mm)) return(NULL)
      cm_obj <- mm$cm
      tbl <- NULL
      if (inherits(cm_obj, "confusionMatrix")) {
        tbl <- as.data.frame(cm_obj$table)
        names(tbl) <- c("Prediction", "Reference", "Freq")
      } else if (is.list(cm_obj) && !is.null(cm_obj$table)) {
        tbl <- as.data.frame(cm_obj$table)
        names(tbl) <- c("Prediction", "Reference", "Freq")
      } else return(NULL)
      ggplot(tbl, aes(Prediction, Reference, fill = Freq)) +
        geom_tile() + geom_text(aes(label = Freq), color = "white", size = 5) +
        scale_fill_gradient(low = "#91c4ff", high = "#005cbf") + theme_minimal()
    })
    
    output$confidence_plot <- renderPlot({
      mm <- model_meta()
      if (is.null(mm)) return(NULL)
      probs <- mm$probs
      if (is.null(probs) || !(is.matrix(probs) || is.data.frame(probs))) return(NULL)
      rowmax <- apply(as.matrix(probs), 1, max, na.rm = TRUE)
      ggplot(data.frame(score = rowmax), aes(score)) +
        geom_histogram(bins = 20) + theme_minimal()
    })
    
    output$roc_plot <- renderPlot({
      mm <- model_meta()
      if (is.null(mm)) return(NULL)
      probs <- mm$probs
      if (is.null(probs) || !(is.matrix(probs) || is.data.frame(probs))) return(NULL)
      if (ncol(probs) != 2) return(NULL)
      test <- test_df(); target <- input$target_col
      if (is.null(test) || !(target %in% names(test))) return(NULL)
      pos <- colnames(probs)[2]
      roc_obj <- tryCatch(pROC::roc(test[[target]], as.numeric(probs[, pos])), error = function(e) NULL)
      if (is.null(roc_obj)) return(NULL)
      plot(roc_obj, lwd = 3, main = paste("AUC:", round(pROC::auc(roc_obj), 3)))
    })
    
    # -------------------------
    # Manual predict
    # -------------------------
    output$single_row_ui <- renderUI({
      req(uploaded_df(), input$feature_cols)
      df <- uploaded_df()
      lapply(input$feature_cols, function(col) {
        if (!is.null(df[[col]]) && is.numeric(df[[col]])) {
          numericInput(ns(paste0("pred_", col)), col, value = df[[col]][1])
        } else {
          selectInput(ns(paste0("pred_", col)), col, choices = unique(as.character(df[[col]])))
        }
      })
    })
    
    observeEvent(input$btn_predict_row, {
      req(trained_model(), input$feature_cols)
      vals <- sapply(input$feature_cols, function(col) input[[paste0("pred_", col)]])
      newdf <- as.data.frame(t(vals), stringsAsFactors = FALSE)
      tr <- train_df()
      for (col in names(newdf)) {
        if (col %in% names(tr) && is.factor(tr[[col]])) {
          newdf[[col]] <- factor(as.character(newdf[[col]]), levels = levels(tr[[col]]))
        } else if (col %in% names(tr) && is.numeric(tr[[col]])) {
          newdf[[col]] <- as.numeric(newdf[[col]])
        }
      }
      pred <- tryCatch(predict(trained_model(), newdf), error = function(e) { showNotification(paste("Prediction error:", e$message), type="error"); NULL })
      prob <- tryCatch(predict(trained_model(), newdf, type = "prob"), error = function(e) NULL)
      output$single_pred <- renderText({
        paste("Prediction:", as.character(pred), "\nProbabilities:", jsonlite::toJSON(prob, auto_unbox = TRUE))
      })
    })
    
    # -------------------------
    # Download train/test
    # -------------------------
    output$download_train <- downloadHandler(
      filename = function() "training_set.csv",
      content = function(file) {
        tr <- train_df()
        if (is.null(tr)) { write.csv(data.frame(), file, row.names = FALSE); return() }
        write.csv(tr, file, row.names = FALSE)
      }
    )
    output$download_test <- downloadHandler(
      filename = function() "test_set.csv",
      content = function(file) {
        te <- test_df()
        if (is.null(te)) { write.csv(data.frame(), file, row.names = FALSE); return() }
        write.csv(te, file, row.names = FALSE)
      }
    )
    
    output$train_info <- renderText({
      mm <- model_meta()
      if (is.null(mm)) return("No model trained yet.")
      paste("Training completed — Accuracy:", mm$acc, "%")
    })
    
    # -------------------------
    # Save model to DB (stores metadata_json too)  — stores model_slot + train/test CSV
    # -------------------------
    observeEvent(input$btn_save_model, {
      mm  <- model_meta()
      mdl <- trained_model()
      req(mm, mdl)
      slot <- as.integer(input$model_slot)
      
      conn <- db_connect()
      on.exit({
        tryCatch(dbDisconnect(conn), error = function(e) NULL)
      })
      
      dbBegin(conn)
      tryCatch({
        # mapping
        algo_mysql <- mm$algorithm
        if (algo_mysql == "C4.5") algo_mysql <- "J48"
        
        train_split_safe <- as.numeric(mm$train_split)
        if (is.na(train_split_safe)) train_split_safe <- as.numeric(input$train_split)
        
        # confusion matrix JSON
        cm_obj <- mm$cm
        cm_table <- NULL
        if (inherits(cm_obj, "confusionMatrix")) cm_table <- as.data.frame(cm_obj$table)
        else if (is.list(cm_obj) && !is.null(cm_obj$table)) cm_table <- as.data.frame(cm_obj$table)
        cm_json <- jsonlite::toJSON(cm_table, auto_unbox = TRUE)
        
        # metadata JSON (features + factor levels + algorithm + target + train_split)
        meta_info <- list(
          features = mm$features,
          factor_levels = mm$factor_levels,
          algorithm = mm$algorithm,
          target = mm$target,
          train_split = train_split_safe
        )
        meta_json <- jsonlite::toJSON(meta_info, auto_unbox = TRUE, null = "null")
        
        # === Persist model as an RDS binary blob ===
        tmp_rds <- tempfile(fileext = ".rds")
        on.exit({
          tryCatch(if (file.exists(tmp_rds)) file.remove(tmp_rds), error = function(e) NULL)
        }, add = TRUE)
        
        saveRDS(mdl, tmp_rds)
        raw_blob <- readBin(tmp_rds, what = "raw", n = file.info(tmp_rds)$size)
        blob_param <- list(raw_blob)  # DBI/RMariaDB expects blob provided as a list element
        
        dataset_id <- NA  # optional mapping to dataset catalog
        
        # insert into model table, including model_slot
        sql <- "
          INSERT INTO model
            (dataset_id, model_slot, algorithm, target_column, train_split, accuracy,
             confusion_matrix, metadata_json, model_blob, trained_at)
          VALUES
            (?, ?, ?, ?, ?, ?, ?, ?, ?, NOW())
        "
        params <- list(dataset_id, slot, algo_mysql, mm$target, train_split_safe, mm$acc, cm_json, meta_json, blob_param)
        
        dbExecute(conn, sql, params = params)
        
        # get inserted model_id
        model_id_res <- dbGetQuery(conn, "SELECT LAST_INSERT_ID() AS id")
        new_model_id <- if (nrow(model_id_res) > 0) as.integer(model_id_res$id[1]) else NA
        
        # store train/test CSV as text into train_test_sets (linked to model_id)
        tr_csv <- paste(capture.output(write.csv(train_df(), row.names = FALSE)), collapse = "\n")
        te_csv <- paste(capture.output(write.csv(test_df(), row.names = FALSE)), collapse = "\n")
        
        tt_sql <- "
          INSERT INTO train_test_sets
            (model_id, train_csv, test_csv, created_at)
          VALUES
            (?, ?, ?, NOW())
        "
        dbExecute(conn, tt_sql, params = list(new_model_id, tr_csv, te_csv))
        
        dbCommit(conn)
        showNotification(paste0("Model (slot ", slot, ") saved successfully (model_id=", new_model_id, ")"), type = "message")
      }, error = function(e) {
        tryCatch(dbRollback(conn), error = function(e2) NULL)
        showNotification(paste("Failed to save model:", e$message), type = "error")
      })
    })
    
    # -------------------------
    # List models helper (for admin UI)
    # -------------------------
    list_models <- function(limit = 50) {
      conn <- db_connect(); on.exit(dbDisconnect(conn))
      q <- paste0(
        "SELECT model_id, dataset_id, model_slot, algorithm, target_column, train_split, accuracy, trained_at ",
        "FROM model ORDER BY trained_at DESC LIMIT ", as.integer(limit)
      )
      tryCatch({
        dbGetQuery(conn, q)
      }, error = function(e) {
        showNotification(paste("DB list models error:", e$message), type = "error")
        data.frame()
      })
    }
    
    # -------------------------
    # Load model by id helper (reads RDS bytes)
    # -------------------------
    load_model_by_id <- function(model_id) {
      conn <- db_connect(); on.exit(dbDisconnect(conn))
      q <- "SELECT model_id, dataset_id, model_slot, algorithm, target_column, train_split, accuracy, confusion_matrix, metadata_json, model_blob, trained_at FROM model WHERE model_id = ? LIMIT 1"
      res <- tryCatch({
        dbGetQuery(conn, q, params = list(as.integer(model_id)))
      }, error = function(e) {
        showNotification(paste("DB load model error:", e$message), type = "error")
        return(NULL)
      })
      if (nrow(res) == 0) return(NULL)
      
      raw_blob <- res$model_blob[[1]]
      model_obj <- NULL
      
      # Try readRDS optimistic path
      try({
        tmp_rds_in <- tempfile(fileext = ".rds")
        writeBin(raw_blob, tmp_rds_in)
        model_obj <- tryCatch({
          readRDS(tmp_rds_in)
        }, error = function(e) {
          NULL
        })
        if (file.exists(tmp_rds_in)) try(file.remove(tmp_rds_in), silent = TRUE)
      }, silent = TRUE)
      
      # Fallback: unserialize
      if (is.null(model_obj)) {
        tryCatch({
          model_obj <- unserialize(raw_blob)
        }, error = function(e) {
          showNotification(paste("Failed to deserialize model (readRDS & unserialize both failed):", e$message), type = "error")
          model_obj <<- NULL
        })
      }
      
      # parse metadata_json if present
      meta_parsed <- NULL
      if ("metadata_json" %in% names(res) && !is.null(res$metadata_json[[1]])) {
        try({ meta_parsed <- jsonlite::fromJSON(res$metadata_json[[1]]) }, silent = TRUE)
      }
      list(meta = meta_parsed, db_row = res, model = model_obj)
    }
    
    # -------------------------
    # Helper: load latest model by slot
    # -------------------------
    load_latest_model_by_slot <- function(slot = 1) {
      conn <- db_connect(); on.exit(dbDisconnect(conn))
      q <- "SELECT model_id FROM model WHERE model_slot = ? ORDER BY trained_at DESC LIMIT 1"
      res <- tryCatch({
        dbGetQuery(conn, q, params = list(as.integer(slot)))
      }, error = function(e) {
        showNotification(paste("DB load latest model error:", e$message), type = "error")
        return(NULL)
      })
      if (is.null(res) || nrow(res) == 0) {
        return(NULL)
      }
      return(load_model_by_id(res$model_id[1]))
    }
    
    # -------------------------
    # Test Data (admin) - auto-select model 1 or 2 based on presence of gwa
    # - If dataset has a 'gwa' column (case-insensitive), prefer slot 2
    # - Else prefer slot 1
    # -------------------------
    observeEvent(input$btn_test_data_admin, {
      df <- uploaded_df()
      if (is.null(df)) {
        showNotification("No dataset uploaded for testing.", type = "error")
        return()
      }
      
      colnames_lower <- tolower(names(df))
      has_gwa <- "gwa" %in% colnames_lower || "gwa_mean" %in% colnames_lower || "g.w.a" %in% colnames_lower
      
      # slot preference: if dataset has gwa -> try slot 2, else slot 1
      preferred_slot <- if (has_gwa) 2L else 1L
      
      mdl_info <- load_latest_model_by_slot(preferred_slot)
      if (is.null(mdl_info) && preferred_slot == 2L) {
        # fallback to slot 1
        mdl_info <- load_latest_model_by_slot(1L)
        preferred_slot <- 1L
      }
      if (is.null(mdl_info)) {
        showNotification("No saved models found for testing (slots 1 or 2).", type = "error")
        return()
      }
      
      model_obj <- mdl_info$model
      meta <- mdl_info$meta
      
      # Prepare features (use meta$features if available)
      feature_cols <- if (!is.null(meta$features)) meta$features else input$feature_cols
      if (is.null(feature_cols) || length(feature_cols) == 0) {
        showNotification("No features defined for model/test.", type = "error")
        return()
      }
      
      # Build testing dataframe -- if user uploaded full dataset, use it; otherwise use test_df()
      test_source <- uploaded_df()
      newdf <- test_source[, feature_cols, drop = FALSE]
      
      # Align factor levels if provided in metadata
      if (!is.null(meta$factor_levels) && length(meta$factor_levels) > 0) {
        for (f in names(meta$factor_levels)) {
          if (f %in% names(newdf)) {
            newdf[[f]] <- factor(as.character(newdf[[f]]), levels = meta$factor_levels[[f]])
          }
        }
      }
      
      # predict
      preds <- tryCatch(predict(model_obj, newdf), error = function(e) { showNotification(paste("Predict error:", e$message), type="error"); NULL })
      probs <- tryCatch(predict(model_obj, newdf, type = "prob"), error = function(e) NULL)
      
      # prepare results table
      res_tbl <- data.frame(newdf, stringsAsFactors = FALSE)
      res_tbl$predicted_label <- if (!is.null(preds)) as.character(preds) else NA
      if (!is.null(probs)) {
        if (is.matrix(probs) || is.data.frame(probs)) {
          # add top probability
          top_prob <- apply(as.matrix(probs), 1, max, na.rm = TRUE)
          res_tbl$predicted_prob <- top_prob
        } else if (is.vector(probs)) {
          res_tbl$predicted_prob <- as.numeric(probs)
        }
      } else {
        res_tbl$predicted_prob <- NA
      }
      
      output$test_results <- renderDT({
        datatable(res_tbl, options = list(pageLength = 10, scrollX = TRUE))
      })
      
      showNotification(paste0("Test Data completed using model slot ", preferred_slot, "."), type = "message")
    })
    
    # -------------------------
    # Expose small helpers on session for admin modules if desired
    # -------------------------
    session$userData$train_test_helpers <- list(
      list_models = list_models,
      load_model_by_id = load_model_by_id,
      load_latest_model_by_slot = load_latest_model_by_slot
    )
    
  })
}

# -------------------------
# END MODULE
# -------------------------
