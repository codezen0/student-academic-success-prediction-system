mod_logs_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h2("System Logs",
       style="font-weight:700; color:#1b3e73; margin-bottom:20px;"),
    
    # ==============================
    # CARD CONTAINER
    # ==============================
    div(
      style="
        background:white; 
        padding:20px; 
        border-radius:12px; 
        box-shadow:0 2px 6px rgba(0,0,0,0.1);
        position:relative;
      ",
      
      # HEADER + REFRESH BUTTON
      div(
        style="display:flex; justify-content:space-between; align-items:center;",
        
        h4("📜 Activity Logs", style="margin:0; font-weight:600;"),
        
        # Minimalist refresh icon button
        actionButton(
          ns("reload_logs"),
          label = "",
          icon = icon("rotate-right"),
          class = "btn btn-link",
          style="
            border:none;
            background:transparent;
            box-shadow:none;
            padding:6px;
            font-size:20px;
            color:#1b3e73;
          "
        )
      ),
      
      tags$span("System activity logs are listed below.", style="color:#666;"),
      tags$hr(),
      
      # ==============================
      # DATA TABLE OUTPUT
      # ==============================
      DT::dataTableOutput(ns("logs_table"))
    )
  )
}



mod_logs_server <- function(id, log_file = "logs/app.log") {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # -----------------------------------------------------------
    # Parse logs into structured table
    # -----------------------------------------------------------
    read_logs_df <- function() {
      
      if (!file.exists(log_file)) {
        return(data.frame())
      }
      
      lines <- readLines(log_file, warn = FALSE)
      
      if (length(lines) == 0) {
        return(data.frame())
      }
      
      parsed <- lapply(lines, function(line) {
        
        # DEFAULT values
        level <- ""
        date  <- ""
        time  <- ""
        action <- ""
        user  <- ""
        details <- ""
        
        # ---------------------------------------------
        # 1️⃣ Detect log LEVEL: [INFO], [WARNING], [ERROR]
        # ---------------------------------------------
        if (grepl("^\\[.*\\]", line)) {
          level <- sub("^\\[(.*)\\].*", "\\1", line)
        }
        
        # ---------------------------------------------
        # 2️⃣ Extract date & time if available
        # Format: YYYY-MM-DD HH:MM:SS
        # ---------------------------------------------
        datetime_match <- regmatches(line, regexpr("\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}", line))
        
        if (length(datetime_match) > 0) {
          date <- sub(" .*", "", datetime_match)
          time <- sub(".* ", "", datetime_match)
        }
        
        # ---------------------------------------------
        # 3️⃣ Extract action and user if present
        # Example: "Login SUCCESS for user: admin"
        # ---------------------------------------------
        if (grepl("Login", line)) {
          action <- "Login"
          
          if (grepl("SUCCESS", line)) details <- "SUCCESS"
          if (grepl("FAILED", line))  details <- "FAILED"
          
          user_match <- regmatches(line, regexpr("user: .*", line))
          if (length(user_match) > 0) {
            user <- gsub("user: ", "", user_match)
          }
        }
        
        # ---------------------------------------------
        # 4️⃣ For simple INFO/WARNING lines
        # ---------------------------------------------
        if (action == "" && details == "") {
          details <- gsub("^\\[.*?\\]\\s*", "", line)
        }
        
        # ---------------------------------------------
        # 5️⃣ Return parsed row
        # ---------------------------------------------
        data.frame(
          level = level,
          date = date,
          time = time,
          user = user,
          action = action,
          details = details,
          stringsAsFactors = FALSE
        )
      })
      
      do.call(rbind, parsed)
    }
    
    
    # Reactive data frame
    logs_df <- reactiveVal(read_logs_df())
    
    observeEvent(input$reload_logs, {
      logs_df(read_logs_df())
    })
    
    
    output$logs_table <- DT::renderDataTable({
      DT::datatable(
        logs_df(),
        options = list(
          pageLength = 10,
          autoWidth = TRUE,
          columnDefs = list(
            list(className = "dt-left", targets = "_all")
          ),
          order = list(list(1, "desc"))   # Sort by date
        ),
        rownames = FALSE
      )
    })
  })
}



