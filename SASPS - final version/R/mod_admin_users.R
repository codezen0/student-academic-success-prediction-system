# R/mod_admin_users.R
# CLEAN FINAL VERSION — Admin Users module

library(shiny)
library(DT)
library(dplyr)
library(DBI)

bcrypt_available <- requireNamespace("bcrypt", quietly = TRUE)
sodium_available <- requireNamespace("sodium", quietly = TRUE)


# =========================================================
# UI
# =========================================================
mod_admin_users_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    
    # =====================================================
    #   HEAD: SweetAlert + FontAwesome + Button Styling
    # =====================================================
    tags$head(HTML("
      <link rel='stylesheet' 
      href='https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.4/css/all.min.css'>
      <script src='https://cdn.jsdelivr.net/npm/sweetalert2@11'></script>
      
      <style>
        .modal { z-index:99999 !important; }
        .modal-backdrop { z-index:99998 !important; }

        /* Action Buttons Layout */
        .action-btn-group {
          display: flex;
          flex-direction: row;
          gap: 6px;
          justify-content: center;
        }
        .action-btn-group button {
          min-width: 70px;
        }

        /* KPI cards */
        .admin-card {
          background:white;
          padding:15px;
          border-radius:12px;
          box-shadow:0 2px 6px rgba(0,0,0,0.08);
          text-align:center;
          border-left:6px solid #1b3e73;
          margin-bottom:20px;
        }

        .plot-box {
          background:white;
          padding:15px;
          border-radius:12px;
          box-shadow:0 2px 6px rgba(0,0,0,0.08);
        }
      </style>
    ")),
    
    # SweetAlert confirmation handler
    tags$script(sprintf("
      Shiny.addCustomMessageHandler('sweetalert_confirm', function(msg) {
        Swal.fire({
          icon: msg.type || 'warning',
          title: msg.title || '',
          html: msg.text || '',
          showCancelButton: true,
          confirmButtonColor: '#1b3e73'
        }).then(function(result) {
          Shiny.setInputValue('%s', result.isConfirmed, {priority:'event'});
        });
      });
    ", ns("delete_user_confirm"))),
    
    # Standard SweetAlert popup handler
    tags$script("
      Shiny.addCustomMessageHandler('sweetalert', function(msg) {
        Swal.fire({
          icon: msg.type,
          title: msg.title || '',
          html: msg.text || '',
          confirmButtonColor: '#1b3e73'
        });
      });
    "),
    
    
    # =====================================================
    #                     PAGE HEADER
    # =====================================================
    fluidRow(
      column(
        12,
        h2("User Management",
           style="font-weight:700;color:#1b3e73;margin-bottom:20px;")
      )
    ),
    
    # =====================================================
    #                     KPI CARDS
    # =====================================================
    fluidRow(
      column(3,
             div(class="admin-card",
                 tags$i(class="fas fa-users fa-2x"),
                 h4(textOutput(ns("total_users"))),
                 p("Total Users"))),
      
      column(3,
             div(class="admin-card",
                 tags$i(class="fas fa-user-tie fa-2x"),
                 h4(textOutput(ns("total_faculty"))),
                 p("Faculty Members"))),
      
      column(3,
             div(class="admin-card",
                 tags$i(class="fas fa-user-shield fa-2x"),
                 h4(textOutput(ns("total_admins"))),
                 p("Admin Users"))),
      
      column(3,
             div(class="admin-card",
                 tags$i(class="fas fa-calendar-plus fa-2x"),
                 h4(textOutput(ns("last_created"))),
                 p("Last Created")))
    ),
    
    br(), br(),
    
    
    # =====================================================
    #                     TABLE + CONTROLS
    # =====================================================
    fluidRow(
      column(
        12,
        div(class="plot-box",
            h3("All Users",
               style="font-weight:700;color:#1b3e73;margin-bottom:20px;"),
            
            actionButton(ns("add_user"), "Add New User",
                         class="btn btn-primary"),
            
            actionButton(ns("refresh_users"), "Refresh",
                         class="btn btn-secondary",
                         style="margin-left:10px;"),
            
            br(), br(),
            
            DTOutput(ns("user_table"))
        )
      )
    )
  )
}




# =========================================================
# SERVER
# =========================================================
mod_admin_users_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    selected_delete_id <- reactiveVal(NULL)
    
    get_departments <- function() {
      c('FOJ','FOE','FOT','FCSIT','FHTM','FAS','FTVE')
    }
    
    # Fetch enum safely
    get_enum_values <- function(tbl, col) {
      dbname <- tryCatch(dbGetInfo(db_pool)$dbname, error = function(e) "")
      sql <- "
        SELECT COLUMN_TYPE FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = ? AND TABLE_NAME = ? AND COLUMN_NAME = ?
      "
      res <- tryCatch(dbGetQuery(db_pool, sql, params=list(dbname, tbl, col)),
                      error=function(e) NULL)
      if (is.null(res) || nrow(res)==0) return(c("admin","faculty"))
      txt <- gsub("(^enum\\(|\\)$)", "", res$COLUMN_TYPE[1])
      txt <- gsub("'", "", txt)
      unlist(strsplit(txt, ","))
    }
    
    # Load users
    load_users <- function() {
      tryCatch(dbGetQuery(db_pool,
                          "SELECT user_id, username, role, department, created_at
         FROM users ORDER BY created_at DESC"),
               error=function(e) data.frame())
    }
    
    users_r <- reactiveVal(load_users())
    refresh_users <- function() users_r(load_users())
    
    observeEvent(input$refresh_users, {
      refresh_users()
      session$sendCustomMessage("sweetalert", list(
        type="success", title="Refreshed", text="User list updated."
      ))
    })
    
    
    # KPIs
    output$total_users <- renderText(nrow(users_r()))
    output$total_faculty <- renderText(sum(tolower(users_r()$role)=="faculty"))
    output$total_admins  <- renderText(sum(tolower(users_r()$role)=="admin"))
    output$last_created  <- renderText({
      df <- users_r()
      if (nrow(df)==0) return("—")
      format(max(df$created_at, na.rm=TRUE), "%Y-%m-%d")
    })
    
    
    # USER TABLE
    output$user_table <- renderDT({
      df <- users_r()
      if (nrow(df)==0) return(datatable(data.frame(Message="No users found")))
      df$Actions <- paste0(
        '<button class="btn btn-sm btn-info"
            onclick="Shiny.setInputValue(\'', ns("edit_user"),
        '\', ', df$user_id, ', {priority:\'event\'})">Edit</button> ',
        '<button class="btn btn-sm btn-danger"
            onclick="Shiny.setInputValue(\'', ns("delete_user_start"),
        '\', ', df$user_id, ', {priority:\'event\'})">Delete</button>'
      )
      
      datatable(df, escape=FALSE, options=list(pageLength=10))
    })
    
    
    # ADD USER MODAL ----------------------------------------
    observeEvent(input$add_user, {
      showModal(modalDialog(
        title = "Add New User",
        
        textInput(ns("new_username"), "Username"),
        passwordInput(ns("new_pass"), "Password"),
        
        selectInput(ns("new_role"), "Role",
                    choices = get_enum_values("users","role")),
        selectInput(ns("new_dept"), "Department", choices=get_departments()),
        
        footer = tagList(
          actionButton(ns("create_user"), "Create User", class="btn btn-success"),
          modalButton("Cancel")
        ),
        easyClose = TRUE
      ))
    })
    
    
    # CREATE USER -------------------------------------------
    observeEvent(input$create_user, {
      username <- trimws(input$new_username)
      passwd   <- input$new_pass
      role     <- input$new_role
      dept     <- input$new_dept
      
      if (username=="" || passwd=="" || role=="") {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Missing Fields",
                                       text="Username, Password, and Role are required."))
        return()
      }
      
      if (nchar(passwd) < 6) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Weak Password",
                                       text="Password must be at least 6 characters."))
        return()
      }
      
      if (username %in% users_r()$username) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Duplicate Username",
                                       text="This username already exists."))
        return()
      }
      
      hashed <- if (bcrypt_available) bcrypt::hashpw(passwd)
      else if (sodium_available) sodium::password_store(passwd)
      else passwd
      
      sql <- "INSERT INTO users (username, password_hash, role, department, created_at)
              VALUES (?, ?, ?, ?, NOW())"
      
      tryCatch({
        dbExecute(db_pool, sql, params=list(username, hashed, role, dept))
        removeModal()
        refresh_users()
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="User Created",
                                       text="The user was added successfully."))
      }, error=function(e){
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="DB Error", text=e$message))
      })
    })
    
    
    # EDIT USER MODAL ---------------------------------------
    observeEvent(input$edit_user, {
      uid <- input$edit_user
      row <- users_r()[users_r()$user_id == uid, ]
      if (nrow(row)==0) return()
      
      showModal(modalDialog(
        title = paste("Edit User —", row$username),
        
        hidden(textInput(ns("edit_user_id"), NULL, value=uid)),
        
        textInput(ns("edit_username"), "Username", value=row$username),
        passwordInput(ns("edit_pass"), "New Password (optional)"),
        
        selectInput(ns("edit_role"), "Role",
                    choices=get_enum_values("users","role"),
                    selected=row$role),
        
        selectInput(ns("edit_dept"), "Department",
                    choices=get_departments(),
                    selected=row$department),
        
        footer = tagList(
          actionButton(ns("save_user"), "Save", class="btn btn-primary"),
          modalButton("Close")
        ),
        easyClose = TRUE
      ))
    })
    
    
    # SAVE USER ---------------------------------------------
    observeEvent(input$save_user, {
      uid <- as.integer(input$edit_user_id)
      new_user <- trimws(input$edit_username)
      new_pass <- input$edit_pass
      new_role <- input$edit_role
      new_dept <- input$edit_dept
      
      if (new_user=="" || new_role=="") {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Missing Fields",
                                       text="Username and Role are required."))
        return()
      }
      
      params <- list(new_user, new_role, new_dept)
      pwd_sql <- ""
      
      if (nchar(new_pass) > 0) {
        if (nchar(new_pass) < 6) {
          session$sendCustomMessage("sweetalert",
                                    list(type="error", title="Weak Password",
                                         text="Password must be at least 6 characters."))
          return()
        }
        
        hashed <- if (bcrypt_available) bcrypt::hashpw(new_pass)
        else if (sodium_available) sodium::password_store(new_pass)
        else new_pass
        
        pwd_sql <- ", password_hash = ?"
        params <- c(params, hashed)
      }
      
      params <- c(params, uid)
      
      sql <- paste0("
        UPDATE users SET
          username=?, role=?, department=?", pwd_sql, "
        WHERE user_id=?")
      
      tryCatch({
        dbExecute(db_pool, sql, params=params)
        removeModal()
        refresh_users()
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="Updated",
                                       text="User successfully updated."))
      }, error=function(e){
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="DB Error", text=e$message))
      })
    })
    
    
    # DELETE USER -------------------------------------------
    observeEvent(input$delete_user_start, {
      uid <- input$delete_user_start
      selected_delete_id(uid)
      
      session$sendCustomMessage("sweetalert_confirm", list(
        type="warning",
        title="Confirm Deletion",
        text=paste("Delete user ID:", uid, "?")
      ))
    })
    
    
    observeEvent(input$delete_user_confirm, {
      if (!isTRUE(input$delete_user_confirm)) return()
      
      uid <- selected_delete_id()
      if (is.null(uid)) return()
      
      tryCatch({
        dbExecute(db_pool, "DELETE FROM users WHERE user_id=?", params=list(uid))
        selected_delete_id(NULL)
        refresh_users()
        
        session$sendCustomMessage("sweetalert",
                                  list(type="success", title="Deleted",
                                       text="User successfully removed."))
        
      }, error=function(e){
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="DB Error", text=e$message))
      })
    })
    
  })
}
