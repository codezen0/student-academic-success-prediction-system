# ====================================================================
# MODULE: ADMIN USER MANAGEMENT (CRUD – EDIT ONLY)
# ====================================================================

library(shiny)
library(DT)
library(DBI)
library(digest)

# ===============================
# UI
# ===============================
mod_admin_user_management_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    
    # ===============================
    # STYLES
    # ===============================
    tags$style(HTML("
      .admin-card {
        background: #ffffff;
        border-radius: 10px;
        padding: 20px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.08);
        width: 100%;
      }

      table.dataTable th,
      table.dataTable td {
        vertical-align: middle !important;
        white-space: nowrap;
      }

      .user-action {
        min-width: 90px;
        margin: 2px;
      }
    ")),
    
    div(
      class = "admin-card",
      
      fluidRow(
        column(9, h3("Manage Users")),
        column(3, align = "right",
               actionButton(
                 ns("refresh_users"),
                 "Refresh",
                 icon = icon("sync"),
                 class = "btn btn-outline-primary btn-sm"
               )
        )
      ),
      
      br(),
      DTOutput(ns("tbl_users"))
    )
  )
}

# ===============================
# SERVER
# ===============================
mod_admin_user_management_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    refresh_trigger <- reactiveVal(0)
    
    observeEvent(input$refresh_users, {
      refresh_trigger(refresh_trigger() + 1)
    })
    
    # ===============================
    # LOAD USERS
    # ===============================
    users_data <- reactive({
      refresh_trigger()
      dbGetQuery(db_pool, "
        SELECT 
          user_id,
          name,
          email,
          role,
          department_id,
          is_active
        FROM users
      ")
    })
    
    # ===============================
    # RENDER TABLE
    # ===============================
    output$tbl_users <- renderDT({
      df <- users_data()
      if (nrow(df) == 0) return(datatable(df))
      
      df$status <- ifelse(df$is_active == 1, "Active", "Inactive")
      
      df$actions <- sapply(seq_len(nrow(df)), function(i) {
        uid <- df$user_id[i]
        
        edit_btn <- sprintf(
          '<button class="btn btn-warning btn-sm user-action"
            data-user="%s" data-action="edit">Edit</button>', uid
        )
        
        act_btn <- if (df$is_active[i] == 1) {
          sprintf(
            '<button class="btn btn-danger btn-sm user-action"
              data-user="%s" data-action="deactivate">Deactivate</button>', uid
          )
        } else {
          sprintf(
            '<button class="btn btn-success btn-sm user-action"
              data-user="%s" data-action="activate">Activate</button>', uid
          )
        }
        
        paste(edit_btn, act_btn)
      })
      
      df <- df[, c("user_id", "name", "email", "role", "department_id", "status", "actions")]
      
      datatable(
        df,
        escape = FALSE,
        rownames = FALSE,
        options = list(
          pageLength = 10,
          autoWidth = TRUE,
          scrollX = TRUE,
          columnDefs = list(
            list(orderable = FALSE, targets = 6)
          )
        ),
        callback = JS(sprintf("
          table.on('click', 'button.user-action', function() {
            Shiny.setInputValue('%s', {
              id: $(this).data('user'),
              action: $(this).data('action'),
              nonce: Math.random()
            });
          });
        ", ns("user_action")))
      )
    })
    
    # ===============================
    # HANDLE BUTTON ACTIONS
    # ===============================
    observeEvent(input$user_action, {
      uid <- input$user_action$id
      action <- input$user_action$action
      
      # ---------- EDIT ----------
      if (action == "edit") {
        user <- dbGetQuery(db_pool,
                           sprintf("SELECT email FROM users WHERE user_id = %s", uid))
        
        showModal(modalDialog(
          title = "Edit User",
          textInput(ns("edit_email"), "Email", value = user$email),
          passwordInput(ns("edit_password"), "New Password (leave blank to keep)"),
          footer = tagList(
            modalButton("Cancel"),
            actionButton(ns("save_user"), "Save Changes", class = "btn btn-primary")
          ),
          easyClose = TRUE
        ))
        
        observeEvent(input$save_user, {
          removeModal()
          
          if (nzchar(input$edit_password)) {
            hashed <- digest(input$edit_password, algo = "sha256")
            dbExecute(db_pool, sprintf(
              "UPDATE users SET email='%s', password='%s' WHERE user_id=%s",
              input$edit_email, hashed, uid
            ))
          } else {
            dbExecute(db_pool, sprintf(
              "UPDATE users SET email='%s' WHERE user_id=%s",
              input$edit_email, uid
            ))
          }
          
          showNotification("User updated successfully", type = "message")
          refresh_trigger(refresh_trigger() + 1)
        }, once = TRUE)
      }
      
      # ---------- ACTIVATE / DEACTIVATE ----------
      if (action == "deactivate") {
        dbExecute(db_pool,
                  sprintf("UPDATE users SET is_active = 0 WHERE user_id = %s", uid))
        showNotification("User deactivated", type = "warning")
      }
      
      if (action == "activate") {
        dbExecute(db_pool,
                  sprintf("UPDATE users SET is_active = 1 WHERE user_id = %s", uid))
        showNotification("User activated", type = "message")
      }
      
      refresh_trigger(refresh_trigger() + 1)
    })
  })
}
