# ============================================================
# server.R — CLEAN, FINAL VERSION
# SASPS — Admin & Dean Dashboards
# ============================================================

library(shiny)
library(shinyjs)
library(pool)
library(DBI)

# Load Global Config + UI
source("global.R")
source("ui.R")

# Load Modules
source("R/login.R")

# Admin modules
source("R/admin/mod_admin_user_management.R")
source("R/admin/mod_admin_uploads.R")
source("R/admin/mod_admin_model1_predictions.R")
source("R/admin/mod_admin_model2_predictions.R")

# Dean module
source("R/dean/mod_dean_predictions.R")

#homepage module
source("R/homepage.R")

#adviser module
source("R/adviser/mod_adviser.R")


# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  useShinyjs()
  
  show_homepage <- reactiveVal(TRUE)
  go_to_dashboard <- reactiveVal(FALSE)
  user_info       <- reactiveVal(NULL)
  
  
  # ------------------------------------------------------------
  # MAIN UI ROUTER
  # ------------------------------------------------------------
  output$main_ui <- renderUI({
    
    # HOMEPAGE (Full Screen, No Dashboard)
    if (show_homepage() && !isTRUE(go_to_dashboard())) {
      session$sendCustomMessage("restoreScroll", list())
      return(
        fluidPage(
          mod_homepage_ui("homepage_module")
        )
      )
    }
    
    # LOGIN PAGE (Full Screen)
    if (!isTRUE(go_to_dashboard())) {
      return(
        fluidPage(
          login_ui("login_module")
        )
      )
    }
    
    #DASHBOARD (Only after login)
    u <- user_info()
    if (is.null(u)) return(login_ui("login_module"))
    
    if (isTRUE(u$is_admin)) {
      return(admin_dashboard)
    } else if (tolower(u$role) == "adviser") {
      return(adviser_dashboard())
    } else {
      return(dean_dashboard())
    }
  })
  
  

  mod_homepage_server("homepage_module", function(show) {
    show_homepage(FALSE)   # hides homepage → shows login
  })
  
  # ------------------------------------------------------------
  # LOGIN MODULE
  # ------------------------------------------------------------
  login_server(
    id = "login_module",
    go_to_dashboard = go_to_dashboard,
    user_info = user_info,
    show_homepage = show_homepage
  )
  
  
  
  
  
  
  
  # ------------------------------------------------------------
  # STORE LOGGED-IN USER ID FOR ALL MODULES
  # ------------------------------------------------------------
  observeEvent(user_info(), {
    u <- user_info()
    if (!is.null(u) && !is.null(u$id)) {
      session$userData$user_id <- u$id
      message("🔑 Active User ID:", u$id)
    }
  })
  
  
  # ------------------------------------------------------------
  # DEAN MODULES (Non-admin, Non-adviser)
  # ------------------------------------------------------------
  observeEvent(go_to_dashboard(), {
    req(go_to_dashboard())
    u <- user_info()
    req(u)
    
    if (!u$is_admin && tolower(u$role) != "adviser") {
      mod_dean_predictions_server("dean_pred", db_pool, user_info = user_info)
    }
  })
  
  # ------------------------------------------------------------
  # ADVISER MODULES
  # ------------------------------------------------------------
  observeEvent(go_to_dashboard(), {
    req(go_to_dashboard())
    u <- user_info()
    req(u)
    
    if (tolower(u$role) == "adviser") {
      mod_adviser_predictions_server("adviser_pred", db_pool, user_info = user_info)
    }
  })
  
  
  # ------------------------------------------------------------
  # ADMIN MODULES
  # ------------------------------------------------------------
  observeEvent(go_to_dashboard(), {
    req(go_to_dashboard())
    u <- user_info()
    req(u)
    
    if (u$is_admin) {
      
      # Model 1 Predictions (No GWA)
      mod_admin_model1_predictions_server("m1", db_pool)
      
      
      # Model 2 Predictions (With GWA)
      mod_admin_model2_predictions_server("m2", db_pool)
      
      # User Management
      mod_admin_user_management_server("admin_users_module", db_pool)
      
      # CSV Upload Page
      mod_admin_uploads_server("admin_uploads_module", db_pool)
    }
  })
  
  
  # ------------------------------------------------------------
  # LOGOUT HANDLER
  # ------------------------------------------------------------
  observeEvent(input$global_logout_btn, {
    
    # Clear session values
    user_info(NULL)
    go_to_dashboard(FALSE)
    session$userData$user_id <- NULL
    
    # Log
    log_event("INFO", "User logged out")
    
    # SweetAlert notify
    session$sendCustomMessage("sweetalert", list(
      type="info",
      title="Logged out",
      text="You have been signed out."
    ))
    
    # Reset login
    shinyjs::reset("login_module")
    
    # Reload UI
    session$reload()
  })
  
}

# ============================================================
# END SERVER
# ============================================================
