# ========================================
# mod_admin.R  (UPDATED FOR NEW SCHEMA)
# Admin panel: Dashboard + User Management
# ========================================

library(shiny)
library(DT)
library(shinydashboard)

mod_admin_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidPage(
      h2("Admin Panel", class = "dash-title"),
      br(),
      
      tabsetPanel(
        id = ns("admin_tabs"),
        
        # =============================
        # DASHBOARD TAB
        # =============================
        tabPanel("Dashboard", value = "dashboard",
                 br(),
                 mod_admin_dashboard_ui(ns("admin_dash"))
        ),
        
        # =============================
        # USER MANAGEMENT TAB
        # =============================
        tabPanel("Users", value = "users",
                 br(),
                 mod_admin_users_ui(ns("admin_users"))
        )
      )
    )
  )
}

# ========================================
# SERVER MODULE
# ========================================

mod_admin_server <- function(id, db_pool) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # --------------------------------
    # ADMIN DASHBOARD MODULE
    # --------------------------------
    mod_admin_dashboard_server(
      id = "admin_dash",
      db_pool = db_pool
    )
    
    # --------------------------------
    # USER MANAGEMENT MODULE
    # --------------------------------
    mod_admin_users_server(
      id = "admin_users",
      db_pool = db_pool
    )
    
  })
}
