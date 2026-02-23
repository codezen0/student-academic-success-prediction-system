# ============================================================
# ui.R — CLEAN, UPDATED, FINAL VERSION
# SASPS SYSTEM — ADMIN + DEAN DASHBOARDS
# ============================================================

library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyalert)

# =============================== 
# Load Modules
# ===============================

# Login
source("R/login.R")

# Admin modules
source("R/admin/mod_admin_user_management.R")
source("R/admin/mod_admin_uploads.R")
source("R/admin/mod_admin_model1_predictions.R")
source("R/admin/mod_admin_model2_predictions.R")

# Dean modules
source("R/dean/mod_dean_predictions.R")

#Adviser module
source("R/adviser/mod_adviser.R")


# ===============================
# Global Dashboard CSS + Theme
# ===============================

dashboard_css_js <- tags$head(
  tags$link(rel="stylesheet", type="text/css", href="css/dashboard.css"),
  
  tags$script(src = "https://cdn.jsdelivr.net/npm/sweetalert2@11"),
  
  # SweetAlert
  
  
  
  # Sidebar Fixed Alignment
  tags$style(HTML("
    .content-wrapper, .right-side {
      margin-left: 240px !important;
      margin-top: 70px !important;
      padding: 25px !important;
    }

    body.sidebar-collapse .content-wrapper,
    body.sidebar-collapse .right-side {
      margin-left: 60px !important;
    }

    #sidebarBackBtn {
      position: fixed;
      top: 70px;
      left: 10px;
      z-index: 9999;
      background: #0073b7;
      color: white;
      padding: 10px 14px;
      border-radius: 50%;
      cursor: pointer;
      display: none;
    }
  "))
)

# ===============================
# ADMIN DASHBOARD
# ===============================

admin_dashboard <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = span("SASPS – Admin", style="font-weight:700;"),
    tags$li(
      class = "dropdown user-menu",
      tags$a(
        href = "#",
        class = "dropdown-toggle",
        `data-toggle` = "dropdown",
        tags$i(class = "fa fa-user-circle fa-2x")
      ),
      tags$ul(
        class = "dropdown-menu",
        style = "width:180px; padding:10px; text-align:center;",
        
        tags$li(
          tags$a(
            href = "#",
            onclick = "Shiny.setInputValue('global_logout_btn', Math.random())",
            style = "color:#dc2626; font-weight:600;",
            icon("sign-out-alt"), " Logout"
          )
        )
      )
    )
  ),
  
  
  dashboardSidebar(
    width = 240,
    sidebarMenu(
      id = "admin_menu",
      
      menuItem("PREDICTIONS", icon = icon("chart-line"), startExpanded = TRUE,
               menuSubItem("Model 1 Prediction Results", tabName="admin_model1"),
               menuSubItem("Model 2 Prediction Results", tabName="admin_model2")
      ),
      
      menuItem("MANAGEMENT", icon = icon("tools"), startExpanded = TRUE,
               menuSubItem("Manage Users", tabName="admin_users"),
               menuSubItem("Upload CSV", tabName="admin_uploads")
      )
      
      
      
      
    )
  ),
  
  dashboardBody(
    dashboard_css_js,
    
    tabItems(
      tabItem("admin_model1", mod_admin_model1_predictions_ui("m1")),
      tabItem("admin_model2", mod_admin_model2_predictions_ui("m2")),
      tabItem("admin_users",  mod_admin_user_management_ui("admin_users_module")),
      tabItem("admin_uploads", mod_admin_uploads_ui("admin_uploads_module"))
    )
  )
)

# ===============================
# DEAN DASHBOARD
# ===============================
# ============================================================
# DEAN DASHBOARD (Same Design as Admin)
# ============================================================

dean_dashboard <- function(user) {
  
  dashboardPage(
    skin = "blue",
    
    dashboardHeader(
      title = span("SASPS – Dean", style="font-weight:700;"),
      
      tags$li(
        class = "dropdown user-menu",
        tags$a(
          href = "#",
          class = "dropdown-toggle",
          `data-toggle` = "dropdown",
          tags$i(class = "fa fa-user-circle fa-2x")
        ),
        tags$ul(
          class = "dropdown-menu",
          style = "width:180px; padding:10px; text-align:center;",
          
          tags$li(
            tags$a(
              href = "#",
              onclick = "Shiny.setInputValue('global_logout_btn', Math.random())",
              style = "color:#dc2626; font-weight:600;",
              icon("sign-out-alt"), " Logout"
            )
          )
        )
      )
    ),
    
    dashboardSidebar(
      width = 240,
      sidebarMenu(
        id = "dean_menu",
        
        menuItem("PREDICTIONS", icon=icon("chart-line"), startExpanded = TRUE,
                 menuSubItem("Prediction Results", tabName="dean_predictions"))
      )
    ),
    
    dashboardBody(
      dashboard_css_js,
      
      tabItems(
        tabItem("dean_predictions",
                mod_dean_predictions_ui("dean_pred"))
      )
    )
  )
}

# ===============================
# ADVISER DASHBOARD
# ===============================
# ============================================================
# ADVISER DASHBOARD (Same Design as Admin and Dean)
# ============================================================

adviser_dashboard <- function(user) {
  
  dashboardPage(
    skin = "blue",
    
    dashboardHeader(
      title = span("SASPS – Adviser", style="font-weight:700;"),
      
      tags$li(
        class = "dropdown user-menu",
        tags$a(
          href = "#",
          class = "dropdown-toggle",
          `data-toggle` = "dropdown",
          tags$i(class = "fa fa-user-circle fa-2x")
        ),
        tags$ul(
          class = "dropdown-menu",
          style = "width:180px; padding:10px; text-align:center;",
          
          tags$li(
            tags$a(
              href = "#",
              onclick = "Shiny.setInputValue('global_logout_btn', Math.random())",
              style = "color:#dc2626; font-weight:600;",
              icon("sign-out-alt"), " Logout"
            )
          )
        )
      )
    ),
    
    dashboardSidebar(
      width = 240,
      sidebarMenu(
        id = "adviser_menu",
        
        menuItem("PREDICTIONS", icon=icon("chart-line"), startExpanded = TRUE,
                 menuSubItem("Student Predictions & Progress", tabName="adviser_predictions"))
      )
    ),
    
    dashboardBody(
      dashboard_css_js,
      
      tabItems(
        tabItem("adviser_predictions",
                mod_adviser_predictions_ui("adviser_pred"))
      )
    )
  )
}






# ===============================
# MAIN UI ROUTER
# ===============================

ui <- fluidPage(
  useShinyjs(),
  
  useShinyalert(),
  
  tags$head(
    tags$script(src = "https://cdn.jsdelivr.net/npm/sweetalert2@11"),
    
    tags$script(HTML("
      Shiny.addCustomMessageHandler('sweetalert', function(msg) {
        Swal.fire({
          icon: msg.type,
          title: msg.title,
          text: msg.text,
          timer: msg.timer || 2500,
          showConfirmButton: msg.showConfirmButton !== false
        });
      });
    ")),
  ),
  
  div(id="sidebarBackBtn", icon("arrow-right")),
  
  div(class="sasps-app",
      uiOutput("main_ui")
  )
)
