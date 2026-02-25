# ============================================================
# LOGIN UI
# ============================================================

login_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    shinyjs::useShinyjs(),
    
    tags$head(
      tags$link(rel="stylesheet", type="text/css", href="css/styles.css"),
      tags$script(src="js/script.js"),
      
      tags$style(HTML("
  #sidebarBackBtn { 
    display: none !important; 
  }

  /* Back to Homepage Button Styling */
 .back-home-btn {
  background: white !important;
  color: #2563eb !important;
  border: 2px solid #2563eb !important;
  padding: 10px 22px !important;
  border-radius: 10px !important;

  font-size: 15px !important;
  font-weight: 700 !important;

  cursor: pointer;
  transition: 0.25s ease !important;
}

.back-home-btn:hover {
  background: #2563eb !important;
  color: white !important;
  transform: translateY(-2px);
}

.back-home-btn:active {
  transform: scale(0.96);
}

")),
      
      
    
      
      
      
      # FIX: Add javascript toggle handler
      tags$script(HTML("
          Shiny.addCustomMessageHandler('togglePwd', function(message) {
              var field = document.getElementById(message.id);
              if (!field) return;
              field.type = message.show ? 'text' : 'password';
          });
      "))
    ),
    
    div(class = "login-wrapper",
        
        div(class = "login-card",
            
            tags$img(src="images/logo.png", class="login-logo"),
            
            h2("STUDENT SUCCESS PREDICTION SYSTEM"),
            
            div(class="form-group",
                tags$label("EMAIL"),
                textInput(
                  ns("email"),
                  label = NULL,
                  placeholder = "Enter Email"
                )
            ),
            
            div(class="form-group",
                tags$label("PASSWORD"),
                passwordInput(
                  ns("password"),
                  label = NULL,
                  placeholder = "Enter Password"
                )
            ),
            
            div(class="login-options",
                div(
                  tags$input(id=ns("show_password"), type="checkbox"),
                  tags$label(`for`=ns("show_password"), " Show Password")
                )
            ),
            
            tags$button(
              id = ns("login_btn"),
              class="btn-login action-button",
              HTML("<ion-icon name='log-in-outline'></ion-icon> Login")
            ),
            
            br(),
            
            div(
              style = "text-align:center; margin-bottom:20px;",
              actionButton(
                ns("back_home"),
                "<< Back to Homepage",
                class = "back-home-btn"
              )
            )
            
            
        )
    )
  )
}

# ============================================================
# SERVER
# ============================================================


login_server <- function(id, go_to_dashboard, user_info, show_homepage){
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    auth <- get("authenticate_user", envir = .GlobalEnv)
    
    # Show password handler
    observeEvent(input$show_password, {
      session$sendCustomMessage("togglePwd", list(
        id = ns("password"),
        show = input$show_password
      ))
    })
    
    observeEvent(input$back_home, {
      show_homepage(TRUE)
      go_to_dashboard(FALSE)   # ← THIS restores the homepage navbar
      user_info(NULL)          # ← Optional: fully logout state
    })
    
    
    
    
    observeEvent(input$login_btn, {
      
      email <- trimws(input$email)
      password <- trimws(input$password)
      
      # -----------------------------
      # VALIDATION
      # -----------------------------
      if (is.null(email) || email == "" || is.null(password) || password == "") {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Missing Fields",
                                       text="Please enter your email and password.")
        )
        return()
      }
      
      # -----------------------------
      # AUTHENTICATION
      # -----------------------------
      res <- auth(email, password)
      
      # SAFETY CHECK — cannot cause missing TRUE/FALSE error
      if (is.null(res) || is.null(res$success) || !res$success) {
        
        message <- "Incorrect password."
        if (!is.null(res$reason) && res$reason == "not_found") {
          message <- "Account not found."
        }
        
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Login Failed", text=message)
        )
        
        return()  # ← PREVENT using res$user if authentication failed
      }
      
      # -----------------------------
      # SUCCESS — USER EXISTS
      # -----------------------------
      user <- res$user
      
      # another safety check
      if (is.null(user)) {
        session$sendCustomMessage("sweetalert",
                                  list(type="error", title="Login Error", text="Unexpected login error.")
        )
        return()
      }
      
      # set reactive user info
      user_info(user)
      go_to_dashboard(TRUE)
      
      # ROLE MESSAGE
      role_msg <- if (user$is_admin) "Admin" else if (tolower(user$role) == "adviser") "Adviser" else paste("Dean –", user$department)
      
      dept_label <- if (isTRUE(res$user$is_admin)) {
        "Admin"
      } else if (tolower(res$user$role) == "adviser") {
        "Adviser"
      } else {
        paste("Dean –", res$user$department_name)
      }
      
      session$sendCustomMessage("sweetalert",
                                list(
                                  type  = "success",
                                  title = dept_label,
                                  text  = paste("Logged in as:", res$user$email)
                                )
      )
      
      
    })
    
  })
}




