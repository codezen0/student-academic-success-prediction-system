# ================================
# Authentication Logic (no module)
# ================================

mod_auth_server <- function(input, output, session, users_db) {
  
  logged_in <- reactiveVal(FALSE)
  user_role <- reactiveVal(NULL)
  
  observeEvent(input$`auth-login-btn`, {
    user <- input$`auth-user`
    pass <- input$`auth-pass`
    
    if (user %in% users_db$username) {
      index <- match(user, users_db$username)
      
      if (pass == users_db$password[index]) {
        logged_in(TRUE)
        user_role(users_db$role[index])
        output$`auth-msg` <- renderText("")
      } else {
        output$`auth-msg` <- renderText("Incorrect password.")
      }
      
    } else {
      output$`auth-msg` <- renderText("User not found.")
    }
  })
  
  return(list(
    logged_in = logged_in,
    role = user_role
  ))
}
