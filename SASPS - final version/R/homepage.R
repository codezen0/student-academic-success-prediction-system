# =========================
# HOMEPAGE UI
# =========================
mod_homepage_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Dynamic content (home / about / features / help)
    uiOutput(ns("dynamic_homepage")),
    
    # JS helpers
    tags$script(HTML("
      Shiny.addCustomMessageHandler('restoreScroll', function(msg) {
        document.body.style.overflow = 'auto';
        document.documentElement.style.overflow = 'auto';
      });
    ")),
    
    # Global CSS
    tags$style(HTML("
      body { background: #f3f4f6; font-family: 'Inter', sans-serif; }
      html, body { overflow: auto !important; height: auto !important; }

      /* ================= NAVBAR ================= */
      .top-nav {
        width: 100%;
        padding: 18px 40px;
        background: white;
        display: flex;
        align-items: center;
        justify-content: space-between;
        border-bottom: 1px solid #e5e7eb;
        position: fixed;
        top: 0;
        left: 0;
        z-index: 9999;
      }

      .nav-title {
        font-size: 24px;
        font-weight: 800;
        color: #1e3a8a;
      }

      .nav-links {
        display: flex;
        gap: 22px;
        font-size: 16px;
        font-weight: 700;
      }

      .nav-link {
        cursor: pointer;
        color: #4b5563;
        transition: 0.2s ease;
        padding-bottom: 3px;
      }

      .nav-link:hover {
        color: #2563eb;
        transform: translateY(-2px);
      }

      .nav-link-active {
        color: #2563eb;
        border-bottom: 2px solid #2563eb;
      }

      .nav-btn {
        padding: 10px 20px;
        border-radius: 10px;
        border: 2px solid #2563eb;
        color: #2563eb;
        background: white;
        font-weight: 700;
        cursor: pointer;
        transition: 0.25s;
      }
      .nav-btn:hover { background: #2563eb; color: white; }

      /* ============== PAGE LAYOUT ============== */
      .page-section {
        padding: 150px 40px 50px 40px; /* space under fixed nav */
        animation: fadeIn 0.35s ease;
      }

      .page-title {
        font-size: 40px;
        font-weight: 900;
        color: #1e3a8a;
        margin-bottom: 6px;
      }

      .page-subtitle {
        font-size: 18px;
        color: #6b7280;
        margin-bottom: 30px;
      }

      /* ============== HERO (HOME) ============== */
      .hero-section {
        background: linear-gradient(135deg, #2563eb, #1e3a8a);
        padding: 90px 60px;
        color: white;
        border-radius: 20px;
        box-shadow: 0 10px 25px rgba(0,0,0,0.15);
        display: flex;
        justify-content: space-between;
        align-items: center;
      }

      .hero-left { width: 55%; }

      .hero-title {
        font-size: 46px;
        font-weight: 900;
        line-height: 1.2;
      }

      .hero-subtitle {
        font-size: 20px;
        opacity: 0.9;
        margin-top: 15px;
        margin-bottom: 30px;
      }

      .hero-btn {
        background: #10b981;
        padding: 16px 32px;
        border-radius: 12px;
        color: white;
        border: none;
        font-size: 18px;
        font-weight: 700;
        cursor: pointer;
        transition: 0.3s;
      }
      .hero-btn:hover { background: #059669; transform: translateY(-2px); }

      .hero-right { width: 40%; text-align: center; }
      .hero-graphic {
        width: 100%;
        max-width: 380px;
        filter: drop-shadow(0 12px 20px rgba(0,0,0,0.25));
      }

      /* ============== HOME INFO CARDS ============== */
      .info-section {
        margin-top: 40px;
        display: grid;
        grid-template-columns: repeat(3, 1fr);
        gap: 25px;
      }

      .info-card {
        background: white;
        padding: 25px;
        border-radius: 16px;
        box-shadow: 0 4px 14px rgba(0,0,0,0.08);
        text-align: center;
        transition: 0.3s ease;
      }

      .info-card:hover { transform: translateY(-6px); }

      .info-icon {
        font-size: 42px;
        color: #2563eb;
        margin-bottom: 12px;
      }

      .info-title {
        font-size: 20px;
        font-weight: 700;
        color: #1e3a8a;
      }

      .info-text {
        margin-top: 10px;
        color: #4b5563;
        font-size: 15px;
      }

      /* ============== MAIN CONTENT CARD (ABOUT/FEATURES/HELP) ============== */
      .main-card {
        background: white;
        padding: 40px 50px;
        border-radius: 20px;
        box-shadow: 0 6px 20px rgba(0,0,0,0.08);
        margin-bottom: 35px;
      }

      .main-card-text {
        font-size: 18px;
        line-height: 1.75;
        color: #4b5563;
        margin-bottom: 16px;
      }

      /* ============== SECTION FEATURE / HELP CARDS ============== */
      .info-card-full {
        background: white;
        padding: 25px;
        border-radius: 16px;
        box-shadow: 0 4px 14px rgba(0,0,0,0.08);
        text-align: center;
        margin-bottom: 20px;
        transition: 0.3s ease;
      }

      .info-card-full:hover { transform: translateY(-5px); }

      .info-card-icon {
        font-size: 30px;
        color: #2563eb;
        margin-bottom: 8px;
      }

      .info-card-title {
        font-size: 20px;
        font-weight: 800;
        color: #1e3a8a;
        margin-bottom: 6px;
      }

      .info-card-text {
        color: #4b5563;
        font-size: 16px;
        max-width: 750px;
        margin: 0 auto;
      }

      /* Back button */
      .page-back-btn {
        background: white;
        border: 2px solid #2563eb;
        padding: 10px 18px;
        border-radius: 10px;
        font-weight: 700;
        color: #2563eb;
        margin-top: 25px;
      }
      .page-back-btn:hover { background: #2563eb; color: white; }

      /* ============== FOOTER (ALL PAGES) ============== */
      .homepage-footer {
        text-align: center;
        padding: 20px 10px 30px 10px;
        margin-top: 40px;
        color: #6b7280;
        font-size: 14px;
      }

      @keyframes fadeIn {
        from { opacity: 0; transform: translateY(10px); }
        to   { opacity: 1; transform: translateY(0); }
      }
    "))
  )
}

mod_homepage_server <- function(id, show_login_page) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # which page: 'home' | 'about' | 'features' | 'help'
    page_state <- reactiveVal("home")
    
    # -------- navigation events --------
    observeEvent(input$start_login,   { show_login_page(TRUE) })
    observeEvent(input$about_link,    { page_state("about") })
    observeEvent(input$features_link, { page_state("features") })
    observeEvent(input$help_link,     { page_state("help") })
    observeEvent(input$back_home,     { page_state("home") })
    
    # -------- small helpers --------
    nav_bar <- function(active = "home") {
      div(
        class = "top-nav",
        div(class = "nav-title", "SASPS"),
        div(
          class = "nav-links",
          tags$span(
            class = paste("nav-link", if (active == "about") "nav-link-active"),
            actionLink(ns("about_link"), label = "About", labelStyle = "color:inherit; text-decoration:none;")
          ),
          tags$span(
            class = paste("nav-link", if (active == "features") "nav-link-active"),
            actionLink(ns("features_link"), label = "Features", labelStyle = "color:inherit; text-decoration:none;")
          ),
          tags$span(
            class = paste("nav-link", if (active == "help") "nav-link-active"),
            actionLink(ns("help_link"), label = "Help", labelStyle = "color:inherit; text-decoration:none;")
          )
        ),
        actionButton(ns("start_login"), "Login", class = "nav-btn")
      )
    }
    
    footer_block <- div(
      class = "homepage-footer",
      "© ", format(Sys.Date(), "%Y"),
      "  Student Academic Success Prediction System — All Rights Reserved."
    )
    
    # -------- HOME PAGE --------
    homepage_main_ui <- tagList(
      nav_bar("home"),
      div(
        class = "page-section",
        div(
          class = "hero-section",
          div(
            class = "hero-left",
            h1(class = "hero-title",
               "Predict Student Success.\nImprove Academic Outcomes."
            ),
            p(class = "hero-subtitle",
              "A machine learning platform that helps universities forecast student performance, identify at-risk learners early, and support data-driven interventions."
            ),
           # actionButton(ns("start_login"), "View Prediction Dashboard", class = "hero-btn")
          ),
          div(
            class = "hero-right",
            tags$img(src = "images/logo.png", class = "hero-graphic")
          )
        ),
        div(
          class = "info-section",
          div(
            class = "info-card",
            tags$i(class = "fa fa-graduation-cap info-icon"),
            div(class = "info-title", "Predict Student Success"),
            div(class = "info-text",
                "Analyze academic history and identify which students may need intervention.")
          ),
          div(
            class = "info-card",
            tags$i(class = "fa fa-chart-line info-icon"),
            div(class = "info-title", "Track Academic Trends"),
            div(class = "info-text",
                "Visualize patterns across programs, year levels, semesters, and more.")
          ),
          div(
            class = "info-card",
            tags$i(class = "fa fa-users info-icon"),
            div(class = "info-title", "Support Data-Driven Decisions"),
            div(class = "info-text",
                "Equip administrators with insights to enhance student outcomes.")
          )
        ),
        footer_block
      )
    )
    
    # -------- ABOUT PAGE --------
    about_page <- tagList(
      nav_bar("about"),
      div(
        class = "page-section",
        h1(class = "page-title", "About SASPS"),
        div(class = "page-subtitle", "The story and purpose behind the system."),
        
        div(
          class = "main-card",
          p(class = "main-card-text",
            "The Student Academic Success Prediction System (SASPS) is an AI-driven platform developed to help universities forecast academic performance, identify at-risk students early, and support strategic interventions across departments."
          ),
          p(class = "main-card-text",
            "By combining machine learning models with real student data such as entrance exam results, senior high grades, socio-economic indicators, and academic history SASPS provides actionable insights that empower data-driven decision making."
          )
        ),
        
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-brain info-card-icon"),
          div(class = "info-card-title", "AI-Powered Prediction"),
          div(class = "info-card-text",
              "Uses machine learning models to evaluate student performance patterns and forecast risk.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-user-shield info-card-icon"),
          div(class = "info-card-title", "Student Risk Analysis"),
          div(class = "info-card-text",
              "Automatically lists at-risk students to support early intervention and mentoring.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-chart-area info-card-icon"),
          div(class = "info-card-title", "Program Performance Insights"),
          div(class = "info-card-text",
              "Provides analytics across courses, programs, and year levels to aid institutional planning.")
        ),
        
        actionButton(ns("back_home"), "<< Back", class = "page-back-btn"),
        footer_block
      )
    )
    
    # -------- FEATURES PAGE --------
    features_page <- tagList(
      nav_bar("features"),
      div(
        class = "page-section",
        h1(class = "page-title", "Features"),
        div(class = "page-subtitle", "Key capabilities of the Student Academic Success Prediction System."),
        
        div(
          class = "main-card",
          p(class = "main-card-text",
            "SASPS integrates data management, predictive modeling, and visual analytics to give administrators a complete view of student performance. Each feature is designed to fit into existing academic workflows and support evidence-based decisions."
          )
        ),
        
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-cogs info-card-icon"),
          div(class = "info-card-title", "Model 1 & Model 2 Predictions"),
          div(class = "info-card-text",
              "Separate prediction pipelines for incoming students (no GWA) and continuing students (with GWA), allowing more accurate risk profiling for each stage.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-database info-card-icon"),
          div(class = "info-card-title", "CSV Upload & Training"),
          div(class = "info-card-text",
              "Administrators can upload student records, train decision-tree models, and view evaluation metrics such as accuracy, precision, recall, and F1.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-chart-pie info-card-icon"),
          div(class = "info-card-title", "Interactive Dashboards"),
          div(class = "info-card-text",
              "Visual charts for program distribution, year-level breakdowns, semester trends, and risk status summaries help users quickly spot patterns.")
        ),
        
        actionButton(ns("back_home"), "<< Back", class = "page-back-btn"),
        footer_block
      )
    )
    
    # -------- HELP PAGE --------
    help_page <- tagList(
      nav_bar("help"),
      div(
        class = "page-section",
        h1(class = "page-title", "Help & Support"),
        div(class = "page-subtitle", "Quick guidance for using the prediction system."),
        
        div(
          class = "main-card",
          p(class = "main-card-text",
            "This section gives a quick overview of how to use the system effectively. For detailed instructions, your documentation or user manual can expand on each topic shown here."
          )
        ),
        
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-question-circle info-card-icon"),
          div(class = "info-card-title", "Reading Predictions"),
          div(class = "info-card-text",
              "Use the PASS / AT-RISK classifications together with program, year level, and GWA to decide what kind of academic support or follow-up is needed.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-upload info-card-icon"),
          div(class = "info-card-title", "Uploading Student Data"),
          div(class = "info-card-text",
              "Prepare CSV files following the required column format. After upload, preview the data and fix missing or invalid values before training or predicting.")
        ),
        div(
          class = "info-card-full",
          tags$i(class = "fa fa-user-cog info-card-icon"),
          div(class = "info-card-title", "Managing Users"),
          div(class = "info-card-text",
              "Admin users can manage accounts, assign roles (Admin / Dean), and control who can train models, upload data, or view department-wide results.")
        ),
        
        actionButton(ns("back_home"), "<< Back", class = "page-back-btn"),
        footer_block
      )
    )
    
    # -------- RENDER SELECTED PAGE --------
    output$dynamic_homepage <- renderUI({
      switch(
        page_state(),
        "home"     = homepage_main_ui,
        "about"    = about_page,
        "features" = features_page,
        "help"     = help_page
      )
    })
  })
}
