# UI ---------------------------------------------------------------------------

ui <- dashboardPage(
  skin = "green",
  
  ## HEADER ---------------------------------------------------------------------
  
  dashboardHeader(
    title = "DIG Trial",
    titleWidth = 230,
    # Add buttons for ABOUT, PATIENTS & OUTCOMES in the header
    tags$li(class = "dropdown", actionLink("about", "ABOUT", icon = icon("circle-info"), class = "header-nav",
                                           style = "color: white; background-color: #008d4c; border: 2px solid #00a65a; border-radius: 4px;  margin: 8px 4px; padding: 5px 12px;")),
    tags$li(class = "dropdown", actionLink("patients", "PATIENTS", icon = icon("user"), class = "header-nav",
                                           style = "color: white; background-color:#008d4c; border: 2px solid #00a65a; border-radius: 4px;  margin: 8px 4px; padding: 5px 12px;")),
    tags$li(class = "dropdown", actionLink("Outcomes", "OUTCOMES", icon = icon("ambulance"), class = "header-nav",
                                           style = "color: white; background-color: #008d4c;border: 2px solid #00a65a; border-radius: 4px;  margin: 8px 4px; padding: 5px 12px;")),
    
    dropdownMenu(
      type = "notifications", 
      headerText = strong("APP NAVIGATION"), 
      icon = icon("question"), 
      badgeStatus = NULL,
      notificationItem(
        text = "Use top buttons to switch pages",
        icon = icon("bars")
      ),
      notificationItem(
        text = "Use sidebar menu to filter patients",
        icon = icon("filter")
      ),
      notificationItem(
        text = "Pick a demographic in PATIENTS page",
        icon = icon("users")
      ),
      notificationItem(
        text = "Pick an event in OUTCOMES page",
        icon = icon("user-doctor")
      ),
      notificationItem(
        text = "Hover over interactive plots for details",
        icon = icon("hand-pointer")
      )
    ),
    tags$li(
      a(
        icon("github", class = "fa-lg"),
        href = "https://github.com/CeirePlace/hds5105_shiny_app.git",
        title = "",
        style = "color: #24292f;"
      ),
      class = "dropdown"
    )
  ),
  
  ## SIDEBAR --------------------------------------------------------------------
  # Shiny dashboard sidebar
  dashboardSidebar(
    # Wrapper div so the filter menus can be targeted for resetting
    div(id = "filters",
        sidebarMenu(na_checkbox,
                    demographics_menu,
                    medical_hx_menu,
                    medication_menu)
        ),
    # Centers the reset button in the sidebar
    div(style = "display: flex; justify-content: center;",
        # Reset Filters button
        actionButton(inputId = "reset_filters",
                   label = "Reset Filters",
                   style = "color: white; background-color: #008d4c;"
                   ))
    ),
  
  ## BODY -----------------------------------------------------------------------
  dashboardBody(
    shinyjs::useShinyjs(),
    
    # Keep title bar and sidebar fixed in place when scrolling, 
    # and change colour of header buttons when hovering over them
    # Reset filters button - margins set to 0 to enable centering
    tags$head(
      # fix header and side bar in place, darken header buttons when hovering over them
      # make grey are as long as the screen and fix background to grey colour
    tags$style(HTML("
      .main-header { position: fixed; width: 100%; z-index: 1030; }
      .main-sidebar { position: fixed; height: 100vh; overflow-y: auto; }
      .content-wrapper { padding-top: 50px; min-height: 100vh !important; } 
      .wrapper { height: auto !important; min-height: 100vh; }
      html, body, .wrapper {background-color: #ecf0f5 !important; } 
      .header-nav:hover { background-color: #007a42 !important; } 
      #reset_filters { margin-left: 0; margin-right: 0; }
    ")),
    # Custom CSS to style the slider
    tags$style(HTML("
    #filters .irs-bar {
    background-color: #008d4c;
    border-top-color: white;
    border-bottom-color: white;
    }
    #filters .irs-from, #filters .irs-to, #filters .irs-single {
    background-color: #008d4c;
    }
    #filters .irs-handle {
    background-color: #008d4c;
    border-color: white;
    }
                    "))
    ),
    
    # Three boxes with Number of patients, number (%) who died & hospitalised (all-causes)
    fluidRow(
      valueBoxOutput("n_box", width = 4),
      valueBoxOutput("death_box", width = 4),
      valueBoxOutput("hosp_box", width = 4)
    ),
    br(),
    # Two hidden tabs (making the three buttons in the header switch between pages)
    tabsetPanel(id= "view", type = "hidden",
                about_view,
                patients_view,
                outcome_view
    )
  )
)
    
    
                