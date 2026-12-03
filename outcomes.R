# UI --------------------------------------------------------------- 
outcome_view <- tabPanelBody("outcome_view",
                 # Add box for filtering event outcome and treatment arm            
                 fluidRow(
                   box(
                     background = "olive",
                     width = 12,
                     column(width=6,
                            # select between death, CVD hosp and WHF hosp (using drop-down)
                            selectInput("patient_outcomes", "Select Patient Event",
                                        c("Death" = "DEATH",
                                          "Cardiovascular Disease Hospitalisation" = "CVD",
                                          "Worsening Heart Failure Hospitalisation" = "WHF"),
                                        width = "100%")),
                     column(width=6,
                            # select treatment arm between treatment and placebo (using check-box)
                            prettyCheckboxGroup("select_group", 
                                                label = "Treatment group:",
                                                choices = c("Placebo", "Treatment"),
                                                selected = c("Placebo", "Treatment"),
                                                inline = TRUE,
                                                status = "primary",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")))
                   )
                 ),
                 
                 fluidRow(
                   # 2 boxes side by side of Risk of event and time to event by treatment arm
                   # Using uiOutput so that the box colour (status) changes when the event changes
                   # between death (status = "danger") and hospitalisation (status = "warning")
                   column(width = 6, uiOutput("plot_event_ui")),
                   column(width = 6, uiOutput("plot_KMcurves_ui"))
                 )
    )

# SERVER -----------------------------------------------------------------------
outcomes_server <- function(input, output, session, data) {
  
  observeEvent(input$select_group, {
    if(length(input$select_group) == 0) {
      updatePrettyCheckboxGroup(
        session = session,
        inputId = "select_group",
        selected = c("Placebo", "Treatment")
      )
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  # Survival model (patients at risk and deaths each month)
  surv_df <- reactive({
    df <- data()
    # Generate message when no patients are selected
    validate(need(nrow(df) > 0, "No patients match the current filters."))
    # Event = Death or CVD hosp or WHF hosp
    event <- input$patient_outcomes
    time_to_event <- paste0(event, "_month")
    surv <- survfit(Surv(df[[time_to_event]], df[[event]] == "Yes")~TRTMT, data = df)
    surv_summary <- summary(surv, times = 0:59)
    # If only one arm is selected survfit has no strata, so add group name manually
    groups <- if(is.null(surv_summary$strata)) {
      rep(paste0("TRTMT=", unique(df$TRTMT)), length(surv_summary$time))
    } else {
      surv_summary$strata
    }
    data.frame(Group = groups,
               Time_months = surv_summary$time, 
               Number_at_risk = surv_summary$n.risk, 
               Number_of_events = surv_summary$n.event)
    })
  
  # Monthly risk of death = deaths in that month / patients at risk at the start of the month
  # Adding hover for more options in the interactive plot
  surv.df <- reactive({
    surv_df() %>% mutate(Group = factor(Group, levels = c("TRTMT=Placebo", "TRTMT=Treatment"), 
                                        labels = c("Placebo", "Treatment")),
                         Monthly_risk = Number_of_events/Number_at_risk,
                         hover = paste0(Group,
                                        "<br>Month: ", Time_months,
                                        "<br>Patients at risk: ", Number_at_risk,
                                        "<br>Events: ", Number_of_events,
                                        "<br>Monthly risk: ", round(Monthly_risk, 4)))
    })
  

  
  # Time to event Table
  # Creating two tables in the time to event table tab (above each other) 
  event_table <- reactive({
    req(input$select_group)
    # Instead of getting an error, generate a message when the table can't be created
    validate(need(length(input$select_group) == 2,
                  "Select both Placebo and Treatment to compare the groups."))
    
    event <- input$patient_outcomes
    # Create Table 1: a summary table of events by treatment arm 
    # including number of patients, number (and percentage) who had the event 
    table1 <- data() %>% filter(TRTMT %in% input$select_group) %>%
      group_by(TRTMT) %>%
      summarise(Patients=n(), 
                Events = sum(.data[[event]] == "Yes")) %>%
      mutate(`% with event` = paste0(round((Events/Patients)*100,1), "%")) %>%
      rename(Treatment = TRTMT)
    
    # Add message when not enough patients are selecred for the table to work
    validate(need(nrow(table1) == 2, 
                   "Not enough patients in both groups to compare. Try widening the filters"))
    # Create Table 2: the stats table, risk difference (Treatment - placebo) + chisquare p-value
    # Risk Difference
    df <- table1 %>% mutate(prop_event = Events/Patients)
    
    rd <- df$prop_event[2] - df$prop_event[1]
    rd_test <- prop.test(x = df$Events[c(2, 1)],
                              n = df$Patients[c(2, 1)])
    rd_ci <- rd_test$conf.int

    # Format into table
    table2 <- data.frame(Measure = c("Risk Difference", "Chi-squared p-value"),
                                    Estimate = c(rd, rd_test$p.value),
                                    "Lower 95% CI" = c(rd_ci[1], NA),
                                    "Upper 95% CI" = c(rd_ci[2], NA),
                         check.names = FALSE)
    list(table1 = table1, table2 = table2)
  })
  
  ### Time to event 
  # Kaplan-Meier model: time to event by treatment group (events = death/CVD/WHF)
  km.df <- reactive({
    df <- data() %>% filter(TRTMT %in% input$select_group)
    # Generate message when no patients are selected for this plot
    validate(need(nrow(df) > 0, "No patients match the current filters."))
    df$tte <- df[[paste0(input$patient_outcomes, "_month")]]
    df$status <- df[[input$patient_outcomes]] == "Yes"
    km_fit <- surv_fit(Surv(tte, status)~TRTMT, data = df)
    list(fit = km_fit, data = df)
    })
  
  # Cox model: hazard ratio for treatment vs placebo for each outcome
  hr <- reactive({
    df <- data() %>% filter(TRTMT %in% input$select_group)
    df$tte <- df[[paste0(input$patient_outcomes, "_month")]]
    df$status <- df[[input$patient_outcomes]] == "Yes"
    
    # Instead of getting an error, generate a message when the table can't be created
    validate(need(length(input$select_group) == 2,
                  "Select both Placebo and Treatment to compare the groups."),
             need(n_distinct(df$TRTMT) == 2,
                  "Not enough patients in both groups to compare. Try widening the filters."),
             need(sum(df$status, na.rm = TRUE) > 0,
                  "No events in the filtered data. Hazard ratio can't be calculated."))
    
    cox_model <- coxph(Surv(tte, status) ~ TRTMT, data = df)
    hr_summary <- summary(cox_model)
    
    hr <- hr_summary$conf.int[1, "exp(coef)"]
    lower_ci  <- hr_summary$conf.int[1, "lower .95"]
    upper_ci <- hr_summary$conf.int[1, "upper .95"]
    p <- hr_summary$coefficients[1, "Pr(>|z|)"]
    
    list(hr = hr, lower_ci = lower_ci, upper_ci = upper_ci, p = p)
  })

  # Number of patients Box
  output$n_box <- renderValueBox({
    valueBox(
      value = nrow(data()), 
      subtitle = "Patients", 
      icon = icon("users"), 
      color = "light-blue")
    })
  
  # Number of patients & percentage died Box
  output$death_box <- renderValueBox({
    died_pct <- round(mean(data()$DEATH == "Yes", na.rm=TRUE)*100,1)
    n_died <- sum(data()$DEATH == "Yes", na.rm=TRUE)
    valueBox(
      value = paste0(died_pct, "%"),
      subtitle = paste0("Died (", n_died, ")"),
      icon = icon("heart-pulse"), 
      color = "red")
    })
  
  # Number of patients & percentage hospitalised (all-causes) Box
  output$hosp_box <- renderValueBox({
    hosp_pct <- round(mean(data()$HOSP == "Yes", na.rm=TRUE)*100,1)
    n_hosp <- sum(data()$HOSP == "Yes", na.rm=TRUE)
    valueBox(
      value = paste0(hosp_pct, "%"),
      subtitle = paste0("Hospitalised(", n_hosp, ")"),
      icon = icon("hospital"), 
      color = "yellow")
    })
  
  # Monthly risk of event plot (event = Death, WHF hosp, CVD hosp)
  # Using render UI so that the box colour can change to match the value box colours for death and hosp
  # Box includes two tabs (plot and table) & spinner for when loading
  output$plot_event_ui <- renderUI({
    plot_status <- if (input$patient_outcomes == "DEATH") "danger" else "warning"
    box(
      title = textOutput("plot_event_title", inline = TRUE),
      status = plot_status, solidHeader = TRUE,
      collapsible = TRUE,
      width = NULL,
      tabsetPanel(
        id = "event_tabs",
        selected = isolate(input$event_tabs),
        tabPanel("Plot",
                 # include spinner + change height when bigger screen is used
                 withSpinner(plotlyOutput("plot_event", height = "50vh"),
                             type=5, color = "purple", color.background = "white")),
        tabPanel("Table", 
                 h4("Events by treatment arm"),
                 tableOutput("table_event1"),
                 h4("Treatment vs. placebo comparison"),
                 tableOutput("table_event2")
                 
      )
      )
      )
    })
  
  # Change plot title for each event 
  output$plot_event_title <- renderText({
    switch(input$patient_outcomes,
           "DEATH" = "Risk of death by treatment group",
           "CVD" = "Risk of first CVD hospitalisation by treatment group",
           "WHF" = "Risk of first WHF hospitalisation by treatment group"
           )
    })
  
  # Create interactive monthly risk plot
  output$plot_event <- renderPlotly({
    req(input$select_group)
    plot_data <- surv.df() %>% filter(Group %in% input$select_group)
    # Instead of getting an error, generate a message when the table can't be created
    validate(need(nrow(plot_data) > 0, "No data for the selected patient(s)."))
    
    # Change line colour for each outcome
    line_colour <- switch(input$patient_outcomes,
                          "DEATH" = "tomato",
                          "CVD" = "chocolate",
                          "WHF" = "tan4"
                          )
    
    p1 <- ggplot(plot_data, aes(x=Time_months, y=Monthly_risk, colour = Group)) + 
      geom_line() + geom_point(aes(text = hover)) +
      labs(x = "Time (months)", y = "Monthly risk", color = "Group") +
      scale_colour_manual(values = c("Placebo" = colour1, "Treatment" = line_colour)) +
      theme_bw()
    ggplotly(p1, tooltip = "text") %>%
      layout(legend = list(orientation = "h", x=0, y=1.1, 
                           xanchor = "left", yanchor = "bottom"))
    })
  
  # Create event tables in Table tab
  # Table 1 (summary) - top
  output$table_event1 <- renderTable({
    event_table()$table1
  }, striped = TRUE, bordered = TRUE, hover = TRUE,
  width = "100%", align = "lccc")
  
  # Table 2 (stats) - bottom
  output$table_event2 <- renderTable({
    event_table()$table2
  }, striped = TRUE, bordered = TRUE, hover = TRUE,
  width = "100%", align = "lccc", digits = 4, na = "", caption = "Risk difference: Treatment - Placebo")
  
  ### Add Kaplan-Meier Plots with same options
  # Kaplan-Meier survival plot
  # Box also contains two tabs for plot and table and spinner while loading
  output$plot_KMcurves_ui <- renderUI({
    plot_status <- if (input$patient_outcomes == "DEATH") "danger" else "warning"
    box(
      title = textOutput("plot_KMcurves_title", inline = TRUE),
      status = plot_status, solidHeader = TRUE,
      collapsible = TRUE,
      width = NULL,
      tabsetPanel(
        id = "km_tabs",
        selected = isolate(input$km_tabs),
        tabPanel("Plot",
                 # include spinner + change height when bigger screen is used
                 withSpinner(plotOutput("plot_KMcurves", height = "50vh"),
                             type=5, color = "purple", color.background = "white")),
        tabPanel("Table", 
                 h4("Treatment vs. placebo comparison"),
                 tableOutput("hr_table"),
                 h5(textOutput("hr_text")) # Add text output to explain hazard ratio table output
                 
        )
      )
      )
    })
  # Change plot title for each outcome
  output$plot_KMcurves_title <- renderText({
    switch(input$patient_outcomes,
           "DEATH" = "Time to death by treatment arm",
           "CVD" = "Time to first CVD hospitalisation by treatment arm",
           "WHF" = "Time to first WHF hospitalisation by treatment arm"
           )
    })
  
  # Create KM plot - NOT INTERACTIVE
  output$plot_KMcurves <- renderPlot({
    req(input$select_group)
    # Change line colour for each outcome
    line_colour <- switch(input$patient_outcomes,
                          "DEATH" = "tomato",
                          "CVD" = "chocolate",
                          "WHF" = "tan4"
                          )
    # Change y-axis label for each outcome
    y_label <- switch(input$patient_outcomes,
                      "DEATH" = "Survival probability",
                      "CVD" = "Probability of no CVD hosp",
                      "WHF" = "Probability of no WHF hosp"
                      )
    # If only one group is left after filtering, take the group name from the data 
    # (since survfit has no strata), otherwise take it from the strata names and remove "TRTMT="
    groups <- if(is.null(km.df()$fit$strata)) unique(as.character(km.df()$data$TRTMT)) else 
      sub("TRTMT=", "", names(km.df()$fit$strata))
    p2 <- ggsurvplot(km.df()$fit, 
                     data = km.df()$data,
                     xlab = "Months since randomisation",
                     ylab = y_label,
                     palette = unname(c("Placebo" = colour1, "Treatment" = line_colour)[groups]),
                     pval = length(groups) == 2,
                     risk.table = TRUE,
                     break.x.by = 5,
                     xlim = c(0, 60),
                     legend.title = "Treatment Arm",
                     legend.labs = groups,
                     risk.table.title = "Number at risk",
                     risk.table.y.text = TRUE,
                     risk.table.fontsize = 3.5,
                     tables.theme = theme_bw(),
                     pval.coord = c(0, 0.25))
    print(p2)
    })
  
  # Hazard ratio table
  output$hr_table <- renderTable({
    results <- hr()
    
    data.frame(
      `Hazard Ratio` = round(results$hr, 2),
      `Lower 95% CI` = round(results$lower_ci, 2),
      `Upper 95% CI` = round(results$upper_ci, 2),
      `p-value` = ifelse(results$p < 0.001, "<0.001", round(results$p, 3)),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, hover = TRUE,
  width = "100%", align = "lccc", caption = "Hazard ratio from a Cox proportional hazards model")
  
  # Text output below table to explain the table output in plain words
  output$hr_text <- renderText({
    results <- hr()
    
    # generate message instead of error
    validate(need(!is.na(results$hr) && !is.na(results$p),
                  "Hazard ratio could not be estimated for the current filters"))
    event_name <- switch(input$patient_outcomes,
      "DEATH" = "death",
      "CVD" = "cardiovascular disease hospitalisation",
      "WHF" = "worsening heart failure hospitalisation"
    )
    low_high <- if(results$hr < 1) "lower" else "higher"
    pct <- round(abs(1-results$hr) *100)
    signif <- if (results$p < 0.05) "statistically significant" else "not statistically significant"
    
    paste0("Patients on digoxin had a ", pct, "% ", low_high, " hazard of ", 
           event_name, " than placebo (HR ", round(results$hr, 2), " ).", " This
           difference was ", signif, ".")
  })
}
