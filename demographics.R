# UI --------------------------------------------------------------- 
# Sidebar checkbox to select NA values
# When selected the sliders that contain NA values will be hidden
# Question mark help icon added to give information on the checkbox
na_checkbox <- helper(prettyCheckbox("na", 
               label = "Include missing values", 
               value = FALSE,
               status = "success",
               shape = "curve",
               animation = "jelly",
               icon = icon("check")),
               type = "inline",
               icon    = "question",
               colour  = "white",
               title   = "Include missing values",
               content = c(
                 "BMI, blood pressure, and digoxin dose sliders can only filter patients who have a recorded value, so anyone with missing data is normally excluded.",
                 "Tick this box to add those patients back into the dataset. The sliders for these variables are hidden while the box is ticked.",
                 "Untick it to bring the sliders back and return to filtering by range."
               ))
##Demographics Menu-------------------------------------------------
# Sidebar menu item containing interactive demographic filters
demographics_menu <- menuItem("Demographics",
                              icon = icon("circle-info"),
                              # Sex checkboxes
                              prettyCheckboxGroup(
                                "sexInput",
                                label = "Sex",
                                choices = levels(dig.df$SEX),
                                selected = levels(dig.df$SEX),
                                inline = TRUE,
                                status = "success",
                                shape = "curve",
                                animation = "jelly",
                                icon = icon("user")
                              ),
                              # Treatment Arm checkboxes
                              conditionalPanel(
                                condition = "input.view == 'patients_view'",
                                prettyCheckboxGroup(
                                  "TrtmtArmInput",
                                  label = "Treatment Arm",
                                  choices = levels(dig.df$TRTMT),
                                  selected = levels(dig.df$TRTMT),
                                  inline = TRUE,
                                  status = "success",
                                  shape = "curve",
                                  animation = "jelly",
                                  icon = icon("check")
                                )),
                              # Slider for Age
                              sliderInput(
                                "ageInput", 
                                label = "Age",
                                value = c(min(dig.df$AGE, na.rm = TRUE), max(dig.df$AGE, na.rm=TRUE)),
                                min = min(dig.df$AGE, na.rm = TRUE),
                                max = max(dig.df$AGE, na.rm=TRUE),
                                step = 1,
                                sep = "",
                                ticks = FALSE
                              ),
                              # Ethnicity checkboxes
                              prettyCheckboxGroup(
                                "EthnicityInput",
                                label = "Ethnicity",
                                choices = levels(dig.df$RACE),
                                selected = levels(dig.df$RACE),
                                inline = TRUE,
                                status = "success",
                                shape = "curve",
                                animation = "jelly",
                                icon = icon("check")
                              ),
                              # Slider for BMI
                              conditionalPanel(
                                condition = "input.na == false",
                                sliderInput(
                                "bmiInput",
                                label = "Body Mass Index (BMI)",
                                value = c(min(dig.df$BMI, na.rm = TRUE), max(dig.df$BMI, na.rm = TRUE)),
                                min = min(dig.df$BMI, na.rm = TRUE),
                                max = max(dig.df$BMI, na.rm = TRUE),
                                step = 1,
                                sep = "",
                                ticks = FALSE
                              )),
                              # Slider for SYSBP
                              conditionalPanel(
                                condition = "input.na == false",
                              sliderInput(
                                "sysBPInput",
                                label = "Systolic Blood Pressure (SBP)",
                                value = c(min(dig.df$SYSBP, na.rm = TRUE), max(dig.df$SYSBP, na.rm = TRUE)),
                                min = min(dig.df$SYSBP, na.rm = TRUE),
                                max = max(dig.df$SYSBP, na.rm = TRUE),
                                step = 1,
                                sep = "",
                                ticks = FALSE
                              )),
                              # Slider for DIABP
                              conditionalPanel(
                                condition = "input.na == false",
                              sliderInput(
                                "diaBPInput",
                                label = "Diastolic Blood Pressure (DBP)",
                                value = c(min(dig.df$DIABP, na.rm = TRUE), max(dig.df$DIABP, na.rm = TRUE)),
                                min = min(dig.df$DIABP, na.rm = TRUE),
                                max = max(dig.df$DIABP, na.rm = TRUE),
                                step = 1,
                                sep = "",
                                ticks = FALSE
                              ))
)

## Medical History Menu --------------------------------------------------
medical_hx_menu <- menuItem("Medical History", 
                            icon = icon("book-medical", lib = "font-awesome"),
                            # Diabetes checkboxes
                            prettyCheckboxGroup("diabetesInput",
                                                label = "Diabetes",
                                                choices = levels(dig.df$DIABETES),
                                                selected = levels(dig.df$DIABETES),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Hypertension checkboxes
                            prettyCheckboxGroup("htnInput",
                                                label = "Hypertension",
                                                choices = levels(dig.df$HYPERTEN),
                                                selected = levels(dig.df$HYPERTEN),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Angina checkboxes
                            prettyCheckboxGroup("anginaInput",
                                                label = "Current Angina",
                                                choices = levels(dig.df$ANGINA),
                                                selected = levels(dig.df$ANGINA),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Previous MI checkboxes
                            prettyCheckboxGroup("prevmiInput",
                                                label = "Previous Myocardial Infarction",
                                                choices = levels(dig.df$PREVMI),
                                                selected = levels(dig.df$PREVMI),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check"))
)

## Medication Menu --------------------------------------------------
medication_menu <- menuItem("Medication", 
                            icon = icon("pills", lib = "font-awesome"),
                            # Prev Digoxin Use checkboxes
                            prettyCheckboxGroup("diguseInput",
                                                label = "Digoxin use within week prior to randomisation",
                                                choices = levels(dig.df$DIGUSE),
                                                selected = levels(dig.df$DIGUSE),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Potassium sparing diuretic use checkboxes
                            prettyCheckboxGroup("diuretkInput",
                                                label = "Potassium-sparing Diuretic use",
                                                choices = levels(dig.df$DIURETK),
                                                selected = levels(dig.df$DIURETK),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Other diuretic checkboxes
                            prettyCheckboxGroup("diuretInput",
                                                label = "Other Diuretic use",
                                                choices = levels(dig.df$DIURET),
                                                selected = levels(dig.df$DIURET),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Potassium checkboxes
                            prettyCheckboxGroup("ksuppInput",
                                                label = "Potassium Supplement use",
                                                choices = levels(dig.df$KSUPP),
                                                selected = levels(dig.df$KSUPP),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # ACE Inhibitors checkboxes
                            prettyCheckboxGroup("aceinhibInput",
                                                label = "ACE Inhibitor use",
                                                choices = levels(dig.df$ACEINHIB),
                                                selected = levels(dig.df$ACEINHIB),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Nitrates checkboxes
                            prettyCheckboxGroup("nitratesInput",
                                                label = "Nitrate use (oral or paste)",
                                                choices = levels(dig.df$NITRATES),
                                                selected = levels(dig.df$NITRATES),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Hydralazine checkboxes
                            prettyCheckboxGroup("hydralInput",
                                                label = "Hydralazine use",
                                                choices = levels(dig.df$HYDRAL),
                                                selected = levels(dig.df$HYDRAL),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Other vasodilators checkboxes
                            prettyCheckboxGroup("vasodInput",
                                                label = "Other vasodilator use",
                                                choices = levels(dig.df$VASOD),
                                                selected = levels(dig.df$VASOD),
                                                inline = TRUE,
                                                status = "success",
                                                shape = "curve",
                                                animation = "jelly",
                                                icon = icon("check")),
                            # Digoxin dose slider
                            conditionalPanel(
                              condition = "input.na == false",
                            sliderInput("digdoseInput",
                                        label = "Dose of Digoxin Prescribed (mg/day)",
                                        value = c(min(dig.df$DIGDOSE, na.rm = TRUE), max(dig.df$DIGDOSE, na.rm = TRUE)),
                                        min = min(dig.df$DIGDOSE, na.rm = TRUE),
                                        max = max(dig.df$DIGDOSE, na.rm = TRUE),
                                        step = 0.005,
                                        sep = "",
                                        ticks = FALSE))
)

## Patients Window ------------------------------------------------------
# Variables labels for dropdown menus
table_vars <- list("Demographics" = list("Age (years)" = "AGE", 
                                         "Sex" = "SEX", 
                                         "Ethnicity" = "RACE",
                                         "BMI (kg/m²)" = "BMI"),
                   "Measurements" = list("Serum Potassium Level (mmol/L)" = "KLEVEL",  
                                         "Serum Creatinine (mg/dL)" = "CREAT",
                                         "Systolic BP (mmHg)" = "SYSBP", 
                                         "Diastolic BP (mmHg)" = "DIABP"),
                   "Heart Failure Profile" = list("Duration of Congestive Heart Failure(CHF) (months)" = "CHFDUR",
                                                  "Etiology of Congestive Heart Failure(CHF)" = "CHFETIOL",
                                                  "NYHA Class" = "FUNCTCLS",
                                                  "Ejection Fraction (%)" = "EJF_PER",
                                                  "Number of Symptoms of Congestive Heart Failure(CHF)" = "NSYM"),
                   "Medical History" = list("Previous Myocardial Infarction" = "PREVMI",
                                            "Current Angina" = "ANGINA",
                                            "History of Diabetes" = "DIABETES",
                                            "Hypertension" = "HYPERTEN"),
                   "Medication" = list("Previous Digoxin Use" = "DIGUSE",
                                       "Potassium Sparing Diuretics" = "DIURETK",
                                       "Other Diuretics" = "DIURET",
                                       "Potassium Supplements" = "KSUPP",
                                       "ACE Inhibitors" = "ACEINHIB",
                                       "Nitrates" = "NITRATES",
                                       "Hydralazine" = "HYDRAL",
                                       "Other Vasodilators" = "VASOD",
                                       "Dose of Digoxin/Placebo Prescribed" = "DIGDOSE"))

# Function to classify variables into continuous vs categorical
sort_vars <- function(vars, df) {
  variables <- unlist(vars)
  cont_vars <- c()
  cat_vars  <- c()
  for (v in variables) {
    if (!is.numeric(df[[v]])) {
      cat_vars <- c(cat_vars, v)
    } else {
      cont_vars <- c(cont_vars, v)
    } 
  }
  list(continuous = cont_vars, categorical = cat_vars)
}

# Plot options per variable type
plot_options <- list(
  continuous  = c("Histogram" = "hist",
                  "Boxplot" = "box",
                  "Density" = "density",
                  "Violin" = "violin"),
  categorical = c("Bar chart (counts)" = "bar",
                  "Bar chart (%)" = "pct")
)

#Table box formatting
demo_table_box <- box(
  title = "Placebo vs Treatment Table",
  status = "primary",
  solidHeader = TRUE,
  collapsible = TRUE,
  width = 12,
  pickerInput(
    inputId  = "table_vars",
    label    = "Select variables",
    choices  = table_vars,
    selected = c("AGE", "SEX", "RACE", "BMI"),
    multiple = TRUE,
    options  = pickerOptions(
      container = "body",
      #Select all and deselect all option
      actionsBox = TRUE,
      #Show count of selected variables
      selectedTextFormat = "count"
    ),
    width = "100%"
  ),
  withSpinner(gt_output("table1_out"),
              type=5, color = "#2596be", color.background = "white")
)

# Patients panel body
patients_view <- tabPanelBody("patients_view",
                              # Dropdown to choose variable to plot
                              fluidRow( 
                                column(width = 12,
                                       tabsetPanel(
                                         id = "patient_tabs",
                                         selected = "Plot",
                                         tabPanel( "Plot",
                                                   fluidRow(box(
                                                     background = "light-blue",
                                                     width = 12,
                                                     column(6, 
                                                            selectInput("plot_var",
                                                                        "Select a variable",
                                                                        choices = table_vars)),
                                                     column(6,
                                                            selectInput("plot", 
                                                                        "Select a plot",
                                                                        choices = NULL))
                                                     )
                                                   ),
                                                   fluidRow(
                                                     box(title = textOutput("plot_title", inline = TRUE),
                                                         status = "primary",
                                                         solidHeader = TRUE,
                                                         collapsible = TRUE,
                                                         width = 12,
                                                         withSpinner(plotlyOutput("finished_plot", height = "50vh"),
                                                                     type=5, color = "#2596be", color.background = "white")))),
                                         tabPanel("Table", 
                                                  fluidRow((demo_table_box)))
                                         )
                                       )
                                )
)

# SERVER -------------------------------------------------------------------------
demographics_server <- function(input, output, session, data) {
  # Sorted variables
  sorted <- sort_vars(table_vars, dig.df)
  # Create plot_choices in reactive block so will update when input changes
  plot_choices <- reactive({
    req(input$plot_var)
    plot_choices <- if(input$plot_var %in% sorted$continuous){
      plot_options$continuous
    } else{
      plot_options$categorical
    }
  })
  
  # Change the plot dropdown to match the variable dropdown input
  observe({
    updateSelectInput(session, "plot",
                      choices = plot_choices())
  })
  
  ## Plot Title ------------------------------------------------------------------
  # Generate title based on variable and plot type selected
  output$plot_title <- renderText({
    # Wait until a variable and plot type have been selected
    req(input$plot_var, input$plot)
    # Read the column label
    var_label <- label(data()[[input$plot_var]])
    # Flatten plot_options list
    all_plots <- c(plot_options$continuous, plot_options$categorical)
    # Get plot label from selected plot 
    plot_label <- names(all_plots)[all_plots == input$plot]
    # Create title
    paste(var_label, plot_label, "by Treatment Group")
  })
  
  ## Interactive Plot ------------------------------------------------------------
  
  output$finished_plot <- renderPlotly({
    # Wait until variable and plot type have been selected
    req(input$plot_var, input$plot)
    # Selected column/variable and its label
    var <- input$plot_var
    var_label <- label(data()[[var]])
    # Drop rows with missing values
    if(input$plot_var == "KLEVEL"){
      plot_data <- data() %>%
        filter(!is.na(.data[[var]])) %>%
        filter(KLEVEL < 400)
    } else
      plot_data <- data() %>%
      filter(!is.na(.data[[var]]))
    # Generate message if sidebar filters leave no patients
    validate(need(nrow(plot_data) > 0, "No patients match the current filters."))
    
    ### Histogram --------------
    #Histogram plot split by treatment arm
    plot_hist <- ggplot(plot_data, aes(x = .data[[var]], fill = TRTMT)) +
      geom_histogram(position = "identity", 
                     alpha = 0.5,
                     bins = 50) +
      scale_x_continuous(n.breaks = 12) +
      scale_y_continuous(n.breaks = 5) +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = var_label, y = "Number of Participants", fill = "Treatment Arm") +
      theme_bw()
    
    ### Boxplot ---------------
    # Filter data so at least 2 patients present in a treatment arm
    plot_dist_data <- plot_data %>%
      group_by(TRTMT) %>%
      filter(n() >= 2) %>%
      ungroup()
    
    plot_box <- ggplot(plot_dist_data, 
                       aes(x = TRTMT,
                           y = .data[[var]],
                           fill = TRTMT)) +
      geom_boxplot(alpha = 0.5) +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = "Treatment Group", y = var_label) +
      theme_bw()
    
    ### Density plot -------------
    plot_density <- ggplot(plot_data, 
                           aes(x = .data[[var]],
                               fill = TRTMT)) +
      geom_density(alpha = 0.5) +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = var_label, fill = "Treatment Group") +
      theme_bw()
    
    ### Violin plot --------------
    plot_violin <- ggplot(plot_dist_data, 
                          aes(x = TRTMT, 
                              y = .data[[var]], 
                              fill = TRTMT)) +
      geom_violin(alpha = 0.5) +
      geom_boxplot(width = 0.2, colour = colour3) +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = "Treatment Group", y = var_label) +
      theme_bw() 
    
    ### Bar chart with counts --------------
    # Generating counts for barcharts
    plot_counts <- plot_data %>%
      count(.data[[var]], TRTMT) %>%
      # Formatting hover text for plot
      mutate(hover_text = sprintf("%s: %s<br>Treatment: %s<br>Participants: %d", 
                                  var_label, 
                                  .data[[var]], 
                                  TRTMT, 
                                  n))
    ### Barchart plot ----------------
    plot_bar <- ggplot(plot_counts, 
                       aes(x = .data[[var]], 
                           y = n, 
                           fill = TRTMT, 
                           text = hover_text)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = var_label, y = "Number of Participants", fill = "Treatment Arm") +
      theme_bw()
    
    ### Bar chart with percentages --------------
    #Generating treatment arm percentages for percentage barcharts
    plot_trtmt_arm_pct <- plot_data %>%
      # Create category column for variable chosen
      mutate(category = .data[[var]]) %>%
      # Generate counts for treatment and the category
      count(TRTMT, category) %>%
      # Group by treatment arm
      group_by(TRTMT) %>%
      # Create column with percentages
      mutate(pct = n / sum(n) * 100,
             # Formatting hover text for plot
             hover_text = sprintf("%s: %s<br>Treatment: %s<br>%.2f%% of arm (n = %d)",
                                  var_label, category, TRTMT, pct, n)) %>%
      ungroup()
    
    plot_bar_pct <- ggplot(plot_trtmt_arm_pct, 
                           aes(x = category, 
                               y = pct, fill = TRTMT, 
                               text = hover_text)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Placebo" = colour1,
                                   "Treatment" = colour2)) +
      labs(x = var_label, y = "% of Treatment Group", fill = "Treatment Arm") +
      theme_bw()
    
    
    if(input$plot == "hist"){
      ggplotly(plot_hist)
    } else if(input$plot == "box"){
      # Generate message if the sidebar filters leave less than 2 patients/arm
      validate(need(nrow(plot_dist_data) > 0,
                    "At least 2 patients per treatment arm are needed to draw this plot."))
      ggplotly(plot_box)
    } else if(input$plot == "density"){
      ggplotly(plot_density)
    } else if(input$plot == "violin"){
      # Generate message if the sidebar filters leave less than 2 patients/arm
      validate(need(nrow(plot_dist_data) > 0,
                    "At least 2 patients per treatment arm are needed to draw this plot."))
      ggplotly(plot_violin)
    } else if(input$plot == "bar"){
      ggplotly(plot_bar, tooltip = "text")
    } else if(input$plot == "pct"){
      ggplotly(plot_bar_pct, tooltip = "text")
    }
  })
  
  ## Table -----------------------------------------------------------------------
  # Table to compare treatment arms for each variable selected in dropdown
  output$table1_out <- render_gt({
    vars <- input$table_vars
    # Generate message if no variable selected
    validate(need(length(vars) > 0, "Select at least one variable."))
    
    # Generate message if both treatment arms not selected
    df <- data()
    validate(need(nlevels(df$TRTMT) == 2,
                  "Both treatment arms must be selected in the Treatment Arm filter to compare Placebo vs Treatment."
    ))
    df %>%
      tbl_summary(include = vars, 
                  by = TRTMT,
                  missing = "no") %>%
      add_p() %>%
      modify_header(label = "**Variables**") %>%
      bold_labels() %>%
      add_overall() %>%
      as_gt()
  })
}