# ------------------------------
# Clinic Blood Pressure Dashboard
# ------------------------------

# Load required packages
library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(lubridate)
library(shinydashboard)  # for nice KPI boxes

# 1) Load dataset ----------------------------------------------------------
clinic_data <- read.csv("data/clinic_data.csv", stringsAsFactors = FALSE)

# Try to convert date column (change name if needed)
clinic_data$visit_date <- as.Date(clinic_data$visit_date)

# If sex is character, make it factor
if ("sex" %in% names(clinic_data)) {
  clinic_data$sex <- as.factor(clinic_data$sex)
}

# 2) UI --------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Clinic Blood Pressure Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      # Filter by date range
      dateRangeInput(
        inputId = "date_range",
        label   = "Visit date:",
        start   = min(clinic_data$visit_date, na.rm = TRUE),
        end     = max(clinic_data$visit_date, na.rm = TRUE)
      ),
      
      # Filter by clinic
      selectInput(
        inputId = "clinic",
        label   = "Clinic:",
        choices = sort(unique(clinic_data$clinic)),
        selected = unique(clinic_data$clinic),
        multiple = TRUE
      ),
      
      # Filter by age
      sliderInput(
        inputId = "age_range",
        label   = "Age range:",
        min     = floor(min(clinic_data$age, na.rm = TRUE)),
        max     = ceiling(max(clinic_data$age, na.rm = TRUE)),
        value   = c(floor(min(clinic_data$age, na.rm = TRUE)),
                    ceiling(max(clinic_data$age, na.rm = TRUE)))
      ),
      
      # Filter by sex (if available)
      conditionalPanel(
        condition = "output.has_sex == true",
        checkboxGroupInput(
          inputId = "sex",
          label   = "Sex:",
          choices = levels(clinic_data$sex),
          selected = levels(clinic_data$sex)
        )
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Overview",
          br(),
          fluidRow(
            valueBoxOutput("kpi_n_patients", width = 4),
            valueBoxOutput("kpi_mean_bp", width = 4),
            valueBoxOutput("kpi_controlled", width = 4)
          ),
          br(),
          fluidRow(
            box(
              width = 6, title = "Distribution of Systolic BP (SBP)",
              status = "primary", solidHeader = TRUE,
              plotOutput("plot_sbp")
            ),
            box(
              width = 6, title = "Distribution of Diastolic BP (DBP)",
              status = "primary", solidHeader = TRUE,
              plotOutput("plot_dbp")
            )
          ),
          br(),
          fluidRow(
            box(
              width = 12, title = "Mean SBP over Time",
              status = "primary", solidHeader = TRUE,
              plotOutput("plot_trend")
            )
          )
        ),
        
        tabPanel(
          "Data table",
          br(),
          DTOutput("table_data")
        )
      )
    )
  )
)

# 3) SERVER ----------------------------------------------------------------
server <- function(input, output, session) {
  
  # Expose to UI if we have sex column (for conditionalPanel)
  output$has_sex <- reactive({
    "sex" %in% names(clinic_data)
  })
  outputOptions(output, "has_sex", suspendWhenHidden = FALSE)
  
  # Reactive filtered data -----------------------------------------------
  filtered_data <- reactive({
    data <- clinic_data
    
    # Filter by date
    if (!is.null(input$date_range)) {
      data <- data %>%
        filter(visit_date >= input$date_range[1],
               visit_date <= input$date_range[2])
    }
    
    # Filter by clinic
    if (!is.null(input$clinic) && length(input$clinic) > 0) {
      data <- data %>%
        filter(clinic %in% input$clinic)
    }
    
    # Filter by age
    if (!is.null(input$age_range)) {
      data <- data %>%
        filter(age >= input$age_range[1],
               age <= input$age_range[2])
    }
    
    # Filter by sex (if column exists)
    if ("sex" %in% names(data) &&
        !is.null(input$sex) && length(input$sex) > 0) {
      data <- data %>% filter(sex %in% input$sex)
    }
    
    data
  })
  
  # KPIs -------------------------------------------------------------------
  # 1) total number of patients/visits
  output$kpi_n_patients <- renderValueBox({
    n <- nrow(filtered_data())
    valueBox(
      value = n,
      subtitle = "Number of visits (filtered)",
      icon = icon("user"),
      color = "aqua"
    )
  })
  
  # 2) mean SBP / DBP
  output$kpi_mean_bp <- renderValueBox({
    data <- filtered_data()
    if (!all(c("sbp", "dbp") %in% names(data))) {
      valueBox("N/A", "Mean SBP / DBP", icon = icon("heartbeat"), color = "yellow")
    } else {
      mean_sbp <- round(mean(data$sbp, na.rm = TRUE), 1)
      mean_dbp <- round(mean(data$dbp, na.rm = TRUE), 1)
      valueBox(
        value = paste0(mean_sbp, " / ", mean_dbp, " mmHg"),
        subtitle = "Mean SBP / DBP",
        icon = icon("heartbeat"),
        color = "yellow"
      )
    }
  })
  
  # 3) % controlled BP (SBP < 140 & DBP < 90)
  output$kpi_controlled <- renderValueBox({
    data <- filtered_data()
    if (!all(c("sbp", "dbp") %in% names(data))) {
      valueBox("N/A", "% Controlled BP", icon = icon("check"), color = "green")
    } else {
      controlled <- data %>%
        mutate(controlled = sbp < 140 & dbp < 90)
      pct <- round(mean(controlled$controlled, na.rm = TRUE) * 100, 1)
      valueBox(
        value = paste0(pct, " %"),
        subtitle = "% with controlled BP",
        icon = icon("check"),
        color = "green"
      )
    }
  })
  
  # Plots ------------------------------------------------------------------
  output$plot_sbp <- renderPlot({
    data <- filtered_data()
    validate(
      need("sbp" %in% names(data), "Column 'sbp' not found in data.")
    )
    
    ggplot(data, aes(x = sbp)) +
      geom_histogram(bins = 20) +
      labs(x = "Systolic BP (mmHg)",
           y = "Count",
           title = "Histogram of SBP") +
      theme_minimal()
  })
  
  output$plot_dbp <- renderPlot({
    data <- filtered_data()
    validate(
      need("dbp" %in% names(data), "Column 'dbp' not found in data.")
    )
    
    ggplot(data, aes(x = dbp)) +
      geom_histogram(bins = 20) +
      labs(x = "Diastolic BP (mmHg)",
           y = "Count",
           title = "Histogram of DBP") +
      theme_minimal()
  })
  
  # Mean SBP over time
  output$plot_trend <- renderPlot({
    data <- filtered_data()
    validate(
      need("sbp" %in% names(data), "Column 'sbp' not found in data."),
      need("visit_date" %in% names(data), "Column 'visit_date' not found in data.")
    )
    
    trend <- data %>%
      group_by(visit_date) %>%
      summarise(mean_sbp = mean(sbp, na.rm = TRUE)) %>%
      arrange(visit_date)
    
    ggplot(trend, aes(x = visit_date, y = mean_sbp)) +
      geom_line() +
      geom_point() +
      labs(x = "Date",
           y = "Mean SBP (mmHg)",
           title = "Mean SBP over Time") +
      theme_minimal()
  })
  
  # Data table -------------------------------------------------------------
  output$table_data <- renderDT({
    datatable(
      filtered_data(),
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
}

# 4) Run the app -----------------------------------------------------------
shinyApp(ui = ui, server = server)
