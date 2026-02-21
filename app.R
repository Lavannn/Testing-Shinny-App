library(shiny)
library(DT)
library(lubridate)
library(dplyr)
library(readr)
library(shinydashboard)
library(shinyjs)

# Function to parse dates in various formats
parse_dates <- function(date_vector) {
  # Return NA for empty or NA values
  if (all(is.na(date_vector))) return(date_vector)
  
  # Try different date formats
  formats <- c(
    # Common formats
    "%Y-%m-%d",    # YYYY-MM-DD
    "%d-%m-%Y",    # DD-MM-YYYY
    "%m-%d-%Y",    # MM-DD-YYYY
    "%d/%m/%Y",    # DD/MM/YYYY
    "%m/%d/%Y",    # MM/DD/YYYY
    "%Y/%m/%d",    # YYYY/MM/DD
    "%d.%m.%Y",    # DD.MM.YYYY
    "%m.%d.%Y",    # MM.DD.YYYY
    "%Y.%m.%d",    # YYYY.MM.DD
    # With abbreviated year
    "%d-%m-%y",    # DD-MM-YY
    "%m-%d-%y",    # MM-DD-YY
    "%y-%m-%d",    # YY-MM-DD
    "%d/%m/%y",    # DD/MM/YY
    "%m/%d/%y",    # MM/DD/YY
    "%y/%m/%d",    # YY/MM/DD
    # With month names
    "%d-%b-%Y",    # DD-MMM-YYYY
    "%d-%B-%Y",    # DD-MONTH-YYYY
    "%b-%d-%Y",    # MMM-DD-YYYY
    "%B-%d-%Y"     # MONTH-DD-YYYY
  )
  
  # Function to try parsing with a specific format
  try_format <- function(x, format) {
    tryCatch(
      as.Date(x, format = format),
      error = function(e) NA,
      warning = function(w) NA
    )
  }
  
  # Try each format for the first non-NA value
  first_valid <- date_vector[!is.na(date_vector)][1]
  if (is.na(first_valid)) return(date_vector)
  
  # Find the first format that successfully parses the date
  for (fmt in formats) {
    parsed_date <- try_format(first_valid, fmt)
    if (!is.na(parsed_date)) {
      # If successful, use this format for the entire vector
      return(as.Date(date_vector, format = fmt))
    }
  }
  
  # If no format works, return the original vector converted to Date
  as.Date(date_vector)
}

# UI Definition
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Employee Analytics Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Upload", tabName = "upload", icon = icon("upload")),
      menuItem("Analytics", tabName = "analytics", icon = icon("chart-line")),
      menuItem("Data Tables", tabName = "tables", icon = icon("table")),
      br(),
      # Move date filters outside conditional panel to maintain selection
      radioButtons("filterType", "Select Filter Type:",
                   choices = c(
                     "Date Range" = "dateRange",
                     "Year" = "yearFilter"
                   ),
                   selected = "dateRange"
      ),
      conditionalPanel(
        condition = "input.filterType == 'dateRange'",
        uiOutput("dateRange")
      ),
      conditionalPanel(
        condition = "input.filterType == 'yearFilter'",
        uiOutput("yearFilter")
      ),
      # Other Filters
      br(),
      selectizeInput("employeeType", "Employee Type", 
                     choices = NULL, 
                     multiple = TRUE),
      selectizeInput("department", "Department", 
                     choices = NULL, 
                     multiple = TRUE),
      selectizeInput("gender", "Gender", 
                     choices = NULL, 
                     multiple = TRUE)
    )
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        .small-box {margin-bottom: 15px;}
        .content-wrapper {overflow: auto;}
        .table-responsive {overflow-x: auto;}
        .info-box {background-color: white !important;}
        .info-box-icon {background-color: #f4f4f4 !important;}
        /* Change icon color to dark grey */
        .info-box-icon i {
          color: #404040 !important;
        }
      "))
    ),
    tabItems(
      # Upload Tab
      tabItem(tabName = "upload",
              fluidRow(
                box(
                  width = 12,
                  title = "Upload Employee Data",
                  status = "primary",
                  solidHeader = TRUE,
                  fileInput("file", "Choose CSV File",
                            multiple = FALSE,
                            accept = c("text/csv", ".csv")
                  ),
                  helpText("CSV should contain columns: DateOfJoining, DateOfExit (optional), EmployeeType, Department, Gender"),
                  verbatimTextOutput("uploadStatus")
                )
              )
      ),
      
      # Analytics Tab
      tabItem(tabName = "analytics",
              fluidRow(
                infoBoxOutput("headcountBox", width = 3),
                infoBoxOutput("headcountSPLYBox", width = 3),
                infoBoxOutput("headcountYOYBox", width = 3),
                infoBoxOutput("headcountYOYPercentBox", width = 3)
              ),
              fluidRow(
                infoBoxOutput("hiresBox", width = 4),
                infoBoxOutput("terminationsBox", width = 4),
                infoBoxOutput("turnoverBox", width = 4)
              ),
              fluidRow(
                box(
                  width = 12,
                  title = "Monthly Metrics",
                  status = "primary",
                  solidHeader = TRUE,
                  DTOutput("monthlyMetricsTable")
                )
              )
      ),
      
      # Data Tables Tab
      tabItem(tabName = "tables",
              fluidRow(
                tabBox(
                  width = 12,
                  tabPanel("Employee Data", DTOutput("employeeTable")),
                  tabPanel("Date Table", DTOutput("dateTable"))
                )
              )
      )
    )
  )
)

# Server Logic
server <- function(input, output, session) {
  # Reactive Values
  rv <- reactiveValues(
    data = NULL,
    date_range = NULL,
    metrics = NULL,
    upload_status = NULL,
    filtered_data = NULL,
    initial_date_range = NULL  # New reactive value to store initial date range
  )
  
  # Data Import
  observeEvent(input$file, {
    rv$data <- tryCatch({
      df <- read_csv(input$file$datapath)
      
      required_cols <- c("DateOfJoining", "EmployeeType", "Department", "Gender")
      missing_cols <- setdiff(required_cols, names(df))
      
      if (length(missing_cols) > 0) {
        rv$upload_status <- paste("Error: Missing required columns:", paste(missing_cols, collapse = ", "))
        return(NULL)
      }
      
      df$DateOfJoining <- parse_dates(df$DateOfJoining)
      
      if ("DateOfExit" %in% names(df)) {
        df$DateOfExit <- parse_dates(df$DateOfExit)
      }
      
      rv$upload_status <- "Data uploaded successfully!"
      
      # Update filter choices
      updateSelectizeInput(session, "employeeType", choices = sort(unique(df$EmployeeType)))
      updateSelectizeInput(session, "department", choices = sort(unique(df$Department)))
      updateSelectizeInput(session, "gender", choices = sort(unique(df$Gender)))
      
      # Set initial date range
      rv$initial_date_range <- c(
        min(df$DateOfJoining, na.rm = TRUE),
        max(df$DateOfJoining, na.rm = TRUE)
      )
      
      df
      
    }, error = function(e) {
      rv$upload_status <- paste("Error:", e$message)
      NULL
    })
    
    if (!is.null(rv$data)) {
      updateTabItems(session, "sidebar", "analytics")
    }
  })
  
  # Filtered Data
  observe({
    req(rv$data)
    
    filtered <- rv$data
    
    if (length(input$employeeType) > 0) {
      filtered <- filtered %>% filter(EmployeeType %in% input$employeeType)
    }
    if (length(input$department) > 0) {
      filtered <- filtered %>% filter(Department %in% input$department)
    }
    if (length(input$gender) > 0) {
      filtered <- filtered %>% filter(Gender %in% input$gender)
    }
    
    rv$filtered_data <- filtered
  })
  
  # Date Range UI
  output$dateRange <- renderUI({
    req(rv$initial_date_range)
    dateRangeInput("dateRange",
                   "Select Date Range",
                   start = rv$initial_date_range[1],
                   end = rv$initial_date_range[2],
                   min = rv$initial_date_range[1],
                   max = rv$initial_date_range[2])
  })
  
  # Year Filter UI
  output$yearFilter <- renderUI({
    req(rv$initial_date_range)
    years <- sort(unique(year(rv$data$DateOfJoining)))
    selectInput("yearFilter",
                "Select Year",
                choices = years,
                selected = max(years))
  })
  
  # Date Handling
  observe({
    req(rv$filtered_data)
    
    if (input$filterType == "dateRange") {
      req(input$dateRange)
      rv$date_range <- input$dateRange
    } else {
      req(input$yearFilter)
      year <- as.numeric(input$yearFilter)
      rv$date_range <- c(
        as.Date(paste0(year, "-01-01")),
        as.Date(paste0(year, "-12-31"))
      )
    }
  })
  
  # Metric Calculations
  calculate_headcount <- function(date) {
    req(rv$filtered_data)
    rv$filtered_data %>%
      filter(
        DateOfJoining <= date,
        is.na(DateOfExit) | DateOfExit > date
      ) %>%
      nrow()
  }
  
  calculate_hires <- function(start_date, end_date) {
    req(rv$filtered_data)
    rv$filtered_data %>%
      filter(
        DateOfJoining >= start_date,
        DateOfJoining <= end_date
      ) %>%
      nrow()
  }
  
  calculate_terminations <- function(start_date, end_date) {
    req(rv$filtered_data)
    rv$filtered_data %>%
      filter(
        !is.na(DateOfExit),
        DateOfExit >= start_date,
        DateOfExit <= end_date
      ) %>%
      nrow()
  }
  
  calculate_turnover <- function(start_date, end_date) {
    req(rv$filtered_data)
    
    starting_headcount <- calculate_headcount(start_date)
    ending_headcount <- calculate_headcount(end_date)
    avg_headcount <- (starting_headcount + ending_headcount) / 2
    
    terminations <- calculate_terminations(start_date, end_date)
    
    if(avg_headcount > 0) (terminations / avg_headcount) * 100 else 0
  }
  
  # Monthly Metrics
  calculate_monthly_metrics <- reactive({
    req(rv$filtered_data, rv$date_range)
    
    months <- seq(
      from = floor_date(rv$date_range[1], "month"),
      to = floor_date(rv$date_range[2], "month"),
      by = "month"
    )
    
    monthly_metrics <- lapply(months, function(date) {
      month_end <- ceiling_date(date, "month") - days(1)
      month_start <- floor_date(date, "month")
      
      headcount <- calculate_headcount(month_end)
      headcount_sply <- calculate_headcount(month_end - years(1))
      yoy_change <- headcount - headcount_sply
      yoy_percent <- if(headcount_sply > 0) (yoy_change / headcount_sply) * 100 else 0
      
      list(
        Month = format(date, "%B %Y"),
        Headcount = headcount,
        Headcount_SPLY = headcount_sply,
        YOY_Change = yoy_change,
        YOY_Percent = round(yoy_percent, 1),
        Hires = calculate_hires(month_start, month_end),
        Terminations = calculate_terminations(month_start, month_end),
        Turnover = round(calculate_turnover(month_start, month_end), 1)
      )
    })
    
    do.call(rbind.data.frame, monthly_metrics)
  })
  
  # Table Outputs
  output$employeeTable <- renderDT({
    req(rv$filtered_data)
    datatable(
      rv$filtered_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  output$dateTable <- renderDT({
    req(rv$date_range)
    date_sequence <- seq(rv$date_range[1], rv$date_range[2], by = "day")
    
    date_table <- data.frame(
      Date = date_sequence
    ) %>%
      mutate(
        Date_Formatted = format(Date, "%d-%m-%Y"),
        Year = year(Date),
        Month_Name = format(Date, "%B"),
        Month_Number = month(Date),
        Weekday = weekdays(Date),
        Weekday_Number = wday(Date),
        Quarter = paste0("Q", (Month_Number - 1) %/% 3 + 1)
      )
    
    datatable(
      date_table,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  output$monthlyMetricsTable <- renderDT({
    req(calculate_monthly_metrics())
    datatable(
      calculate_monthly_metrics(),
      options = list(
        pageLength = 12,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
  })
  
  # InfoBox Outputs
  output$headcountBox <- renderInfoBox({
    req(rv$date_range)
    infoBox(
      title = paste("Headcount as of", format(rv$date_range[2], "%d %b %Y")),
      value = calculate_headcount(rv$date_range[2]),
      icon = icon("users")
    )
  })
  
  output$headcountSPLYBox <- renderInfoBox({
    req(rv$date_range)
    infoBox(
      title = paste("Headcount SPLY", format(rv$date_range[2] - years(1), "%d %b %Y")),
      value = calculate_headcount(rv$date_range[2] - years(1)),
      icon = icon("users")
    )
  })
  
  output$headcountYOYBox <- renderInfoBox({
    req(rv$date_range)
    current <- calculate_headcount(rv$date_range[2])
    sply <- calculate_headcount(rv$date_range[2] - years(1))
    yoy_change <- current - sply
    
    infoBox(
      title = "Headcount YOY Change",
      value = yoy_change,
      icon = icon("chart-line")
    )
  })
  
  output$headcountYOYPercentBox <- renderInfoBox({
    req(rv$date_range)
    current <- calculate_headcount(rv$date_range[2])
    sply <- calculate_headcount(rv$date_range[2] - years(1))
    yoy_percent <- if(sply > 0) ((current - sply) / sply) * 100 else 0
    
    infoBox(
      title = "Headcount YOY %",
      value = paste0(round(yoy_percent, 1), "%"),
      icon = icon("percentage")
    )
  })
  
  output$hiresBox <- renderInfoBox({
    req(rv$date_range)
    infoBox(
      title = paste("Hires", format(rv$date_range[1], "%d %b %Y"), 
                    "to", format(rv$date_range[2], "%d %b %Y")),
      value = calculate_hires(rv$date_range[1], rv$date_range[2]),
      icon = icon("user-plus")
    )
  })
  
  output$terminationsBox <- renderInfoBox({
    req(rv$date_range)
    infoBox(
      title = paste("Terminations", format(rv$date_range[1], "%d %b %Y"), 
                    "to", format(rv$date_range[2], "%d %b %Y")),
      value = calculate_terminations(rv$date_range[1], rv$date_range[2]),
      icon = icon("user-minus")
    )
  })
  
  output$turnoverBox <- renderInfoBox({
    req(rv$date_range)
    turnover <- calculate_turnover(rv$date_range[1], rv$date_range[2])
    infoBox(
      title = "Turnover Rate",
      value = paste0(round(turnover, 1), "%"),
      icon = icon("sync-alt")
    )
  })
  
  # Upload Status
  output$uploadStatus <- renderText({
    req(rv$upload_status)
    rv$upload_status
  })
}

shinyApp(ui = ui, server = server)
