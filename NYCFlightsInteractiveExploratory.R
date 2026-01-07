library(shiny)
library(dplyr)
library(ggplot2)
library(nycflights13)


ui <- fluidPage(
  titlePanel("Final Project Shiny App - NYC Flights 2013"), # app title
  tags$p(tags$em("Dataset Used: nycflights13")), 
  
  tabsetPanel(
    
    # tab 1, flight explorer - w scatterplot, histogram, and analysis (t test, lin reg))
    tabPanel("flight explorer",
             sidebarLayout(
               
               # left side controls
               sidebarPanel(
                 selectInput("carrier", "airline carrier:", choices = unique(flights$carrier), selected = "AA", multiple = TRUE) # pick carriers (multiple opts possible)
                 ,selectInput("origin", "origin airport:", choices = unique(flights$origin), selected = "JFK", multiple = TRUE) # pick origins (same as ^)
                 ,dateRangeInput("dateRange", "date range:", start = "2013-01-01", end = "2013-12-31") # date
                 ,selectInput("plotType", "plot type:", choices = c("Scatterplot", "Histogram")) # scatter/histogram
                 ,selectInput("indepVar", "independent variable:", choices = setdiff(names(flights), "year"), selected = "dep_delay") # indep var
                 ,selectInput("depVar", "dependent variable:", choices = setdiff(names(flights), "year"), selected = "arr_delay")# dep var
                 #,selectInput("xvar", "x variable:", choices = setdiff(names(flights), "year"), selected = "dep_delay") # x var
                 #,selectInput("yvar", "y variable (scatterplot only):", choices = setdiff(names(flights), "year"), selected = "arr_delay") # y var
                 ,checkboxInput("useShapes", "Use different shapes for origin airports", value = TRUE) #origin airport shapes
                 ,selectInput("testType", "statistical test:", choices = c("t-test", "Linear Regression", "ANOVA")) # the stats test
                 #,selectInput("testX", "test x variable:", choices = setdiff(names(flights), "year"), selected = "dep_delay") # x var for test
                 #,selectInput("testY", "test y variable:", choices = setdiff(names(flights), "year"), selected = "arr_delay") # y var for test
               ),
               
               # right side o/p area
               mainPanel(
                 verbatimTextOutput("summaryInfo") # shows text summary of selected data - text
                 ,tabsetPanel(
                   tabPanel("plot", plotOutput("flightPlot")) # chart - user chose
                   ,tabPanel("analysis",
                             verbatimTextOutput("statOutput"), # stat test results
                             
                             # anova selected - boxplot
                             conditionalPanel(
                               condition = "input.testType == 'ANOVA'",
                               plotOutput("anovaPlot")
                             ),
                             
                             # lin reg selected - scatter w/ line
                             conditionalPanel(
                               condition = "input.testType == 'Linear Regression'",
                               plotOutput("regressionPlot")
                             ),
                             
                             # t-test selected - density
                             conditionalPanel(
                               condition = "input.testType == 't-test'",
                               plotOutput("ttestPlot")
                             )
                   )
                 )
               )
             )
    ),
    
    # tab 2: time series chart
    tabPanel("flight time series",
             sidebarLayout(
               sidebarPanel(
                 selectInput("ts_carrier", "select carrier(s):", choices = unique(flights$carrier), selected = "AA", multiple = TRUE) # pick carriers for times eries
                 ,radioButtons("ts_interval", "time interval:", choices = c("monthly" = "month", "daily" = "day"), selected = "month") # pick interval (freq)
                 ,selectInput("ts_metric", "delay metric:", choices = c("arrival delay" = "arr_delay", "departure delay" = "dep_delay"), selected = "arr_delay") # delay type
               ),
               mainPanel(
                 plotOutput("tsPlot") # ts line plot over
               )
             )
    )
  )
)


# okay server now
server <- function(input, output) {
  # data from filters
  filteredData <- reactive({
    flights %>% # from pipelines pptx
      filter(
        # %in% in dplyr ppt --> "returns TRUE if an element is in the set."
        carrier %in% input$carrier # carrier
        ,origin %in% input$origin # origin
        ,time_hour >= as.POSIXct(input$dateRange[1]) # start time
        ,time_hour <= as.POSIXct(input$dateRange[2]) # end time
      )
  })
  
  # curr dataset summary
  output$summaryInfo <- renderPrint({
    df <- filteredData()
    n_flights <- nrow(df) # how many flights
    carriers <- unique(df$carrier) # which airlines
    origins <- unique(df$origin) # which airports
    date_range <- range(df$time_hour, na.rm = TRUE) # earliest to latest
    
    # summatry
    cat("Flight Data Summary\n")
    cat("-------------------\n")
    cat("Flights Selected:", n_flights, "\n")
    cat("Carrier(s):", paste(carriers, collapse = ", "), "\n")
    cat("Origin(s):", paste(origins, collapse = ", "), "\n")
    cat("Date Range:", format(date_range[1]), "to", format(date_range[2]), "\n")
  })
  
  # chart o/p
  output$flightPlot <- renderPlot({
    df <- filteredData()
    if (input$plotType == "Scatterplot") {
      if (input$useShapes) {
        # shapes by origin
        ggplot(df, aes_string(x = input$indepVar, y = input$depVar, color = "carrier", shape = "origin")) +
          geom_point(size = 1.5, alpha = 0.6) +
          labs(
            title = paste("Scatterplot of", input$depVar, "vs", input$indepVar),
            x = input$indepVar,
            y = input$depVar,
            color = "Carrier",
            shape = "Origin"
          ) +
          theme_minimal() # ggplot theme
      } else {
        # shapes not used
        ggplot(df, aes_string(x = input$indepVar, y = input$depVar, color = "carrier")) +
          geom_point(size = 1.5, alpha = 0.6) +
          labs(
            title = paste("Scatterplot of", input$depVar, "vs", input$indepVar),
            x = input$indepVar,
            y = input$depVar,
            color = "Carrier"
          ) +
          theme_minimal()
      }
    } else {
      ggplot(df, aes_string(x = input$indepVar)) +
        geom_histogram(bins = 30, fill = "lightpink2", color = "maroon4") +
        labs(
          title = paste("Histogram of", input$indepVar),
          x = input$indepVar,
          y = "Count"
        ) +
        theme_minimal()
    }
  })
  
  # statistical analysis o/p
  output$statOutput <- renderPrint({
    df <- filteredData()
    x <- df[[input$indepVar]] # x var for test
    y <- df[[input$depVar]] # y var for test
    
    if (input$testType == "t-test") {
      if (is.numeric(x)) {
        t.test(x, mu = mean(x, na.rm = TRUE))
      } else {
        "X must be numeric for t-test" # error
      }
    } else if (input$testType == "Linear Regression"){
      if (is.numeric(x) && is.numeric(y)) {
        summary(lm(y ~ x))
      } else {
        "X and Y must be numeric for regression" # error
      }
    } else if (input$testType == "ANOVA") {
      if (is.numeric(y)) {
        fit <- aov(y ~ as.factor(x), data = df)
        summary(fit)
      } else {
        "Y must be numeric for ANOVA"
      }
    }
  })
  
  
  # BOX: anova
  output$anovaPlot <- renderPlot({
    req(input$testType == "ANOVA")
    
    df <- filteredData()
    x <- df[[input$indepVar]]
    y <- df[[input$depVar]]
    
    if (is.numeric(y)) {
      ggplot(df, aes(x = as.factor(x), y = y, fill = as.factor(x))) +
        geom_boxplot(alpha = 0.7) +
        labs(
          title = paste("Boxplot of", input$depVar, "by", input$indepVar),
          x = input$indepVar,
          y = input$depVar,
          fill = input$indepVar
        ) +
        theme_minimal()
    }
  })
  
  # for lin reg like ^ is for anova
  output$regressionPlot <- renderPlot({
    req(input$testType == "Linear Regression")
    
    df <- filteredData()
    x <- df[[input$indepVar]]
    y <- df[[input$depVar]]
    
    if (is.numeric(x) && is.numeric(y)) {
      ggplot(df, aes_string(x = input$indepVar, y = input$depVar)) +
        geom_point(alpha = 0.3, color = "lightpink2") + # fill
        geom_smooth(method = "lm", se = TRUE, color = "maroon4") + # outline
        labs(
          title = paste("Regression Line:", input$depVar, "vs", input$indepVar),
          x = input$indepVar,
          y = input$depVar
        ) +
        theme_minimal()
    }
  })
  
  # for t t est: density
  output$ttestPlot <- renderPlot({
    req(input$testType == "t-test")
    
    df <- filteredData()
    x <- df[[input$indepVar]]
    
    if (is.numeric(x)) {
      ggplot(df, aes(x = x)) +
        geom_density(fill = "lightpink2",color = "maroon4", alpha = 0.5) + # line is maroon 4, filled wirth light pink
        geom_vline(aes(xintercept = mean(x, na.rm = TRUE)), color = "seagreen", linetype = "dashed") + # dashed line is sea green
        labs(
          title = paste("Density of", input$indepVar),
          x = input$indepVar,
          y = "Probability Density"
        ) +
        theme_minimal()
    }
  })
  
  
  
  # time series line plot o/p
  output$tsPlot <- renderPlot({
    req(input$ts_carrier) # must select at least 1
    
    df <- flights %>%
      filter(carrier %in% input$ts_carrier) %>%
      mutate(date = as.Date(time_hour)) # convert to date
    
    if (input$ts_interval == "month") {
      df <- df %>% mutate(period = format(date, "%Y-%m"))
      x_scale <- scale_x_discrete() # do we need date scale here?? n
    } else {
      df <- df %>% mutate(period = date) # use actual Date obj
      x_scale <- scale_x_date(date_breaks = "2 weeks", date_labels = "%b %d") # bi weekly
    }
    
    metric <- input$ts_metric # get delay type
    
    df_summary <- df %>%
      group_by(carrier, period) %>%
      summarise(mean_delay = mean(.data[[metric]], na.rm = TRUE), .groups = "drop") # avg of ^ delay
    
    # axis label
    if (metric == "arr_delay") {
      y_label <- "Mean Arrival Delay (Min)"
    } else {
      y_label <- "Mean Departure Delay (Min)"
    }
    
    
    # https://ggplot2.tidyverse.org/reference/scale_date.html
    ggplot(df_summary, aes(x = period, y = mean_delay, color = carrier, group = carrier)) +
      geom_line() +
      geom_point(size = 1) +
      labs(title = "Average Delay Over Time", x = "Date", y = y_label) +
      x_scale + # smart scale logic
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

# run - IF LAGGING, uncomment line below!
#options(shiny.launch.browser = TRUE) # opening in browser works better, but not needed!
shinyApp(ui = ui, server = server)

