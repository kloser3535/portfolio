# (0) load packages
library(shiny)
library(tidyverse)
library(DT)
library(plotly)
library(bslib)

# (0) read in data
setwd("C:/Users/klose/OneDrive/Documents/DSS 445/datasets/")
countries <- read_csv("gapminder_sample.csv")

# (0) preview data
glimpse(countries)
summary(countries)
View(countries)

# Part 1 - UI (User Interface)
ui <- fluidPage(
  
  # Customize theme (with preset "minty" theme)
  theme = bs_theme(
    version = 5,
    bootswatch = "minty"
  ),
  
  # App title (top of the page)
  titlePanel("Economic and Demographic Metrics by Country"),
  
  # Sidebar layout: filters on the left, outputs on the right
  sidebarLayout(
    
    # ---- Sidebar: user controls --------------------------
    sidebarPanel(
      helpText("Use this app to visualize GDP per capita, life expectancy, and population for countries in Europe and Asia. Filter the countries' data by continent and year. There is new data every 5 years. For a more detailed view of your filtered data, click on the Data tab and search for records or sort them by specific variables."),
      
      # Continent filter (with an "All" option)
      selectInput(
        inputId = "continent",
        label = "Continent:",
        choices = c("All", sort(unique(countries$continent))),
        selected = "All"
      ),
      
      # Year slider (can only select one year)
      sliderInput(
        inputId = "year",
        label = "Year (move by increments of 5 years):",
        min = min(countries$year),
        max = max(countries$year),
        value = max(countries$year),
        step = 5,
        sep=""
      ),
      
      # Choose plot
      radioButtons(
        inputId = "plot_type",
        label = "Plot type:",
        choices = c("Scatterplot of GDP per Capita vs. Life Expectancy", "Histgram of Population"),
        selected = "Scatterplot of GDP per Capita vs. Life Expectancy"
      )
    ),
    
    # ---- Main panel: outputs -----------------------------
    mainPanel(
      tabsetPanel(
        tabPanel("Plot", plotlyOutput("main_plot")),
        tabPanel("Summary", verbatimTextOutput("summary_text")),
        tabPanel("Data", DT::dataTableOutput("data_table"))
      )
    )
  )
)

# (3) Reactive Outputs
server <- function(input, output, session) {
    filtered_data <- reactive({
    dat <- countries
    # Filter by continent (only if "All" is NOT selected)
    if (input$continent != "All") {
      dat <- dat %>% 
        filter(continent == input$continent)
    }
    
    # Filter by year, using the slider value
    dat <- dat %>% 
      filter(
        year == input$year
      )
    
    dat
  })
  
  # Main plot output
  output$main_plot <- renderPlotly({
    dat <- filtered_data()  
    
    # If no rows after filtering, show a friendly message
    if (nrow(dat) == 0) {
      plot.new()
      title("No data available with current filters.\nTry changing your continent and year selections.")
      return()
    }
    
    # Choose the plot type based on the radio button
    if (input$plot_type == "Scatterplot of GDP per Capita vs. Life Expectancy") {
      
      p <- ggplot(dat, aes(x = gdpPercap, y = lifeExp, text = paste("Country:", country, "<br>GDP per Capita:", scales::comma(gdpPercap, accuracy = 0.01), "<br>Life Expectancy:", round(lifeExp, 2)))) +
        geom_point(aes_string(color = "continent"), alpha = 0.8) +
        labs(x = "GDP per Capita", y = "Life Expectancy") +
        theme_minimal()
      ggplotly(p, tooltip="text")
      
    } else {
      
      p <- ggplot(dat, aes_string(x = "pop")) +
        geom_histogram(aes(text = after_stat(
          paste0( 
                 "Frequency: ", count
                 )
          )), 
          bins = 8, 
          color = "black", 
          fill = "lightblue"
        ) +
        scale_x_continuous(labels = scales::comma) +
        labs(x = "Population", y = "Frequency") +
        theme_minimal()
      ggplotly(p, tooltip = "text")
      
    }
  })
  
  # Summary Text Output
  output$summary_text <- renderPrint({
    dat <- filtered_data()
    
    # Number of continents selected, year selected, and number of countries shown
    cat("You selected", 
        n_distinct(dat$continent), 
        "continents and the year",
        input$year,
        ". There are",
        nrow(dat),
        "countries represented in your plots.\n\n")
    cat("Summary of GDP per Capita:\n")
    print(summary(dat$gdpPercap))
    cat("\nSummary of Life Expectancy:\n")
    print(summary(dat$lifeExp))
    cat("\nSummary of Population:\n")
    pop_summary <- summary(dat$pop)
    
    formatted_pop <- format(
      pop_summary,
      scientific = FALSE,
      big.mark = ","
    )
    
    cat(
      paste(names(pop_summary), collapse = "     "),
      "\n",
      paste(trimws(formatted_pop), collapse = "  ")
    )
  })
  
  # Data Table
  output$data_table <- DT::renderDataTable({
    dat <- filtered_data()
    dat
  })
}

# Run the app
shinyApp(ui = ui, server = server)
