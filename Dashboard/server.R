library(shiny)
library(tidyverse)
library(jsonlite)
library(httr)
library(sf)
library(DT)
library(plotly)
library(leaflet)
source("script.R")

#API fetching
get_cdc_data <- function() {
  url <- "https://data.cdc.gov/resource/mtpu-urpp.json"
  response <- httr::GET(url)
  
  if (response$status_code == 200) {
    data_raw <- content(response, as = "text", encoding = "UTF-8")
    df <- jsonlite::fromJSON(data_raw, flatten = TRUE) %>%
      mutate(sample_collect_date = as.Date(sample_collect_date),
             pcr_target_avg_conc = as.numeric(pcr_target_avg_conc),
             flow_rate = as.numeric(flow_rate),
             population_served = as.numeric(population_served),
             rec_eff_percent = as.numeric(rec_eff_percent),
             pcr_target = tolower(pcr_target))  # Normalize strings
    
    return(df)
  } 
  else {
    warning("Data could not be retrieved. Status: ", response$status_code)
    return(NULL)
  }
}



# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Bird Influenza-A Wastewater Surveillance"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("bins",
                        "Number of bins:",
                        min = 1,
                        max = 50,
                        value = 30)
        ),

        # Show a plot of the generated distribution
        mainPanel(
           plotOutput("distPlot")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        # generate bins based on input$bins from ui.R
        x    <- faithful[, 2]
        bins <- seq(min(x), max(x), length.out = input$bins + 1)

        # draw the histogram with the specified number of bins
        hist(x, breaks = bins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
