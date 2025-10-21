library(shiny)
library(tidyverse)
library(jsonlite)
library(httr)
library(sf)
library(DT)
library(plotly)
library(leaflet)
source("Dashboard/ui.R")

library(shiny)
library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(leaflet)

server <- function(input, output) {
  
  # Fetch and process CDC H5 wastewater data
  fetch_data <- reactive({
    api_url <- "https://data.cdc.gov/resource/mtpu-urpp.json?$limit=50000"
    res <- httr::GET(api_url)
    stop_for_status(res)
    df <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"), flatten = TRUE)
    
    # Clean & standardize
    df <- df %>%
      mutate(
        date = ymd(collection_week_end_date),
        latitude = as.numeric(latitude),
        longitude = as.numeric(longitude),
        h5_detected = detection_result == "Detected"
      ) %>%
      filter(!is.na(latitude), !is.na(longitude), !is.na(date))
    
    df
  })
  
  # Aggregate data by site within chosen date range
  filtered_data <- reactive({
    df <- fetch_data()
    df %>%
      filter(date >= input$dateRange[1], date <= input$dateRange[2]) %>%
      group_by(site_id, site_name, state, latitude, longitude) %>%
      summarise(
        detections = sum(h5_detected, na.rm = TRUE),
        total_samples = n(),
        .groups = "drop"
      )
  })
  
  # Render the map
  output$distPlot <- renderLeaflet({
    data <- filtered_data()
    
    # Define color palette (green → red based on detections)
    pal <- colorNumeric(
      palette = "YlOrRd",
      domain = data$detections
    )
    
    leaflet(data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        ~longitude, ~latitude,
        color = ~pal(detections),
        radius = ~pmax(3, sqrt(detections) * 2),
        stroke = FALSE,
        fillOpacity = 0.8,
        popup = ~paste0(
          "<b>", site_name, "</b><br>",
          state, "<br>",
          "Detections: ", detections, "<br>",
          "Total Samples: ", total_samples
        )
      ) %>%
      addLegend("bottomright",
                pal = pal,
                values = ~detections,
                title = "H5 Detections",
                opacity = 1)
  })
}