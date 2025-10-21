# app.R
library(shiny)
library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(leaflet)
library(sf)
library(tigris)

options(tigris_use_cache = TRUE)

ui <- fluidPage(
  titlePanel("Avian Influenza H5 Wastewater Detections (CDC)"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("dateRange",
                  "Select sample date range:",
                  min = as.Date("2024-01-01"),
                  max = Sys.Date(),
                  value = c(Sys.Date() - 90, Sys.Date()),
                  timeFormat = "%Y-%m-%d")
    ),
    mainPanel(
      leafletOutput("distPlot", height = 600)
    )
  )
)

server <- function(input, output) {
  
  # ---- Fetch and preprocess ----
  fetch_data <- reactive({
    api_url <- "https://data.cdc.gov/resource/mtpu-urpp.json?$limit=50000"
    res <- httr::GET(api_url)
    stop_for_status(res)
    df <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"), flatten = TRUE)
    
    df %>%
      mutate(
        date = suppressWarnings(ymd(sample_collect_date)),
        fips = as.character(county_fips),
        h5_related = grepl("H5", pcr_target, ignore.case = TRUE),
        concentration = as.numeric(pcr_target_avg_conc)
      ) %>%
      filter(!is.na(date), !is.na(fips), h5_related)
  })
  
  # ---- Aggregate by county ----
  summarized <- reactive({
    df <- fetch_data() %>%
      filter(date >= input$dateRange[1], date <= input$dateRange[2])
    
    df %>%
      group_by(fips) %>%
      summarise(mean_conc = mean(concentration, na.rm = TRUE),
                n_samples = n(),
                .groups = "drop")
  })
  
  # ---- Map rendering ----
  output$distPlot <- renderLeaflet({
    df <- summarized()
    
    # Load county geometries
    counties <- tigris::counties(cb = TRUE, year = 2023) %>%
      st_as_sf() %>%
      mutate(GEOID = as.character(GEOID))
    
    merged <- counties %>%
      left_join(df, by = c("GEOID" = "fips"))
    
    pal <- colorNumeric("YlOrRd", domain = merged$mean_conc, na.color = "#CCCCCC")
    
    leaflet(merged) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(mean_conc),
        color = "#444444", weight = 0.5, fillOpacity = 0.7,
        popup = ~paste0(
          "<b>", NAME, " County, ", STATEFP, "</b><br>",
          "Avg H5 Concentration: ", round(mean_conc, 2), "<br>",
          "Samples: ", n_samples
        )
      ) %>%
      addLegend("bottomright", pal = pal, values = merged$mean_conc,
                title = "Mean H5 Concentration", opacity = 1)
  })
}

shinyApp(ui = ui, server = server)
