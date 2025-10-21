library(shiny)
library(leaflet)

ui <- fluidPage(
  titlePanel("Avian Influenza H5 Wastewater Detections (CDC)"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("dateRange",
                  "Select week ending date range:",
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
