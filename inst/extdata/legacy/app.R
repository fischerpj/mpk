#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(dplyr)

## DATA is Key
# Read the GeoJSON data
cadastre_sf <- sf::st_read("inst/extdata/cadastre-34172-parcelles.json") 

# Define UI for application that draws a histogram
ui <- fluidPage(
  # Application title
  titlePanel("Cadastre Viewer – Montpellier"),
  sidebarLayout(
    sidebarPanel(
      textInput("section", "Section:", 
                value = "IW|IV"),
      sliderInput("contenance", "Contenance:", 
                  300,
                  800,
                  500,
                  step=NULL,
                  round=1,
                  ticks=FALSE),
      numericInput("exact_contenance", "Exact Sqm (optional):", value = NA, min = 0)
    ),
    mainPanel(
      leafletOutput("map", height = "600px")
    )
  )
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {
  filtered_data <- reactive({
    req(input$section)
    
    data <- cadastre_sf |>
      filter(stringr::str_detect(section,input$section))
    
    if (!is.na(input$exact_contenance)) {
      data <- data |>
        filter(contenance == input$exact_contenance)
    } else {
      data <- data |>
        filter(contenance >= input$contenance)
    }
    
    data
  })
  
  output$map <- renderLeaflet({
    leaflet() |>
      addTiles() |>
      addPolygons(data = cadastre_sf, color = "gray", weight = 1, fillOpacity = 0.2,
                  label = ~paste("Section:", section, "<br>Parcelle:", numero, "<br>Contenance:", contenance))  |>
      setView(lng = 3.8777, lat = 43.6119, zoom = 15)
  })
  
  observe({
    
####    
    # Get bounding box
    bbox <- st_bbox(filtered_data())
    
    # Compute barycentre as midpoint of bbox
    mean_lon <- (bbox["xmin"] + bbox["xmax"]) / 2
    mean_lat <- (bbox["ymin"] + bbox["ymax"]) / 2
    
    # Create point geometry
    barycentre <- st_point(c(mean_lon, mean_lat)) |> st_sfc(crs = st_crs(filtered_data()))
    coords <- st_coordinates(barycentre)
    
    leafletProxy("map") |>
      clearShapes() |>
      addPolygons(data = filtered_data(), color = "blue", weight = 2, fillOpacity = 0.4,
                  label = ~paste("Section:", section, "<br>Parcelle:", numero, "<br>Contenance:", contenance))  |>
##      setView(lng = 3.8777, lat = 43.6119, zoom = 15)
      setView(lng = coords[1, "X"], lat = coords[1, "Y"], zoom = 15)
  })
}
# Run the application 
shinyApp(ui = ui, server = server)
