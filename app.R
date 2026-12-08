library(shiny)
library(tidyverse)
library(sf)
library(leaflet)

# load data
school_years_combined <- readRDS("school_years.rds")
school_map <- readRDS("school_map.rds")
county_years_combined <- readRDS("county_years_combined.rds")
school_county_map <- readRDS("county_map.rds")

# school map colors
school_colors <- colorNumeric(
  palette = "mako",
  domain = school_map$avg_percent,
  reverse = TRUE
)

# county map colors 
county_colors <- colorNumeric(
  palette = "mako",
  domain = school_county_map$avg_percent,
  reverse = TRUE
)
  
# UI
  ui <- fluidPage(
    
# Application title
    titlePanel("Public School Enrollment in the US"),
    
# Sidebar with geographic selection
    sidebarLayout(
      sidebarPanel(
        strong("Research Question:"),
p("How has the percentage of K-12 students enrolled 
  in public schools changed from 2009 to 2024, and 
  how have these trends varied across U.S. states 
  and counties?"),
        
        radioButtons(inputId = "geography",
                     label = "Which Geographic Level would you like to analyze?",
                     choices = c("State", "County")),
        
        helpText("This Shiny App explores trends in K-12 public 
         school enrollment across the United States from 
         2009 to 2024. You may select a geographic level (state or county) 
         to view its enrollment trends. 
         The map displays the average percentage of K-12 
         students enrolled in US
         public schools over the 16 year period."),
        
        helpText("Source: U.S. Census Bureau, American 
         Community Survey (ACS) 5-year estimates, 
         Table B14002.")
      ),
      
      # map and enrollment trends
      mainPanel(
        leafletOutput("map"),
        plotOutput("enrollment_plot")
      )
    )
  )

  # Define server logic
  server <- function(input, output) {
    
    # interactive map
    output$map <- renderLeaflet({
      
      if (input$geography == "State") {
        
        leaflet(school_map) |>
          setView(lng = -98, lat = 39, zoom = 4) |>
          addPolygons(
            fillColor = ~school_colors(avg_percent),
            fillOpacity = 1,
            color = "black",
            weight = 1.5,
            label = ~paste(STUSPS, round(avg_percent, 2), "%"),
            popup = ~paste(NAME.x, round(avg_percent, 2), "%"),
            layerId = ~GEOID
          ) |>
          addLegend(
            pal = school_colors,
            values = ~avg_percent,
            title = "Avg Public Enrollment (%)"
          )
        
      } else {
        
        leaflet(school_county_map) |>
          setView(lng = -98, lat = 39, zoom = 4) |>
          addPolygons(
            fillColor = ~county_colors(avg_percent),
            fillOpacity = 1,
            color = "black",
            weight = 1,
            label = ~paste(NAME, round(avg_percent, 2), "%"),
            popup = ~paste(NAME, round(avg_percent, 2), "%"),
            layerId = ~GEOID
          ) |>
          addLegend(
            pal = county_colors,
            values = ~avg_percent,
            title = "Avg Public Enrollment (%)"
          )
      }
    })
    
    # enrollment 2009-2024
    output$enrollment_plot <- renderPlot({
      req(input$map_shape_click)
      
      if (input$geography == "State") {
        enrollment_data <- school_years_combined
      } else {
        enrollment_data <- county_years_combined
      }
      
      enrollment_data |>
        filter(GEOID == input$map_shape_click$id) |>
        ggplot(aes(x = year, y = percent)) +
        geom_line() +
        geom_point() +
        labs(
          title = "Public School Enrollment Over Time",
          x = "Year",
          y = "Public School Enrollment (%)"
        ) +
        theme_minimal()
    })
    
  }
  
  # Run the application
  shinyApp(ui = ui, server = server)
