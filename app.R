library(shiny)
library(leaflet)
library(sf)
library(dplyr)


# Load all data layers (by shapefile folder name)
soft_story <- read_sf("Soft-Story Properties_20260511") %>% 
    filter(status == "Non-Compliant")
soil_liq <- read_sf("Soil Liquefaction Hazard Zone_20260511") 
tsunami <- read_sf("Tsunami Inundation Hazard Zone (2021 Update)_20260511")
landslide <- read_sf("Landslide Susceptibility Hazard Zones_20260511") %>% 
    filter(gridcode >= 8)
flood <- read_sf("100-Year Storm Flood Risk Zone (July 2022)_20260504")
dam_res <- read_sf("Dam or Reservoir Failure Hazard Zone_20260504")

# Subset tsunami and soil liquefaction to SF boundaries
sf_area <- read_sf("Analysis Neighborhoods_20260511") %>% 
    st_union() %>% 
    st_make_valid()
soil_liq <- st_make_valid(soil_liq) %>% 
    st_intersection(sf_area)
tsunami <- st_make_valid(tsunami) %>% 
    st_intersection(sf_area)

# List of polygon layers for the group selector
layers_list <- list(soil_liq, tsunami, landslide, flood, dam_res)

# Define choices for the group selectors and group colors for the map
choices = c("None", "Group1", "Group2", "Group3")
# Dark2 palette from ColorBrewer
group_cols = c(None = NA, Group1 = "#1b9e77",
               Group2 = "#d95f02", Group3 = "#7570b3")
legend_style = "width: 20px; height: 20px; opacity: 0.5; background-color: "

ui <- fluidPage(
    titlePanel("SafeHome Layers Test Map"),
    sidebarLayout(
        sidebarPanel(
            selectInput("soil_liq", "Soil Liquefaction", choices),
            selectInput("tsunami", "Tsunami", choices),
            selectInput("landslide", "Landslide", choices),
            selectInput("flood", "100-Year Storm", choices),
            selectInput("dam_res", "Reservoir Failure", choices),
            actionButton("update", "Update Map")
        ),
        mainPanel(
            # Legend
            fluidRow(
                column(width = 3, div(style = paste0(legend_style, group_cols["Group1"])),
                       "Group 1"),
                column(width = 3, div(style = paste0(legend_style, group_cols["Group2"])),
                       "Group 2"),
                column(width = 3, div(style = paste0(legend_style, group_cols["Group3"])),
                       "Group 3"),
            ),
            # Map
            leafletOutput("map", height = "500px")
        )
    )
)


server <- function(input, output) {
    
    output$map <- renderLeaflet({
        # Make map dependent on update button
        input$update
        # Isolate is necessary so map doesn't reload on each selection
        sel_groups <- isolate(c(input$soil_liq, input$tsunami, input$landslide,
                                input$flood, input$dam_res))
        sel_colors <- unname(group_cols[sel_groups])
        
        safehome_map <- leaflet() %>% 
            addProviderTiles(provider = "CartoDB.Positron") %>% 
            addCircleMarkers(data = soft_story, radius = 3, opacity = 0.8,
                             color = NA, fillColor = "black", group = "Soft-Story")
        # Add each polygon layer based on group selections
        for (i in seq_along(sel_groups)) {
            if(sel_groups[i] != "None") {
                safehome_map <- safehome_map %>% 
                    addPolygons(data = layers_list[[i]], group = sel_groups[i],
                                opacity = 0.8, color = NA, fillColor = sel_colors[i])
            }
        }
        # Add layer group selector in the map corner
        safehome_map %>% 
            addLayersControl(
                overlayGroups = c("Soft-Story", "Group1", "Group2", "Group3")
            )
    })
    
}


shinyApp(ui = ui, server = server)
