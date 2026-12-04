library(shiny) 
library(leaflet)
library(sf)
library(tidyverse)

# ------------------------------------------------------------------------------
# SET UP DATA ##################################################################
# ------------------------------------------------------------------------------

ecoregions <- st_read("data/external-data/meow_ecos.shp") %>%
  rename(ecoregion_id = ECO_CODE_X) 
ecoregions$ecoregion_id <- as.integer(ecoregions$ecoregion_id) 

spp <- read_csv("data/species_ecoregions.csv") 
spp$ecoregion_id <- as.integer(spp$ecoregion_id) 

ecoregions_spp <- ecoregions %>%
  left_join(spp, by = "ecoregion_id")

richness_lookup <- spp %>%
  count(ecoregion_id, name = "overall")

group_lookup <- spp %>%
  count(ecoregion_id, taxonomic_group, name = "richness")


# ------------------------------------------------------------------------------
# DEFINE UI ####################################################################
# ------------------------------------------------------------------------------
ui <- fluidPage(
  
  #titlePanel("Interactive geographic search"), #title at the top of the app
  
  fluidRow(
    
    column(
      4,
      
      # Species search
      selectizeInput(
        "species_search",
        "Highlight ecoregions containing species",
        choices = c("Type a species name..." = "", sort(unique(spp$species))),
        selected = "",
        multiple = FALSE,
        options = list(
          placeholder = "Type a species name..."
        )
      ),
      
      # Richness colouring
      selectInput(
        "colour_by",
        "Colour polygons by",
        choices = c(
          "None (Default)" = "none",
          "Overall species richness" = "overall",
          sort(unique(spp$taxonomic_group))
        ),
        selected = "none"
      ),
      
      # Clear button
      actionButton(
        "clear",
        "Clear map"
      )
      
    ),
    
    column(
      8,
      leafletOutput("map", height = "550px")
    )
    
  )
  
)



# ------------------------------------------------------------------------------
# SERVER #######################################################################
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  
  ## PLOT THE BASE MAP ---------------------------------------------------------
  output$map <- renderLeaflet({
    leaflet(ecoregions) %>% 
      addProviderTiles(providers$Esri.WorldGrayCanvas) %>% 
      setView(lng = 0, lat = 0, zoom = 2) %>% 
      addPolygons(
        layerId = ~ecoregion_id,
        fillColor = "steelblue",
        fillOpacity = 0.3,
        color = "black",
        weight = 1,
        group = "base_ecoregions"
      )
  })
  
  ## PLOT SPECIES DISTRIBUTIONS ------------------------------------------------
  observeEvent(input$species_search, {
    req(input$species_search != "")
    
    # Clear map click tracking when a user switches to species search
    selected_region(NULL)
    
    matching_ids <- spp %>% 
      filter(species == input$species_search) %>% 
      pull(ecoregion_id)
    
    highlight_poly <- ecoregions %>% 
      filter(ecoregion_id %in% matching_ids)
    
    leafletProxy("map") %>%
      clearGroup("highlight") %>%
      clearGroup("sp_richness") %>%
      clearGroup("base_ecoregions") %>%
      clearPopups() %>%
      removeControl("richness_legend") %>%
      addPolygons(
        data = ecoregions,
        layerId = ~ecoregion_id, 
        fillColor = "steelblue",
        weight = 1,
        color = "black",
        fillOpacity = 0.3,
        group = "base_ecoregions"
      ) %>%
      addPolygons(
        data = highlight_poly,
        layerId = ~ecoregion_id, 
        fillColor = "firebrick",
        weight = 1,
        color = "black",
        fillOpacity = 0.8,
        group = "highlight"
      )
  }, ignoreInit = TRUE)
  
  
  ## CALCULATE RICHNESS --------------------------------------------------------
  richness_data <- reactive({
    req(input$colour_by)
    
    if (input$colour_by == "none") {
      return(NULL)
    }
    
    if (input$colour_by == "overall") {
      filtered_spp <- spp
    } else {
      filtered_spp <- spp %>% filter(taxonomic_group == input$colour_by)
    }
    
    counts <- filtered_spp %>%
      group_by(ecoregion_id) %>%
      summarise(richness = n_distinct(species), .groups = "drop")
    
    map_data <- ecoregions %>%
      left_join(counts, by = "ecoregion_id") 
    
    return(map_data)
  })
  
  ## PLOT RICHNESS -------------------------------------------------------------
  observeEvent(input$colour_by, {
    
    leafletProxy("map") %>%
      clearGroup("base_ecoregions") %>% 
      clearGroup("highlight") %>% 
      clearGroup("sp_richness") %>% 
      clearPopups()
    
    # If a user selects a richness category, reset the species search dropdown 
    # Check to prevent infinite loops (only update if it isn't already empty)
    if (input$colour_by != "none" && input$species_search != "") {
      updateSelectizeInput(session, "species_search", selected = "")
    }
    
    if (input$colour_by == "none") {
      leafletProxy("map") %>%
        clearControls() %>% 
        addPolygons(
          data = ecoregions,
          layerId = ~ecoregion_id,
          fillColor = "steelblue", 
          weight = 1,
          color = "black",
          fillOpacity = 0.3,
          group = "base_ecoregions"
        )
      return()
    }
    
    df <- richness_data()
    req(df)
    
    # NEW: Define a palette that colors true 0 values with the gradient,
    # but handles NA values using a specific neutral grey color.
    pal <- colorNumeric(
      palette = "YlOrRd", 
      domain = df$richness,
      na.color = "white" # Style for "No Data" regions
    )
    
    # NEW: Clean up hover labels for regions without any data
    hover_labels <- ifelse(
      is.na(df$richness), 
      "No Data Available", 
      paste0("Richness: ", df$richness)
    )
    
    leafletProxy("map") %>%
      clearControls() %>% 
      addPolygons(
        data = df,
        layerId = ~ecoregion_id,
        fillColor = ~pal(richness),
        weight = 1,
        color = "black",
        fillOpacity = 0.7,
        label = hover_labels, # Cleaner user feedback on hover
        group = "sp_richness"
      ) %>%
      addLegend(
        pal = pal,
        values = df$richness,
        title = paste(input$colour_by, "Richness"),
        position = "bottomright",
        layerId = "richness_legend",
        opacity = 0.7
      )
  }, ignoreInit = TRUE)
  
  
  ## CLICK ON THE MAP TO SELECT AND DISPLAY POPUP SUMMARY ----------------------
  selected_region <- reactiveVal(NULL)
  
  observeEvent(input$map_shape_click, {
    click <- input$map_shape_click
    
    # Safeguard: Ignore clicks that don't match a valid ecoregion ID
    req(click$id %in% ecoregions$ecoregion_id)
    
    if (!is.null(selected_region()) && selected_region() == click$id) {
      return()
    }
    
    leafletProxy("map") %>% 
      clearGroup("highlight") %>% 
      clearGroup("sp_richness")
    
    selected_region(click$id)
    selected_poly <- ecoregions[ecoregions$ecoregion_id == click$id, ]
    
    leafletProxy("map") %>%
      clearGroup("base_ecoregions") %>%
      removeControl("richness_legend") %>%
      addPolygons(
        data = ecoregions,
        layerId = ~ecoregion_id, 
        fillColor = "steelblue",
        weight = 1,
        color = "black",
        fillOpacity = 0.3,
        group = "base_ecoregions"
      ) %>%
      addPolygons(
        data = selected_poly,
        layerId = ~ecoregion_id, # Good practice to keep IDs consistent here too
        fillColor = "gold",
        weight = 2,
        color = "darkorange3",
        fillOpacity = 0.7,
        group = "highlight"
      )
    
    ## Species summary
    summary <- spp %>% 
      filter(ecoregion_id == selected_region()) %>% 
      count(taxonomic_group, name = "Species")
    
    ## Ecoregion name
    region_name <- ecoregions %>% 
      filter(ecoregion_id == selected_region()) %>% 
      pull(ECOREGION)
    
    ## Build conditional content
    if (nrow(summary) == 0) {
      content_body <- "<p style='color: #666; font-style: italic;'>No Data Available</p>"
    } else {
      summary_table <- paste0(
        "<table style='border-collapse:collapse;'>",
        "<tr><th align='left'>Taxonomic group&nbsp;&nbsp;</th><th align='right'>Species</th></tr>",
        paste0(
          "<tr><td>", summary$taxonomic_group, "</td><td align='right'>", summary$Species, "</td></tr>",
          collapse = ""
        ),
        "</table>"
      )
      content_body <- paste0("<b>Number of species per taxonomic group</b><br><br>", summary_table)
    }
    
    # Combine headers with either the table or the "No Data" note
    popup <- paste0(
      "<b>Ecoregion ", selected_region(), ": ", region_name, "</b><br><br>",
      content_body
    )
    
    leafletProxy("map") %>% 
      clearPopups() %>% 
      addPopups(
        lng = click$lng, 
        lat = click$lat, 
        popup = popup
      )
  })

  
  ## CLEAR MAP BUTTON ----------------------------------------------------------
  observeEvent(input$clear, {
    updateSelectizeInput(session, 
                         "species_search",
                         selected = "")
    updateSelectInput(session,
                      "colour_by",
                      selected = "none")
    
    # Clear popup overlays alongside tracking variables
    leafletProxy("map") %>% 
      clearGroup("highlight") %>% 
      clearPopups()
    
    selected_region(NULL)
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
