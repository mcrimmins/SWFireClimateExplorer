# ==============================================================================
# PROJECT: AZ/NM Fire-Climate Explorer
# PURPOSE: An interactive Shiny dashboard for visualizing the relationship 
#          between historical fire perimeters (MTBS) and antecedent seasonal 
#          climate anomalies (Z-scores) in Arizona and New Mexico.
# AUTHOR:  Mike Crimmins, University of Arizona, crimmins@arizona.edu, Gemini
# DATE:    January 2026
# DATA:    MTBS Fire Perimeters (1984-2021), PRISM Climate Data
# 
# Crimmins, M. A., H. M. E. Geli, C. Greene, M. Meko, and L. Prihodko, 2025:
# Changing Climate, Changing Fire: Understanding Ecosystem-Specific
# Fire–Climate Dynamics in Arizona and New Mexico. Earth Interact., 29, 250001,
# https://doi.org/10.1175/EI-D-25-0001.1.
# ==============================================================================

# --- 0. PRE-REQUISITES ---
library(shiny)     # Web framework
library(leaflet)   # Interactive mapping
library(sf)        # Spatial data handling
library(tidyverse) # Data manipulation & visualization
library(plotly)    # Interactive time-series plots
library(bslib)     # Modern UI styling (Bootstrap 5)

# Load processed climate and perimeter RData
# Ensure this file contains 'perimsCrop' and 'fireClim' objects
load("./data/SWFireClimate_data.RData")

# ==============================================================================
# START OF APPLICATION
# ==============================================================================

# --- 1. GLOBAL LOOKUP TABLE ---
# Maps technical variable names to user-friendly display labels
var_lookup <- c(
  "spi3"    = "SPI-3",
  "spei3"   = "SPEI-3",
  "tmeanZ"  = "Mean Temp",
  "vpdmaxZ" = "VPD-max (Aridity)",
  "hargZ"   = "Potential Evapotranspiration",
  "tdmeanZ" = "Dewpoint",
  "tmaxZ"   = "Max Temp",
  "tminZ"   = "Min Temp"
)

# --- 2. DATA PRE-PROCESSING ---
perimsCrop <- perimsCrop %>%
  mutate(Event_ID = as.character(Event_ID)) %>%
  filter(GROUPVEG %in% c("Shrubland", "Conifer", "Grassland")) %>%
  # Reverse sort: Largest fires drawn FIRST, smallest LAST (on top)
  arrange(desc(BurnBndAc)) %>%
  # Create a display name for the dropdown
  mutate(display_name = paste0(Incid_Name, " (", year, ")"))

fireClim <- fireClim %>%
  mutate(eco1 = as.character(eco1))

# --- 3. UI SECTION ---
ui <- page_navbar(
  title = "AZ/NM Fire-Climate Explorer",
  theme = bs_theme(
    bootswatch = "lux", # Try "flatly" or "sandstone" as well
    primary = "#A62C21", # Earthier fire red
    "navbar-bg" = "#2C3E50", # Optional: Midnight blue header bar
    base_font = font_google("Inter"),
    # Option A: Scales everything (text, padding, margins) proportionally
    font_scale = 0.85, 
    # Option B: Specifically sets the root font size
    #base_font_size = "0.9rem"
  ),
  
  nav_panel(NULL,
            layout_sidebar(
              sidebar = sidebar(
                selectizeInput("search_fire", "Select fire on map or find fire by name:",
                               choices = NULL, 
                               options = list(placeholder = 'Type fire name...')),
                selectInput("veg", "Filter by vegetation group:", 
                            choices = c("All", "Shrubland", "Conifer", "Grassland")),
                hr(),
                checkboxGroupInput("vars", "Seasonal Climate Variables:", 
                                   choices = NULL),
                hr()
              ),
              layout_column_wrap(
                width = 1/2, # Keeps the 50/50 split
                card(
                  full_screen = TRUE,
                  card_header("Fire Perimeters (MTBS 1984-2021)"),
                  leafletOutput("map", height = "450px")
                ),
                card(
                  card_header("Event Details"),
                  uiOutput("fire_stats")
                )
              ),
              card(
                full_screen = TRUE,
                card_header("Pre-fire Seasonal Climate Sequence"),
                plotlyOutput("antecedentPlot", height = "400px")
              )
            )
  )
)

# --- 4. SERVER SECTION ---
server <- function(input, output, session) {
  
  # 4a. Update Inputs
  observe({
    cols <- names(fireClim)
    tech_vars <- cols[cols %in% names(var_lookup)]
    ui_choices <- setNames(tech_vars, var_lookup[tech_vars])
    updateCheckboxGroupInput(session, "vars", choices = ui_choices, selected = c("vpdmaxZ", "spi3"))
    
    search_choices <- perimsCrop %>%
      arrange(desc(year), Incid_Name) %>%
      select(display_name, Event_ID) %>%
      deframe()
    
    updateSelectizeInput(session, "search_fire", 
                         choices = c("Select a fire..." = "", search_choices), 
                         server = TRUE)
  })
  
  # 4b. Sync Selection
  rv <- reactiveValues(selected_id = NULL)
  
  observeEvent(input$map_shape_click, {
    rv$selected_id <- input$map_shape_click$id
    updateSelectizeInput(session, "search_fire", selected = input$map_shape_click$id)
  })
  
  observeEvent(input$search_fire, {
    req(input$search_fire != "")
    rv$selected_id <- input$search_fire
  })
  
  filtered_perims <- reactive({
    if (input$veg == "All") return(perimsCrop)
    perimsCrop %>% filter(GROUPVEG == input$veg)
  })
  
  # 4c. Map Rendering
  output$map <- renderLeaflet({
    pal <- colorFactor(palette = c("#074217", "#1691f0","#f02816"), 
                       domain = c("Conifer", "Shrubland", "Grassland"))
    
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron, group = "Map") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Topo") %>%
      addLayersControl(
        baseGroups = c("Map", "Satellite","Topo"),
        options = layersControlOptions(collapsed = FALSE)
      ) %>%
      addPolygons(
        data = filtered_perims(),
        layerId = ~Event_ID,
        fillColor = ~pal(GROUPVEG),
        color = "white", 
        weight = 0.8, 
        fillOpacity = 0.6,
        highlightOptions = highlightOptions(weight = 3, color = "yellow", bringToFront = TRUE),
        label = ~display_name
      )
  })
  
  # 4d. Fire Stats Pane
  output$fire_stats <- renderUI({
    req(rv$selected_id)
    f_data <- perimsCrop %>% filter(Event_ID == rv$selected_id)
    
    # Filter climate for ignition season (seq == 0)
    c_stats <- fireClim %>%
      filter(eco1 == rv$selected_id, seq == 0) %>%
      select(any_of(input$vars)) %>%
      pivot_longer(cols = everything(), names_to = "var", values_to = "val") %>%
      mutate(label = var_lookup[var])
    
    tagList(
      h3(f_data$Incid_Name, style="color: #2c3e50; border-bottom: 2px solid #F8443E;"),
      p(strong("Ignition Date: "), format(f_data$Ig_Date, "%B %d, %Y")),
      p(strong("Ignition Season: "), f_data$seas),
      p(strong("Burned Area: "), format(round(f_data$BurnBndAc), big.mark=","), " acres"),
      p(strong("Vegetation: "), f_data$GROUPVEG),
      
      hr(),
      h5("Fire Season Climate (Z-Scores):", style = "margin-top: 15px;"),
      tags$table(class = "table table-sm table-borderless",
                 tags$tbody(
                   lapply(1:nrow(c_stats), function(i) {
                     tags$tr(
                       tags$td(strong(c_stats$label[i])),
                       tags$td(round(c_stats$val[i], 2))
                     )
                   })
                 )
      )
    )
  })
  
  # 4d. Fire Stats Pane with Contextual Color Coding
  output$fire_stats <- renderUI({
    req(rv$selected_id)
    f_data <- perimsCrop %>% filter(Event_ID == rv$selected_id)
    
    # Filter climate for ignition season (seq == 0)
    c_stats <- fireClim %>%
      filter(eco1 == rv$selected_id, seq == 0) %>%
      select(any_of(input$vars)) %>%
      pivot_longer(cols = everything(), names_to = "var", values_to = "val") %>%
      mutate(label = var_lookup[var])
    
    tagList(
      h3(f_data$Incid_Name, style="color: #2c3e50; border-bottom: 2px solid #F8443E;"),
      p(strong("Ignition Date: "), format(f_data$Ig_Date, "%B %d, %Y")),
      p(strong("Ignition Season: "), f_data$seas),
      p(strong("Burned Area: "), format(round(f_data$BurnBndAc), big.mark=","), " acres"),
      p(strong("Vegetation: "), f_data$GROUPVEG),
      
      hr(),
      h5("Fire Season Climate (Z-Scores):", style = "margin-top: 15px;"),
      tags$table(class = "table table-sm table-borderless",
                 tags$tbody(
                   lapply(1:nrow(c_stats), function(i) {
                     v_name <- c_stats$var[i]
                     val <- c_stats$val[i]
                     
                     # Logic for variables where LOW = RED (Dry/Fire Risk)
                     if (v_name %in% c("spi3", "spei3", "tdmeanZ")) {
                       text_color <- case_when(
                         val <= -1.5 ~ "#a13b08", # Red (Very Dry)
                         val >= 1.5  ~ "#10b015", # Blue (Very Wet)
                         TRUE        ~ "#2c3e50"
                       )
                     } 
                     # Logic for variables where HIGH = RED (Hot/Arid/Fire Risk)
                     else {
                       text_color <- case_when(
                         val >= 1.5  ~ "#f02816", # Red (Very Hot/Arid)
                         val <= -1.5 ~ "#1691f0", # Blue (Cool)
                         TRUE        ~ "#2c3e50"
                       )
                     }
                     
                     tags$tr(
                       tags$td(strong(c_stats$label[i])),
                       tags$td(style = paste0("color:", text_color, "; font-weight: bold;"), 
                               round(val, 2))
                     )
                   })
                 )
      )
    )
  })
  
  # 4e. Map Highlight and Zoom
  observeEvent(rv$selected_id, {
    req(rv$selected_id)
    selected_shape <- perimsCrop %>% filter(Event_ID == rv$selected_id)
    bbox <- st_bbox(selected_shape)
    
    leafletProxy("map") %>%
      clearGroup("highlight") %>%
      addPolygons(
        data = selected_shape,
        group = "highlight",
        fillColor = "transparent",
        color = "#00FFFF", 
        weight = 5,
        opacity = 1
      ) %>%
      flyToBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]])
  })
  
  output$antecedentPlot <- renderPlotly({
    req(rv$selected_id, input$vars) 
    this_fire_clim <- fireClim %>% filter(eco1 == rv$selected_id)
    validate(need(nrow(this_fire_clim) > 0, "No climate data found."))
    
    plot_data <- this_fire_clim %>%
      select(dates, seq, seas, all_of(input$vars)) %>%
      pivot_longer(cols = any_of(input$vars), names_to = "Variable", values_to = "Anomaly") %>%
      mutate(VariableFriendly = var_lookup[Variable])
    
    p <- ggplot(plot_data) +
      # Use geom_rect with fixed values instead of Inf for Plotly compatibility
      # Red Zone (Top)
      # geom_rect(aes(xmin = min(dates), xmax = max(dates), ymin = 1.5, ymax = 4), 
      #           fill = "#f02816", alpha = 0.01, inherit.aes = FALSE) +
      # # Blue Zone (Bottom)
      # geom_rect(aes(xmin = min(dates), xmax = max(dates), ymin = -4, ymax = -1.5), 
      #           fill = "#1691f0", alpha = 0.01, inherit.aes = FALSE) +
      # Threshold Lines
      geom_hline(yintercept = c(1.5, -1.5), linetype = "dotted", color = "gray40", alpha = 0.5) +
      geom_tile(aes(x = dates, y = -3.8, fill = seas), height = 0.4, alpha = 0.4) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
      geom_line(aes(x = dates, y = Anomaly, color = VariableFriendly), linewidth = 0.8) +
      geom_point(aes(x = dates, y = Anomaly, color = VariableFriendly, 
                     text = paste("Date:", dates, "<br>Value:", round(Anomaly, 2))), size = 1.2) +
      geom_vline(xintercept = as.numeric(max(plot_data$dates[plot_data$seq == 0])), 
                 color = "red", linetype = "dotted") +
      scale_fill_manual(values = c("JFM"="#a6cee3", "AMJ"="#b2df8a", "JAS"="#fb9a99", "OND"="#fdbf6f"), name = "Season") +
      scale_color_brewer(palette = "Set1", name = "Metric") +
      labs(title = paste("Climate Conditions for:", unique(this_fire_clim$fireName)), 
           x = "Calendar Date", y = "Z-score") +
      theme_minimal() +
      coord_cartesian(ylim = c(-4, 4)) # Keeps the plot focus centered
    
    ggplotly(p, tooltip = "text") %>% 
      layout(hovermode = "x unified", legend = list(orientation = "h", y = -0.3))
  })
  
}

shinyApp(ui, server)