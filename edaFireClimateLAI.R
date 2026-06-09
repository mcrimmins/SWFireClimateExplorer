library(dplyr)
library(tidyr)
library(lubridate)
library(readr)

# 1. Load Data
LAIagg  <- read_csv("data/LAI/AZNM_BAREA_QUARTERLY_aggregateLAI_ALLYEARS_PREFIRE_20260422.csv")
LAIherb <- read_csv("data/LAI/AZNM_BAREA_QUARTERLY_herbLAI_ALLYEARS_PREFIRE_20260422.csv")
LAIwood <- read_csv("data/LAI/AZNM_BAREA_QUARTERLY_woodLAI_ALLYEARS_PREFIRE_20260422.csv")
load("./data/SWFireClimate_data.RData")

# 2. Updated Helper Function with Site-Level Standardization
reshape_lai <- function(df, value_col_name, z_col_name) {
  df %>%
    select(Event_ID, `200101`:`202304`) %>%
    pivot_longer(
      cols = -Event_ID,
      names_to = "year_quarter",
      values_to = value_col_name
    ) %>%
    mutate(
      year_match = as.integer(substr(year_quarter, 1, 4)),
      quarter    = substr(year_quarter, 5, 6),
      seas       = case_when(
        quarter == "01" ~ "JFM",
        quarter == "02" ~ "AMJ",
        quarter == "03" ~ "JAS",
        quarter == "04" ~ "OND"
      )
    ) %>%
    # Calculate the site-level, season-specific anomaly across all 23 years
    group_by(Event_ID, seas) %>%
    mutate(
      !!z_col_name := as.numeric(scale(.data[[value_col_name]]))
    ) %>%
    ungroup() %>%
    select(Event_ID, year_match, seas, all_of(value_col_name), all_of(z_col_name))
}

# 3. Process the Datasets
agg_long  <- reshape_lai(LAIagg, "LAI_value", "LAI_agg_Z")
herb_long <- reshape_lai(LAIherb, "LAI_herb", "LAI_herb_Z")
wood_long <- reshape_lai(LAIwood, "LAI_wood", "LAI_wood_Z")

# 4. Merge and Save
fireClim <- fireClim %>%
  mutate(year_match = year(dates)) %>%
  left_join(agg_long,  by = c("eco1" = "Event_ID", "year_match" = "year_match", "seas" = "seas")) %>%
  left_join(herb_long, by = c("eco1" = "Event_ID", "year_match" = "year_match", "seas" = "seas")) %>%
  left_join(wood_long, by = c("eco1" = "Event_ID", "year_match" = "year_match", "seas" = "seas")) %>%
  select(-year_match) 

#save(fireClim, perimsCrop, file = "./data/SWFireClimate_data.RData")

###### Exploratory Data Analysis -----
library(dplyr)
library(tidyr)
library(ggplot2)

#load("./data/SWFireClimate_data.RData")

# 1. Extract ONLY the ignition season (leave fireSizeClass2 behind)
fire_metadata <- fireClim %>%
  filter(seq == 0) %>%
  select(Event_ID = eco1, fire_season = seas) %>%
  distinct()

# 2. Prepare and Filter the Data
box_data <- fireClim %>%
  filter(!is.na(LAI_herb_Z)) %>%
  rename(Event_ID = eco1) %>%
  # Attach only the fire_season metadata
  left_join(fire_metadata, by = "Event_ID") %>%
  # Filter to strictly AMJ fires
  filter(fire_season == "AMJ") %>%
  # Filter to the antecedent timeline (-4 to 0 covers AMJ-1 to AMJ-0)
  filter(seq >= -4 & seq <= 0) %>%
  mutate(
    # The original fireSizeClass2 column is still intact in fireClim
    Fire_Type = ifelse(fireSizeClass2 == "G+", "Extreme", "Non-extreme"),
    Season_Label = factor(seasSeq, levels = unique(seasSeq[order(seq)])) 
  ) %>%
  filter(groupVeg %in% c("Conifer", "Grassland", "Shrubland")) %>%
  select(Event_ID, groupVeg, Season_Label, Fire_Type, 
         spi3, vpdmaxZ, LAI_herb_Z, LAI_wood_Z)

# 3. Pivot to long format
box_long <- box_data %>%
  pivot_longer(
    cols = c(spi3, vpdmaxZ, LAI_herb_Z, LAI_wood_Z),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  mutate(
    Variable = factor(
      Variable, 
      levels = c("spi3", "vpdmaxZ", "LAI_herb_Z", "LAI_wood_Z"),
      labels = c("SPI-3", "VPD-max", "Herb LAI (Local Z)", "Woody LAI (Local Z)")
    ),
    Fire_Type = factor(Fire_Type, levels = c("Extreme", "Non-extreme"))
  )

# 4. Generate the Plot
ggplot(box_long, aes(x = Season_Label, y = Value, fill = Fire_Type)) +
  geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.5) +
  geom_boxplot(outlier.alpha = 0.3, alpha = 0.8) +
  facet_grid(Variable ~ groupVeg, scales = "free_y") +
  scale_fill_manual(values = c("Extreme" = "#A992C8", "Non-extreme" = "#F6B26B")) + 
  theme_bw() +
  labs(
    title = "Antecedent Climate and Site-Level LAI (AMJ Fires)",
    x = "Season",
    y = "Local Standardized Anomaly (Z-score)",
    fill = "Wildfire Years"
  ) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.background = element_rect(fill = "grey90"),
    strip.text = element_text(face = "bold")
  )


###### function to create plot....

library(dplyr)
library(tidyr)
library(ggplot2)

plot_antecedent_conditions <- function(data = fireClim, 
                                       target_season = "AMJ", 
                                       max_lag = 4, 
                                       split_extreme = TRUE, 
                                       extreme_classes = c("G+"),
                                       climate_var = "all",     # "spi3", "vpdmaxZ", "tmeanZ", or "all"
                                       lai_type = "all") {      # "herbaceous", "woody", "aggregate", or "all"
  
  # 1. Dynamically extract ignition season for each fire event
  fire_metadata <- data %>%
    filter(seq == 0) %>%
    select(Event_ID = eco1, fire_season = seas) %>%
    distinct()
  
  # 2. Filter and build the base dataframe
  processed_data <- data %>%
    # Ensure data completeness across all core dimensions
    filter(!is.na(LAI_herb_Z) & !is.na(LAI_wood_Z) & !is.na(LAI_agg_Z)) %>%
    filter(!is.na(spi3) & !is.na(vpdmaxZ) & !is.na(tmeanZ)) %>%
    rename(Event_ID = eco1) %>%
    left_join(fire_metadata, by = "Event_ID") %>%
    filter(fire_season == target_season) %>%
    filter(seq >= -max_lag & seq <= 0)
  
  # 3. Handle Extreme vs Non-Extreme split logic
  if (split_extreme) {
    processed_data <- processed_data %>%
      mutate(
        Fire_Type = ifelse(fireSizeClass2 %in% extreme_classes, "Extreme", "Non-extreme"),
        Fire_Type = factor(Fire_Type, levels = c("Extreme", "Non-extreme"))
      )
    fill_colors <- c("Extreme" = "#A992C8", "Non-extreme" = "#F6B26B")
    legend_title = "Wildfire Severity"
    
    # Calculate unique fire counts for the split layout
    counts <- processed_data %>%
      group_by(groupVeg, Fire_Type) %>%
      summarise(N = n_distinct(Event_ID), .groups = "drop") %>%
      pivot_wider(names_from = Fire_Type, values_from = N, names_prefix = "n_")
    
    # Handle edge case where there might be 0 fires in a category to prevent join failure
    if(!"n_Extreme" %in% names(counts)) counts$n_Extreme <- 0
    if(!"n_Non-extreme" %in% names(counts)) counts$`n_Non-extreme` <- 0
    
    # Merge and build dynamic facet labels
    processed_data <- processed_data %>%
      left_join(counts, by = "groupVeg") %>%
      mutate(
        Facet_Label = paste0(groupVeg, "\n(Ext n=", n_Extreme, " | Non-Ext n=", `n_Non-extreme`, ")")
      )
    
  } else {
    processed_data <- processed_data %>%
      mutate(Fire_Type = factor("All"))
    fill_colors <- c("All" = "grey70")
    legend_title = "All Wildfires"
    
    # Calculate unique fire counts for the unified layout
    counts <- processed_data %>%
      group_by(groupVeg) %>%
      summarise(N = n_distinct(Event_ID), .groups = "drop")
    
    # Merge and build dynamic facet labels
    processed_data <- processed_data %>%
      left_join(counts, by = "groupVeg") %>%
      mutate(
        Facet_Label = paste0(groupVeg, "\n(Total n=", N, ")")
      )
  }
  
  # 4. Strict chronological sorting and filtration by target ecosystems
  processed_data <- processed_data %>%
    filter(groupVeg %in% c("Conifer", "Grassland", "Shrubland")) %>%
    mutate(
      Season_Label = factor(seasSeq, levels = unique(seasSeq[order(seq)]))
    )
  
  # 5. Dynamic Pivoting based on climate_var and lai_type selections
  # Map metadata definitions
  clim_meta <- list(
    "spi3"    = c(col = "spi3", label = "SPI-3 (Moisture)"),
    "vpdmaxZ" = c(col = "vpdmaxZ", label = "VPD Max Anomaly"),
    "tmeanZ"  = c(col = "tmeanZ", label = "Mean Temp Anomaly")
  )
  
  lai_meta <- list(
    "herbaceous" = c(col = "LAI_herb_Z", label = "Herbaceous LAI (Fuel)"),
    "woody"      = c(col = "LAI_wood_Z", label = "Woody LAI (Fuel)"),
    "aggregate"  = c(col = "LAI_agg_Z",  label = "Aggregate LAI (Total Veg)")
  )
  
  # Determine target climate columns to isolate
  if (climate_var == "all") {
    target_clim_cols <- c("spi3", "vpdmaxZ", "tmeanZ")
  } else if (climate_var %in% names(clim_meta)) {
    target_clim_cols <- clim_meta[[climate_var]]["col"]
  } else {
    stop("Invalid 'climate_var'. Choose 'spi3', 'vpdmaxZ', 'tmeanZ', or 'all'.")
  }
  
  # Determine target LAI columns to isolate
  if (lai_type == "all") {
    target_lai_cols <- c("LAI_herb_Z", "LAI_wood_Z", "LAI_agg_Z")
  } else if (lai_type %in% names(lai_meta)) {
    target_lai_cols <- lai_meta[[lai_type]]["col"]
  } else {
    stop("Invalid 'lai_type'. Choose 'herbaceous', 'woody', 'aggregate', or 'all'.")
  }
  
  # Execute pivot long only on explicitly selected variables
  box_long <- processed_data %>%
    select(Event_ID, Facet_Label, Season_Label, Fire_Type, 
           all_of(target_clim_cols), all_of(target_lai_cols)) %>%
    pivot_longer(
      cols = c(all_of(target_clim_cols), all_of(target_lai_cols)),
      names_to = "Variable",
      values_to = "Value"
    ) %>%
    mutate(
      # Standardized human-readable labeling structure
      Variable = case_when(
        Variable == "spi3"        ~ "SPI-3 (Moisture)",
        Variable == "vpdmaxZ"     ~ "VPD Max Anomaly",
        Variable == "tmeanZ"      ~ "Mean Temp Anomaly",
        Variable == "LAI_herb_Z"  ~ "Herbaceous LAI (Fuel)",
        Variable == "LAI_wood_Z"  ~ "Woody LAI (Fuel)",
        Variable == "LAI_agg_Z"   ~ "Aggregate LAI (Total Veg)"
      ),
      Variable = factor(Variable, levels = c(
        "SPI-3 (Moisture)", "VPD Max Anomaly", "Mean Temp Anomaly",
        "Herbaceous LAI (Fuel)", "Woody LAI (Fuel)", "Aggregate LAI (Total Veg)"
      ))
    ) %>%
    filter(!is.na(Variable)) # Clean up any unmatched levels
  
  # 6. Generate the plot configuration
  p <- ggplot(box_long, aes(x = Season_Label, y = Value, fill = Fire_Type)) +
    geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.5) +
    geom_boxplot(outlier.alpha = 0.2, alpha = 0.8, linewidth = 0.4) +
    facet_grid(Variable ~ Facet_Label, scales = "free_y") +
    scale_fill_manual(values = fill_colors) + 
    theme_bw() +
    labs(
      title = paste0("Antecedent Climate and Site-Level LAI (", target_season, " Fires)"),
      subtitle = paste0("Showing distributions up to ", max_lag, " seasons prior to ignition"),
      x = "Season Sequence (Anticipating Ignition)",
      y = "Local Standardized Anomaly (Z-score)",
      fill = legend_title
    ) +
    theme(
      legend.position = "bottom",
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.background = element_rect(fill = "grey90"),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
  
  return(p)
}

# Example A: The Original Full-Screen Grid Profile (3 Climate vars + 3 LAI vars = 6 Rows)
plot_antecedent_conditions(target_season = "AMJ", max_lag = 4, climate_var = "all", lai_type = "all")

# Example B: Clean Isolated Diagnostic (Isolates only SPI-3 and Herbaceous Fuel Distributions)
plot_antecedent_conditions(target_season = "AMJ", max_lag = 6, climate_var = "spi3", lai_type = "herbaceous")

# Example C: Heavy Canopy Atmospheric Stress Focus (Isolates VPD and Woody Fuel Distributions)
plot_antecedent_conditions(target_season = "JAS", max_lag = 4, climate_var = "vpdmaxZ", lai_type = "woody")


##### further analysis of LAI vs climate conditions...

library(dplyr)
library(ggplot2)
library(ggrepel)

plot_antecedent_trajectory <- function(data = fireClim, 
                                       target_season = "AMJ", 
                                       max_lag = 4, 
                                       extreme_only = TRUE, 
                                       extreme_classes = c("G+"),
                                       climate_var = "spi3",    # "spi3", "vpdmaxZ", or "tmeanZ"
                                       lai_type = "herbaceous") { # "herbaceous", "woody", or "aggregate"
  
  # 1. Dynamically extract ignition season for each fire event
  fire_metadata <- data %>%
    filter(seq == 0) %>%
    select(Event_ID = eco1, fire_season = seas) %>%
    distinct()
  
  # 2. Filter data and ensure completeness across target variables
  processed_data <- data %>%
    filter(!is.na(LAI_herb_Z) & !is.na(LAI_wood_Z) & !is.na(LAI_agg_Z)) %>%
    filter(!is.na(spi3) & !is.na(vpdmaxZ) & !is.na(tmeanZ)) %>%
    rename(Event_ID = eco1) %>%
    left_join(fire_metadata, by = "Event_ID") %>%
    filter(fire_season == target_season) %>%
    filter(seq >= -max_lag & seq <= 0)
  
  # Filter by severity classes if requested
  if (extreme_only) {
    processed_data <- processed_data %>%
      filter(fireSizeClass2 %in% extreme_classes)
    subtitle_text <- paste0("Tracking Extreme Fires (Size ", paste(extreme_classes, collapse=", "), ") up to Ignition")
  } else {
    subtitle_text <- "Tracking All Wildfire Years up to Ignition"
  }
  
  # 3. Map selected Climate Variable metadata
  clim_meta <- list(
    "spi3"    = list(col = "spi3",    label = "Moisture Anomaly (Mean SPI-3)",   invert = FALSE),
    "vpdmaxZ" = list(col = "vpdmaxZ", label = "Atmospheric Demand (Mean VPD Max Z)", invert = TRUE),
    "tmeanZ"  = list(col = "tmeanZ",  label = "Thermal Anomaly (Mean Temp Z)",       invert = TRUE)
  )
  
  if (!(climate_var %in% names(clim_meta))) {
    stop("Invalid 'climate_var'. Choose 'spi3', 'vpdmaxZ', or 'tmeanZ'.")
  }
  chosen_clim <- clim_meta[[climate_var]]
  
  # Map selected LAI Configuration metadata
  lai_meta <- list(
    "herbaceous" = list(col = "LAI_herb_Z", label = "Fuel Anomaly (Mean Herbaceous LAI Z-score)"),
    "woody"      = list(col = "LAI_wood_Z", label = "Fuel Anomaly (Mean Woody LAI Z-score)"),
    "aggregate"  = list(col = "LAI_agg_Z",  label = "Vegetation Anomaly (Mean Aggregate LAI Z-score)")
  )
  
  if (!(lai_type %in% names(lai_meta))) {
    stop("Invalid 'lai_type'. Choose 'herbaceous', 'woody', or 'aggregate'.")
  }
  chosen_lai <- lai_meta[[lai_type]]
  
  # Assign generic calculation columns dynamically
  processed_data$Clim_Value <- processed_data[[chosen_clim$col]]
  processed_data$LAI_Value  <- processed_data[[chosen_lai$col]]
  
  # 4. Calculate the mean trajectory coordinates across the filtered events
  trajectory_data <- processed_data %>%
    filter(groupVeg %in% c("Conifer", "Grassland", "Shrubland")) %>%
    group_by(groupVeg, seq, seasSeq) %>%
    summarise(
      mean_clim = mean(Clim_Value, na.rm = TRUE),
      mean_lai  = mean(LAI_Value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(groupVeg, seq)
  
  # 5. Adapt Quadrant Labels to Match Climate Metrics
  # If using VPD or Temp, a POSITIVE x-value means hotter/drier conditions (Inverted meaning)
  if (chosen_clim$invert) {
    quad_labels <- c(
      "Thermal/VPD Stress\n(Hot-Dry / High Fuel)",  # Top Right (+ , +)
      "Fuel Accumulation\n(Cool-Wet / High Fuel)",  # Top Left  (- , +)
      "Ecosystem Curing\n(Cool-Wet / Low Fuel)",   # Bottom Left (- , -)
      "Fuel Availability\n(Hot-Dry / Low Fuel)"     # Bottom Right (+ , -)
    )
  } else {
    quad_labels <- c(
      "Fuel Accumulation\n(Wet / High Fuel)",       # Top Right (+ , +)
      "Fuel Priming Phase\n(Dry / High Fuel)",      # Top Left  (- , +)
      "Fuel Curing & Availability\n(Dry / Low Fuel)",# Bottom Left (- , -)
      "Delayed Re-vegetation\n(Wet / Low Fuel)"     # Bottom Right (+ , -)
    )
  }
  
  # Background quadrant geometries
  rect_data <- data.frame(
    xmin = c(0, -Inf, -Inf, 0),
    xmax = c(Inf, 0, 0, Inf),
    ymin = c(0, 0, -Inf, -Inf),
    ymax = c(Inf, Inf, 0, 0),
    Quadrant = c("Q1", "Q2", "Q3", "Q4")
  )
  
  # Dynamic text placement anchored strictly to the panel corners
  label_data <- data.frame(
    x = c(Inf, -Inf, -Inf, Inf),
    y = c(Inf, Inf, -Inf, -Inf),
    hjust = c(1.05, -0.05, -0.05, 1.05),
    vjust = c(1.5, 1.5, -0.5, -0.5),
    label = quad_labels
  )
  
  # 6. Build the Visualization
  p <- ggplot(trajectory_data, aes(x = mean_clim, y = mean_lai)) +
    # Layer 1: Subtle colored quadrant backgrounds
    geom_rect(data = rect_data, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Quadrant), 
              alpha = 0.05, inherit.aes = FALSE) +
    
    # Layer 2: Clean reference axes intersecting at (0,0)
    geom_vline(xintercept = 0, color = "grey60", linetype = "solid", linewidth = 0.4) +
    geom_hline(yintercept = 0, color = "grey60", linetype = "solid", linewidth = 0.4) +
    
    # Layer 3: Corner-anchored text labels for the quadrants
    geom_text(data = label_data, aes(x = x, y = y, label = label, hjust = hjust, vjust = vjust),
              color = "grey40", size = 2.8, fontface = "italic", lineheight = 0.9, inherit.aes = FALSE) +
    
    # Layer 4: The sequential path arrow and data points
    geom_path(aes(group = groupVeg), arrow = arrow(type = "closed", length = unit(0.12, "inches")), 
              linewidth = 1, color = "#5B3384") +
    geom_point(size = 2.5, color = "#5B3384") +
    
    # Layer 5: Non-overlapping chronological labels
    geom_text_repel(aes(label = seasSeq), size = 3.2, fontface = "bold", color = "black", max.overlaps = 20) +
    
    # Layout, Faceting, and Styling
    facet_wrap(~groupVeg, scales = "free") +
    scale_fill_manual(
      values = c(
        "Q1" = "#2CA02C", # Soft Green
        "Q2" = "#FF7F0E", # Soft Orange
        "Q3" = "#D62728", # Soft Red
        "Q4" = "#1F77B4"  # Soft Blue
      )
    ) +
    theme_bw() +
    labs(
      title = paste0("Antecedent Trajectory through Climate-Fuel Space (", target_season, " Fires)"),
      subtitle = subtitle_text,
      x = chosen_clim$label,
      y = chosen_lai$label
    ) +
    theme(
      legend.position = "none", 
      strip.background = element_rect(fill = "grey90"),
      strip.text = element_text(face = "bold", size = 11),
      axis.title = element_text(size = 10)
    )
  
  return(p)
}

# Recreate a pristine, publication-ready trajectory for AMJ extreme fires going back 4 seasons
plot_antecedent_trajectory(target_season = "AMJ", max_lag = 6, extreme_only = FALSE)
plot_antecedent_trajectory(target_season = "JAS", max_lag = 6, extreme_only = FALSE)

# Test A: Woody Canopy Response to Chronic Temperature Anomalies
plot_antecedent_trajectory(
  target_season = "JAS", 
  max_lag = 6, 
  climate_var = "tmeanZ", 
  lai_type = "woody", 
  extreme_only = TRUE
)

# Test B: Total Vegetation (Aggregate) Path tracking Atmospheric Demand (VPD)
plot_antecedent_trajectory(
  target_season = "AMJ", 
  max_lag = 4, 
  climate_var = "spi3", 
  lai_type = "woody", 
  extreme_only = FALSE
)

plot_antecedent_trajectory(
  target_season = "AMJ", 
  max_lag = 5, 
  climate_var = "spi3", 
  lai_type = "herbaceous", 
  extreme_only = FALSE
)


###### plot ribbons....

library(dplyr)
library(tidyr)
library(ggplot2)

plot_antecedent_universal <- function(data = fireClim, 
                                      target_season = "AMJ", 
                                      max_lag = 4, 
                                      extreme_only = TRUE, 
                                      extreme_classes = c("G+"),
                                      lai_type = "herbaceous",     # "herbaceous", "woody", "aggregate", "all"
                                      climate_var = "spi3",         # "spi3", "vpdmaxZ", "tmeanZ"
                                      metric = "SE") {              # "SE" (Standard Error) or "SD" (Standard Deviation)
  
  # 1. Isolate the target fire events dynamically by ignition season
  fire_metadata <- data %>%
    filter(seq == 0) %>%
    select(Event_ID = eco1, fire_season = seas) %>%
    distinct()
  
  processed_data <- data %>%
    # Ensure baseline data completeness across all potential variables
    filter(!is.na(LAI_herb_Z) & !is.na(LAI_wood_Z) & !is.na(LAI_agg_Z)) %>%
    filter(!is.na(spi3) & !is.na(vpdmaxZ) & !is.na(tmeanZ)) %>%
    rename(Event_ID = eco1) %>%
    left_join(fire_metadata, by = "Event_ID") %>%
    filter(fire_season == target_season) %>%
    filter(seq >= -max_lag & seq <= 0)
  
  # Filter by severity classes if requested
  if (extreme_only) {
    processed_data <- processed_data %>%
      filter(fireSizeClass2 %in% extreme_classes)
    subtitle_text <- paste0("Tracking Extreme Fires (Size ", paste(extreme_classes, collapse=", "), ")")
  } else {
    subtitle_text <- "Tracking All Wildfire Years"
  }
  
  # 2. Dynamically calculate unique fire counts (n) per ecosystem
  counts <- processed_data %>%
    filter(groupVeg %in% c("Conifer", "Grassland", "Shrubland")) %>%
    group_by(groupVeg) %>%
    summarise(N_Fires = n_distinct(Event_ID), .groups = "drop")
  
  processed_data <- processed_data %>%
    left_join(counts, by = "groupVeg") %>%
    mutate(Facet_Label = paste0(groupVeg, " (n = ", N_Fires, ")"))
  
  # 3. Map selected Climate Variable & dynamic metadata
  clim_meta <- list(
    "spi3"    = list(col = "spi3", label = "SPI-3 (Moisture)", color = "#1F77B4"),
    "vpdmaxZ" = list(col = "vpdmaxZ", label = "VPD Max Anomaly", color = "#E377C2"), # Muted Pink/Magenta
    "tmeanZ"  = list(col = "tmeanZ", label = "Mean Temp Anomaly", color = "#D62728") # Deep Crimson
  )
  
  if (!(climate_var %in% names(clim_meta))) {
    stop("Invalid 'climate_var'. Choose 'spi3', 'vpdmaxZ', or 'tmeanZ'.")
  }
  
  chosen_clim <- clim_meta[[climate_var]]
  processed_data$Clim_Value <- processed_data[[chosen_clim$col]]
  processed_data$Clim_Label <- chosen_clim$label
  
  # 4. Map selected LAI Configuration
  if (lai_type == "herbaceous") {
    processed_data <- processed_data %>% mutate(LAI_Value = LAI_herb_Z, LAI_Label = "Herbaceous LAI (Fuel)")
  } else if (lai_type == "woody") {
    processed_data <- processed_data %>% mutate(LAI_Value = LAI_wood_Z, LAI_Label = "Woody LAI (Fuel)")
  } else if (lai_type == "aggregate") {
    processed_data <- processed_data %>% mutate(LAI_Value = LAI_agg_Z, LAI_Label = "Aggregate LAI (Total Veg)")
  } else if (lai_type == "all") {
    processed_data <- processed_data %>%
      pivot_longer(cols = c(LAI_herb_Z, LAI_wood_Z, LAI_agg_Z), 
                   names_to = "LAI_Var", values_to = "LAI_Value") %>%
      mutate(LAI_Label = case_when(
        LAI_Var == "LAI_herb_Z" ~ "Herbaceous LAI (Fuel)",
        LAI_Var == "LAI_wood_Z" ~ "Woody LAI (Fuel)",
        LAI_Var == "LAI_agg_Z"  ~ "Aggregate LAI (Total Veg)"
      ))
  } else {
    stop("Invalid 'lai_type'. Choose 'herbaceous', 'woody', 'aggregate', or 'all'.")
  }
  
  # 5. Calculate summary statistics based on chosen metric (SE vs. SD)
  timeline_summary <- processed_data %>%
    filter(groupVeg %in% c("Conifer", "Grassland", "Shrubland")) %>%
    group_by(Facet_Label, groupVeg, Clim_Label, LAI_Label, seq, seasSeq) %>%
    summarise(
      mean_c = mean(Clim_Value, na.rm = TRUE),
      sd_c   = sd(Clim_Value, na.rm = TRUE),
      n_c    = sum(!is.na(Clim_Value)),
      
      mean_l = mean(LAI_Value, na.rm = TRUE),
      sd_l   = sd(LAI_Value, na.rm = TRUE),
      n_l    = sum(!is.na(LAI_Value)),
      .groups = "drop"
    ) %>%
    mutate(
      # Apply metric dispersion logic dynamically
      spread_c = if(metric == "SE") sd_c / sqrt(n_c) else sd_c,
      spread_l = if(metric == "SE") sd_l / sqrt(n_l) else sd_l
    ) %>%
    arrange(groupVeg, LAI_Label, seq) %>%
    mutate(Season_Label = factor(seasSeq, levels = unique(seasSeq[order(seq)])))
  
  # 6. Build the Visualization
  p <- ggplot(timeline_summary, aes(x = Season_Label, group = interaction(groupVeg, LAI_Label))) +
    geom_hline(yintercept = 0, color = "grey40", linetype = "solid", linewidth = 0.5) +
    
    # --- CLIMATE LAYER ---
    geom_ribbon(aes(ymin = mean_c - spread_c, ymax = mean_c + spread_c), 
                fill = chosen_clim$color, alpha = 0.12) +
    geom_line(aes(y = mean_c, color = Clim_Label), linewidth = 1.1) +
    geom_point(aes(y = mean_c, color = Clim_Label), size = 1.8) +
    
    # --- LAI LAYER ---
    geom_ribbon(aes(ymin = mean_l - spread_l, ymax = mean_l + spread_l), 
                fill = "#2CA02C", alpha = 0.12) +
    geom_line(aes(y = mean_l, color = LAI_Label), linewidth = 1.1, linetype = "dashed") +
    geom_point(aes(y = mean_l, color = LAI_Label), size = 1.8) +
    
    # Dynamic Palette Generation
    scale_color_manual(
      values = c(
        setNames(chosen_clim$color, chosen_clim$label),
        "Herbaceous LAI (Fuel)" = "#2CA02C",     # Green
        "Woody LAI (Fuel)"      = "#8C564B",     # Brown
        "Aggregate LAI (Total Veg)" = "#7F7F7F"  # Slate Grey
      )
    ) +
    theme_bw() +
    labs(
      title = paste0("Antecedent Ecosystem Dynamics Matrix (", target_season, " Fires)"),
      subtitle = paste0(subtitle_text, " | Ribbons indicate Mean ± 1 ", metric),
      x = "Season Sequence (Anticipating Ignition)",
      y = "Standardized Anomaly Value (Z-Score)",
      color = "Ecosystem Metric"
    ) +
    theme(
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.background = element_rect(fill = "grey90"),
      strip.text = element_text(face = "bold", size = 10),
      panel.grid.minor = element_blank()
    )
  
  # 7. Faceting Control Layout Architecture
  if (lai_type == "all") {
    p <- p + facet_grid(LAI_Label ~ Facet_Label, scales = "free_y")
  } else {
    p <- p + facet_wrap(~Facet_Label, ncol = 1, scales = "free_y")
  }
  
  return(p)
}

# ==============================================================================
# COOKBOOK: EXAMPLES, COMBINATIONS & MANUSCRIPT INTERPRETATIONS
# ==============================================================================

# ------------------------------------------------------------------------------
# EXAMPLE 1: THE RE-VEGETATION / "FUEL FLUSH" HYPOTHESIS (Classic Lag Setup)
# ------------------------------------------------------------------------------
# Target: Test if spring fires (AMJ) are fueled by a wet period a year prior.
# Setup: 6-season lookback, moisture index (spi3), fine surface fuels (herbaceous).
# Metric: Standard Error (SE) to verify regional, statistically significant trends.

plot_antecedent_universal(
  target_season   = "AMJ", 
  max_lag         = 6, 
  lai_type        = "herbaceous", 
  climate_var     = "spi3", 
  metric          = "SE",
  extreme_only    = FALSE,
  extreme_classes = "G+"
)

# MANUSCRIPT INTERPRETATION GUIDE:
# -> Grasslands: Look for a "staggered wave" or out-of-phase lines. A high positive 
#    blue peak (SPI-3) at seq = -4 or -3 should be followed by a delayed peak in the 
#    dashed green line (Herbaceous LAI) at seq = -2 or -1. This proves that an 
#    antecedent moisture anomaly is driving the fine-fuel accumulation required 
#    to carry an extreme fire when the climate line crashes to negative at seq = 0.
# -> Conifers: Expect the lines to stay flat and closer to zero until a sudden 
#    lockstep crash at seq = 0. This confirms that fuel production is not the bottleneck 
#    for forest fires—acute seasonal drought is.


# ------------------------------------------------------------------------------
# EXAMPLE 2: THE ACUTE CANOPY DESICCATION HYPOTHESIS (Atmospheric Demand Setup)
# ------------------------------------------------------------------------------
# Target: Test if late-summer fires (JAS) require severe atmospheric drying.
# Setup: 4-season lookback, Max Vapor Pressure Deficit (vpdmaxZ), tree canopy (woody).
# Metric: Standard Deviation (SD) to evaluate the true variance across fire events.

plot_antecedent_universal(
  target_season   = "JAS", 
  max_lag         = 4, 
  lai_type        = "woody", 
  climate_var     = "vpdmaxZ", 
  metric          = "SD",
  extreme_only    = FALSE
)

# MANUSCRIPT INTERPRETATION GUIDE:
# -> Note on Metric: Because metric = "SD", the ribbons represent the actual 
#    environmental spread across individual fire events rather than confidence intervals. 
# -> Analysis: In forest ecosystems (Conifer), look for a massive upward spike in 
#    the pink line (VPD Max) exactly at seq = 0, mirroring a sudden drop below 
#    the baseline zero mark in Woody LAI. This confirms a "flammability-driven" 
#    ecosystem response where atmospheric moisture stress is drying out the 
#    canopy canopy, structurally preparing heavy fuels for extreme behavior.


# ------------------------------------------------------------------------------
# EXAMPLE 3: THERMAL STRESS VS OVERALL VEGETATION HEALTH (Thermal Anomaly Setup)
# ------------------------------------------------------------------------------
# Target: Test how background warming trends impact total vegetation greenness.
# Setup: 4-season lookback, mean temperature (tmeanZ), total ecosystem profile (aggregate).
# Metric: Standard Error (SE) to show trend confidence boundaries.

plot_antecedent_universal(
  target_season   = "JAS", 
  max_lag         = 4, 
  lai_type        = "aggregate", 
  climate_var     = "tmeanZ", 
  metric          = "SE",
  extreme_only    = TRUE
)

# MANUSCRIPT INTERPRETATION GUIDE:
# -> Analysis: This combination measures how thermal anomalies (red line) couple 
#    with total ecosystem productivity (slate grey line). If the red line stays 
#    consistently above zero for multiple seasons leading up to the fire (seq = -3 
#    down to 0) while Aggregate LAI trends downward, it signals a path of persistent 
#    thermal stress. This is useful for writing about climate-change-induced 
#    warming shifting ecosystems toward chronic wildfire vulnerability.


# ------------------------------------------------------------------------------
# EXAMPLE 4: THE ALL-IN-ONE SYSTEM SCREEN (Complete 3x3 Metric Grid Matrix)
# ------------------------------------------------------------------------------
# Target: Contrast how different fuel layers react to moisture in the same ecosystem.
# Setup: 4-season lookback, moisture index (spi3), all fuel tracks ("all").
# Metric: Standard Error (SE).

plot_antecedent_universal(
  target_season   = "AMJ", 
  max_lag         = 4, 
  lai_type        = "all", 
  climate_var     = "spi3", 
  metric          = "SE",
  extreme_only    = TRUE
)

# MANUSCRIPT INTERPRETATION GUIDE:
# -> Layout Note: This expands into a 2D facet_grid layout (Ecosystem columns 
#    vs Fuel-type rows), ideal as a main figure in your results section.
# -> Cross-Examination: Compare a single ecosystem (e.g., Shrubland) by looking 
#    down its vertical column. Observe if the Herbaceous row exhibits an early lag 
#    peak (fuel flush) while the Woody row remains flat or plunges immediately 
#    at seq = 0. This isolates whether an ecosystem is exhibiting mixed fuel behaviors 
#    (carrying surface fire through flash fuels vs crowning through dry woody canopies).


# ------------------------------------------------------------------------------
# EXAMPLE 5: BACKGROUND BASELINE CONTROL (All Fires vs. Extreme Fires)
# ------------------------------------------------------------------------------
# Target: Compare extreme fires against standard historical fire conditions.
# Setup: Toggle extreme_only = FALSE to view the regional baseline.

plot_antecedent_universal(
  target_season   = "AMJ", 
  max_lag         = 4, 
  lai_type        = "herbaceous", 
  climate_var     = "spi3", 
  metric          = "SE",
  extreme_only    = FALSE  # Include all recorded historical fire years
)

# MANUSCRIPT INTERPRETATION GUIDE:
# -> Control Screening: Run this alongside your Example 1 plot. If the "fuel flush" 
#    wave in Grasslands disappears or shrinks when extreme_only = FALSE, you have 
#    definitive proof for your paper: fine-fuel accumulation loops aren't just 
#    associated with *any* fire—they are a prerequisite indicator unique to 
#    *extreme* wildfire anomalies.


# presentation graphics
# ==============================================================================
# AUTOMATED EXPORT PIPELINE FOR TEAM PRESENTATION
# ==============================================================================

# Create an outputs directory if it doesn't already exist
if(!dir.exists("presentation_outputs")) {
  dir.create("presentation_outputs")
}

cat("Generating and exporting presentation assets...\n")

# 1. Export Slide 3 Figure: The Exploratory Boxplot Distributions
pres_boxplot <- plot_antecedent_conditions(
  target_season = "AMJ", 
  max_lag = 4, 
  split_extreme = FALSE, 
  extreme_classes = "G+"
)
ggsave(
  filename = "presentation_outputs/slide3_boxplot_distribution.png", 
  plot = pres_boxplot, 
  width = 11, height = 7.5, dpi = 300
)

# 2. Export Slide 4 Figure: The Dual Timeline Universal Ribbon Matrix
pres_ribbon <- plot_antecedent_universal(
  target_season = "JAS", 
  max_lag = 6, 
  lai_type = "all", 
  climate_var = "spi3", 
  metric = "SE",
  extreme_only = FALSE
)
ggsave(
  filename = "presentation_outputs/slide4_universal_ribbons.png", 
  plot = pres_ribbon, 
  width = 12, height = 8, dpi = 300
)

# 3. Export Slide 5 Figure: The Phase-Space Trajectory Vector Paths
plot_antecedent_trajectory(
  target_season = "AMJ", 
  max_lag = 4, 
  climate_var = "spi3", 
  lai_type = "woody", 
  extreme_only = FALSE
)

ggsave(
  filename = "presentation_outputs/slide5_phase_trajectory.png", 
  plot = pres_trajectory, 
  width = 10, height = 4.5, dpi = 300
)

cat("Success! All slide figures are ready in the 'presentation_outputs/' directory.\n")


