library(photosearcher)
library(readr)
library(tidyverse)
library(tmaptools)
library(sf)
library(viridis)
library(tmap)
library(dplyr)
library(classInt)


usa_skyscraper_photos <- photo_search(
  mindate_taken = "2023-01-01",
  maxdate_taken = "2024-01-01",
  bbox = "-125,24,-66,49",  # Continental USA bounds
  text = "skyscraper OR skyline OR high-rise OR tower",
  has_geo = TRUE
)

# Convert to sf object
usa_skyscraper_photos <- st_as_sf(
  usa_skyscraper_photos, 
  coords = c("longitude", "latitude"),
  crs = 4326  # WGS84 coordinate system
)

# Transform to appropriate projection for USA (Albers Equal Area)
usa_skyscraper_photos_proj <- st_transform(usa_skyscraper_photos, crs = 5070)

# Load USA state boundaries
usa_states <- st_as_sf(maps::map("state", plot = FALSE, fill = TRUE))
usa_states_proj <- st_transform(usa_states, crs = 5070)

# Set tmap mode
tmap_mode("plot")

if("count_views" %in% names(usa_skyscraper_photos)) {
  
  # Get max values for scaling
  max_views <- max(usa_skyscraper_photos_proj$count_views, na.rm = TRUE)
  
  # Calculate Jenks natural breaks for view counts
  jenks_breaks <- classIntervals(
    usa_skyscraper_photos_proj$count_views, 
    n = 4, 
    style = "jenks"
  )
  breaks_values <- round(jenks_breaks$brks, 0)
  
  # Create legend labels based on Jenks breaks
  legend_values <- breaks_values[c(2, 3, 4, 5)]
  legend_labels <- format(legend_values, big.mark = ",", scientific = FALSE)
  
  # Create the map
  skyscraper_map <- tm_shape(usa_states_proj) +
    tm_polygons(
      col = "#2d3436",
      border.col = "#636e72",
      border.lwd = 0.5,
      alpha = 1
    ) +
    tm_shape(usa_skyscraper_photos_proj) +
    tm_bubbles(
      size = "count_views",  
      col = "#fdcb6e",  
      size.max = max_views,
      scale = 2.0,
      alpha = 0.3,
      border.col = "#fdcb6e",
      border.lwd = 0.3,
      title.size = "Photo Views",
      sizes.legend = legend_values,
      sizes.legend.labels = legend_labels,
      legend.size.is.portrait = TRUE
    ) +
    tm_layout(
      title = "Popular Skyscraper Photos Distribution in USA",
      title.size = 1.8,
      title.fontface = "bold",
      title.position = c("center", "TOP"),
      title.color = "white",
      bg.color = "#2d3436",
      legend.outside = TRUE,
      legend.outside.position = "right",
      legend.title.size = 1.0,
      legend.text.size = 0.7,
      legend.title.color = "white",
      legend.text.color = "white",
      legend.bg.color = "#2d3436",
      legend.outside.bg.color = "#2d3436",
      legend.frame.color = "#636e72",
      frame = FALSE,
      outer.bg.color = "#2d3436",
      inner.margins = c(0.02, 0.02, 0.08, -0.02),
      outer.margins = c(0.01, 0.01, 0.01, 0.01)
    ) +
    tm_compass(
      position = c("right", "top"),
      type = "4star",
      size = 1.5,
      text.size = 0.6,
      text.color = "white",
      color.dark = "white"
    ) +
    tm_scale_bar(
      position = c("left", "bottom"),
      text.size = 0.7,
      text.color = "white",
      color.dark = "white",
      color.light = "#636e72",
      breaks = c(0, 250, 500, 750)
    ) +
    tm_credits(
      "Data Source: Flickr API (2023) | Size and color represent photo view counts",
      position = c("left", "bottom"),
      size = 0.6,
      col = "#b2bec3",
    )
  
  # Display the map
  print(skyscraper_map)
} else {
  cat("Warning: 'count_views' column not found in the dataset.\n")
}

