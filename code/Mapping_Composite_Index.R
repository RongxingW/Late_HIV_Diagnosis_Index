# =============================================================================
# Mapping_Composite_Index.R
# Purpose : create_two_period_composite_maps_with_zoom() — choropleth maps of the
#           PHN composite index for two periods, with optional zoom inset and a
#           difference-map mode.
# Input   : comprehensive_phn_data (wide, from the main script's spreadsheet step;
#           needs columns "<subgroup>_<period>_index"); phn_shp (sf, PHN polygons
#           with PHN_NAME / PHN_CODE).
# Output  : list(first_map, second_map, combined_plot, scale_info[index_min/max]).
# Depends : tidyverse, sf, tmap.
# =============================================================================

# Function to create two-period composite maps with zoom and difference map options
create_two_period_composite_maps_with_zoom <- function(
    comprehensive_phn_data,
    phn_shp,
    subgroup_name,  # e.g., "Total", "MSM", "Hetero", etc.
    main_title = NULL,  # Main title for the first map
    first_period_subtitle = NULL,  # Subtitle for first period map
    second_period_subtitle = NULL, # Subtitle for second period map
    first_period = "2014_2018",
    second_period = "2019_2023",
    first_map_legend = TRUE,  # Whether to show legend in first map
    second_map_title = FALSE, # Whether to show legend in second map   
    first_text  = "",   # for first‐period map
    second_text = "",    # for second‐period map
    index_palette = "turbo",  # Color palette for composite index
    legend_title = "Composite Index",
    subtitle_x = 0.45,
    subtitle_y = 0.96,
    legend_x = 0.01, 
    legend_y = 0.95,
    main_title_x = 0.3,
    zoomed_legend = TRUE,  # Whether to show legend in zoomed maps
    figFolder = NULL,
    save_plots = FALSE,
    filename_prefix = NULL,
    # New zoom parameters
    zoom_phn = NULL,              # PHN codes for the zoomed area
    zoom_rate = 3.5,              # Zoom rate: values <1 zoom in, >1 zoom out
    zoom_aspect_ratio = 1.2,      # Fixed aspect ratio for zoomed map (width/height)
    phn101_text = "",
    # New difference map parameters
    create_diff_map = FALSE,      # Whether to create difference map instead of two-period maps
    diff_title = NULL,            # Title for difference map
    diff_subtitle = NULL,         # Subtitle for difference map
    diff_palette = c("#1C7F48", "#5EAD83", "white", "#9F558E", "#682458"), # Custom diverging palette
    diff_legend_title = "Index Difference",
    diff_text   = "" # for difference map
) {
  
  library(tidyverse)
  library(sf)
  library(tmap)
  
  # 1. Extract relevant columns from comprehensive data
  first_index_col <- paste0(subgroup_name, "_", first_period, "_index")
  second_index_col <- paste0(subgroup_name, "_", second_period, "_index")
  diff_col <- paste0(subgroup_name, "_index_difference")
  
  # Check if columns exist
  if (!first_index_col %in% names(comprehensive_phn_data)) {
    stop("First period index column not found: ", first_index_col)
  }
  if (!second_index_col %in% names(comprehensive_phn_data)) {
    stop("Second period index column not found: ", second_index_col)
  }
  
  # Prepare mapping data
  map_data <- comprehensive_phn_data %>%
    select(phn_name, !!sym(first_index_col), !!sym(second_index_col)) %>%
    rename(
      first_period_index = !!sym(first_index_col),
      second_period_index = !!sym(second_index_col)
    ) %>%
    mutate(
      index_difference = second_period_index - first_period_index
    ) %>%
    filter(!is.na(first_period_index) | !is.na(second_period_index)) %>%
    # Additional filtering for difference maps to ensure no NA values
    {if (create_diff_map) filter(., !is.na(index_difference)) else .}
  
  # 2. Calculate scale ranges
  if (create_diff_map) {
    # For difference map, calculate symmetric range around 0
    diff_values <- map_data$index_difference
    diff_max_abs <- max(abs(diff_values), na.rm = TRUE)
    diff_min <- -diff_max_abs
    diff_max <- diff_max_abs
    
    # Round for consistency
    diff_min <- floor(diff_min * 100) / 100
    diff_max <- ceiling(diff_max * 100) / 100
  } else {
    # For regular composite maps
    all_indices <- c(map_data$first_period_index, map_data$second_period_index)
    index_min <- min(all_indices, na.rm = TRUE)
    index_max <- max(all_indices, na.rm = TRUE)
    
    # Add small buffer and round for consistency
    index_min <- floor(index_min * 100) / 100
    index_max <- ceiling(index_max * 100) / 100
  }
  
  # 3. Merge with shapefile
  if (create_diff_map) {
    # Create difference map data
    diff_map_shp <- phn_shp %>%
      left_join(map_data, by = c("PHN_NAME" = "phn_name")) %>%
      select(PHN_CODE, PHN_NAME, geometry, index_difference) %>%
      filter(!is.na(index_difference))
  } else {
    # Create mapping data for both periods
    first_period_shp <- phn_shp %>%
      left_join(map_data, by = c("PHN_NAME" = "phn_name")) %>%
      select(PHN_CODE, PHN_NAME, geometry, first_period_index) %>%
      rename(composite_index = first_period_index) %>%
      filter(!is.na(composite_index))
    
    second_period_shp <- phn_shp %>%
      left_join(map_data, by = c("PHN_NAME" = "phn_name")) %>%
      select(PHN_CODE, PHN_NAME, geometry, second_period_index) %>%
      rename(composite_index = second_period_index) %>%
      filter(!is.na(composite_index))
  }
  
  # 4. Set default titles and subtitles
  if (create_diff_map) {
    if (is.null(diff_title)) {
      diff_title <- paste0("PHN ", subgroup_name, " Late HIV Diagnosis - Composite Index Change")
    }
    if (is.null(diff_subtitle)) {
      years1 <- stringr::str_extract_all(first_period, "\\d{4}")[[1]]
      years2 <- stringr::str_extract_all(second_period, "\\d{4}")[[1]]
      if (length(years1) == 2 && length(years2) == 2) {
        diff_subtitle <- paste0(years2[1], "-", years2[2], " vs ", years1[1], "-", years1[2])
      } else {
        diff_subtitle <- paste0(second_period, " vs ", first_period)
      }
    }
  } else {
    if (is.null(main_title)) {
      main_title <- paste0("PHN ", subgroup_name, " Late HIV Diagnosis - Composite Index Analysis")
    }
    
    if (is.null(first_period_subtitle)) {
      years <- stringr::str_extract_all(first_period, "\\d{4}")[[1]]
      if (length(years) == 2) {
        first_period_subtitle <- paste0(years[1], "-", years[2])
      } else {
        first_period_subtitle <- first_period
      }
    }
    
    if (is.null(second_period_subtitle)) {
      years <- stringr::str_extract_all(second_period, "\\d{4}")[[1]]
      if (length(years) == 2) {
        second_period_subtitle <- paste0(years[1], "-", years[2])
      } else {
        second_period_subtitle <- second_period
      }
    }
  }
  
  # 5. Function to create individual maps (full or zoomed)
  create_single_map <- function(shp_data, period_subtitle, show_legend = TRUE, 
                                show_main_title = TRUE, is_zoomed = FALSE, 
                                zoomed_legend = TRUE,
                                zoom_bbox = NULL, manual_label_points = NULL,
                                is_diff_map = FALSE, map_title = NULL, 
                                extra_text = "" ) {
    # override legend show if we're zoomed but zoomed_legend is FALSE
    draw_legend <- if (is_zoomed) zoomed_legend else show_legend
    
    if (is_diff_map) {
      # Create difference map
      map_obj <- tm_shape(shp_data, bbox = zoom_bbox) +
        tm_polygons(
          fill = "index_difference",
          fill.scale = tm_scale_continuous(
            values = diff_palette,
            limits = c(diff_min, diff_max),
            midpoint = 0
          ),
          fill.legend = tm_legend(
            title = diff_legend_title,
            frame = FALSE,
            show = draw_legend,
            title.size = if(is_zoomed) 1 else 1,
            text.size = if(is_zoomed) 0.8 else 0.8,
            position = tm_pos_in(legend_x, legend_y),
            reverse = TRUE
          ),
          col = "gray40",
          lwd = 0.5
        ) +
        tm_layout(
          frame = FALSE,
          asp = zoom_aspect_ratio,
          inner.margins = c(0.001, 0.001, 0.001, 0.001),
          outer.margins = c(0.001, 0.001, 0.001, 0.001)
        )
    } else {
      # Create regular composite index map
      map_obj <- tm_shape(shp_data, bbox = zoom_bbox) +
        tm_polygons(
          fill = "composite_index",
          fill.scale = tm_scale_continuous(
            values = index_palette,
            limits = c(index_min, index_max)
          ),
          fill.legend = tm_legend(
            title = legend_title,
            frame = FALSE,
            show = draw_legend,
            title.size = if(is_zoomed) 1.5 else 1.5,
            text.size = if(is_zoomed) 1.5 else 1.5,
            position = tm_pos_in(legend_x, legend_y)
          ),
          col = "gray40",
          col_alpha = 0.5
        ) +
        tm_layout(
          frame = FALSE,
          asp = zoom_aspect_ratio,
          inner.margins = c(0.001, 0.001, 0.001, 0.001),
          outer.margins = c(0.001, 0.001, 0.001, 0.001),
          legend.reverse = TRUE
        )
    }
    
    # Add main title if requested
    if (show_main_title) {
      title_to_use <- if (!is.null(map_title)) map_title else main_title
      map_obj <- map_obj +
        tm_title(
          text = title_to_use,
          position = tm_pos_in(main_title_x, 1),
          size = if(is_zoomed) 1.2 else 1.2,
          fontface = "bold"
        )
    }
    
    # Add period subtitle
    map_obj <- map_obj +
      tm_title(
        text = period_subtitle,
        position = tm_pos_in(subtitle_x, subtitle_y),
        size = if(is_zoomed) 1 else 1
      )
    
    # Add labels for zoomed maps only
    if (is_zoomed) {
      # Define special handling for PHN labels
      manual_position_phns <- c("PHN201", "PHN202", "PHN102", "PHN103", "PHN501", "PHN502")
      if (any(zoom_phn %in% c("PHN102","PHN103"))) {
        manual_position_phns <- c(manual_position_phns, "PHN101")
      }
      # Add regular labels (for PHNs that don't need special positioning)
      map_obj <- map_obj +
        tm_shape(shp_data %>% filter(!PHN_CODE %in% manual_position_phns)) +
        tm_text("PHN_NAME", 
                size = 1.2, 
                col = "black")
      
      # Add manual labels if available
      if (!is.null(manual_label_points) && nrow(manual_label_points) > 0) {
        map_obj <- map_obj +
          tm_shape(manual_label_points) +
          tm_text("PHN_NAME", 
                  size = 1.2, 
                  col = "black")
      }
    }
    
    if (nzchar(extra_text)) {
      map_obj <- map_obj +
        tm_credits(
          text     = extra_text,
          position = tm_pos_out("center","top"),
          size     = if (is_zoomed) 1.5 else 1.5,
          fontface = "bold"
        )
    }
    
    if (is_zoomed && nzchar(phn101_text)) {
      map_obj <- map_obj +
        tm_credits(
          text     = phn101_text,
          position = tm_pos_in(0.553, 0.25),
          size     = 1.2,
          fontface = "plain"
        )
    }
    # Add compass and scale bar for single maps or second period maps (only for full maps)
    #if ((!show_main_title && !is_zoomed) || (is_diff_map && !is_zoomed)) {
    #  map_obj <- map_obj +
    #    tm_compass(
    #      type = "arrow",
    #      position = tm_pos_in("right", "bottom"),
    #      size = 2,
    #      text.size = 0.7,
    #      show.labels = 1,
    #      cardinal.directions = c("N")
    #    ) +
    #    tm_scalebar(
    #      position = tm_pos_in("left", "bottom"),
    #      text.size = 0.6,  # Reduced font size
    #      breaks = c(0, 100, 200),  # Shorter breaks for zoomed maps
    #      text.color = "black"
    #    )
    #}
    
    return(map_obj)
  }
  
  # 6. Calculate zoom parameters if zoom_phn is specified
  zoom_bbox <- NULL
  manual_label_points <- NULL
  
  if (!is.null(zoom_phn)) {
    # Define special handling for PHN labels
    manual_position_phns <- c("PHN201", "PHN202", "PHN102", "PHN103", "PHN501", "PHN502")
    if (any(zoom_phn %in% c("PHN102","PHN103"))) {
      manual_position_phns <- c(manual_position_phns, "PHN101")
    }
    phn_pairs <- list(
      c("PHN201", "PHN202"),
      c("PHN102", "PHN103"),
      c("PHN501", "PHN502")
    )
    
    # Expand zoom to include paired PHNs for visualization
    expanded_zoom_phn <- zoom_phn
    for (pair in phn_pairs) {
      if (any(pair %in% zoom_phn)) {
        expanded_zoom_phn <- unique(c(expanded_zoom_phn, pair))
      }
    }
    
    # Filter zoom data (use appropriate shapefile)
    zoom_data <- if (create_diff_map) {
      diff_map_shp %>% filter(PHN_CODE %in% expanded_zoom_phn)
    } else {
      first_period_shp %>% filter(PHN_CODE %in% expanded_zoom_phn)
    }
    
    if (nrow(zoom_data) > 0) {
      # Calculate bounding box
      bbox <- st_bbox(zoom_data)
      center_x <- (bbox["xmin"] + bbox["xmax"]) / 2
      center_y <- (bbox["ymin"] + bbox["ymax"]) / 2
      
      # Calculate dimensions with desired aspect ratio
      current_width <- (bbox["xmax"] - bbox["xmin"]) * zoom_rate
      current_height <- (bbox["ymax"] - bbox["ymin"]) * zoom_rate
      current_aspect <- current_width / current_height
      
      if (current_aspect > zoom_aspect_ratio) {
        new_height <- current_width / zoom_aspect_ratio
        half_height <- new_height / 2
        new_width <- current_width
        half_width <- new_width / 2
      } else {
        new_width <- current_height * zoom_aspect_ratio
        half_width <- new_width / 2
        new_height <- current_height
        half_height <- new_height / 2
      }
      
      new_xmin <- center_x - half_width
      new_xmax <- center_x + half_width
      new_ymin <- center_y - half_height
      new_ymax <- center_y + half_height
      
      zoom_bbox <- c(new_xmin, new_ymin, new_xmax, new_ymax)
      
      # Handle manual label positioning (same logic as before)
      reference_shp <- if (create_diff_map) diff_map_shp else first_period_shp
      manual_labels <- reference_shp %>%
        filter(PHN_CODE %in% manual_position_phns) %>%
        st_as_sf()
      
      # Only proceed if there are manual labels to process
      if (nrow(manual_labels) > 0) {
        manual_labels$label_x <- NA
        manual_labels$label_y <- NA
        
        # Set custom positions for each PHN that needs special handling
        # Suppress warnings for st_centroid
        suppressWarnings({
          phn201_idx <- which(manual_labels$PHN_CODE == "PHN201")
          if (length(phn201_idx) > 0) {
            phn201_centroid <- st_centroid(manual_labels[phn201_idx,])
            phn201_coords <- st_coordinates(phn201_centroid)
            manual_labels$label_x[phn201_idx] <- phn201_coords[1] * 0.999
            manual_labels$label_y[phn201_idx] <- phn201_coords[2] * 0.999
          }
          
          phn202_idx <- which(manual_labels$PHN_CODE == "PHN202")
          if (length(phn202_idx) > 0) {
            phn202_centroid <- st_centroid(manual_labels[phn202_idx,])
            phn202_coords <- st_coordinates(phn202_centroid)
            manual_labels$label_x[phn202_idx] <- phn202_coords[1] * 1
            manual_labels$label_y[phn202_idx] <- phn202_coords[2] * 1.0018
          }
          
          phn102_idx <- which(manual_labels$PHN_CODE == "PHN102")
          if (length(phn102_idx) > 0) {
            phn102_centroid <- st_centroid(manual_labels[phn102_idx,])
            phn102_coords <- st_coordinates(phn102_centroid)
            manual_labels$label_x[phn102_idx] <- phn102_coords[1] * 1.0035
            manual_labels$label_y[phn102_idx] <- phn102_coords[2] * 1.001
          }
          
          phn103_idx <- which(manual_labels$PHN_CODE == "PHN103")
          if (length(phn103_idx) > 0) {
            phn103_centroid <- st_centroid(manual_labels[phn103_idx,])
            phn103_coords <- st_coordinates(phn103_centroid)
            manual_labels$label_x[phn103_idx] <- phn103_coords[1] * 1
            manual_labels$label_y[phn103_idx] <- phn103_coords[2] * 1.002
          }
          
          phn501_idx <- which(manual_labels$PHN_CODE == "PHN501")
          if (length(phn501_idx) > 0) {
            phn501_centroid <- st_centroid(manual_labels[phn501_idx,])
            phn501_coords <- st_coordinates(phn501_centroid)
            manual_labels$label_x[phn501_idx] <- phn501_coords[1] * 1
            manual_labels$label_y[phn501_idx] <- phn501_coords[2] * 1
          }
          
          phn502_idx <- which(manual_labels$PHN_CODE == "PHN502")
          if (length(phn502_idx) > 0) {
            phn502_centroid <- st_centroid(manual_labels[phn502_idx,])
            phn502_coords <- st_coordinates(phn502_centroid)
            manual_labels$label_x[phn502_idx] <- phn502_coords[1] * 1.0036
            manual_labels$label_y[phn502_idx] <- phn502_coords[2] * 1.02
          }
        })
        
        # Filter manual labels to only include those in the expanded zoom area
        manual_labels_filtered <- manual_labels %>% 
          filter(PHN_CODE %in% expanded_zoom_phn, 
                 !is.na(label_x), !is.na(label_y))  # Ensure no NA coordinates
        
        if (nrow(manual_labels_filtered) > 0) {
          manual_label_points <- st_as_sf(
            data.frame(
              PHN_CODE = manual_labels_filtered$PHN_CODE,
              PHN_NAME = manual_labels_filtered$PHN_NAME,
              geometry = st_sfc(
                mapply(function(x, y) st_point(c(x, y)), 
                       manual_labels_filtered$label_x, 
                       manual_labels_filtered$label_y, 
                       SIMPLIFY = FALSE),
                crs = st_crs(manual_labels_filtered)
              )
            )
          )
        }
      }
    }
  }
  
  # 7. Create maps based on diff_map setting
  if (create_diff_map) {
    # Create difference map only
    diff_map <- create_single_map(
      diff_map_shp, 
      diff_subtitle, 
      show_legend = TRUE, 
      show_main_title = TRUE,
      is_zoomed = !is.null(zoom_phn),
      zoomed_legend = zoomed_legend,
      zoom_bbox = zoom_bbox,
      manual_label_points = manual_label_points,
      is_diff_map = TRUE,
      map_title = diff_title,
      extra_text    = diff_text
    )
    
    combined_plot <- diff_map
    
  } else {
    # Create two-period comparison maps
    first_map <- create_single_map(
      first_period_shp, 
      first_period_subtitle, 
      show_legend = first_map_legend, 
      show_main_title = TRUE,
      is_zoomed = !is.null(zoom_phn),
      zoomed_legend = zoomed_legend,
      zoom_bbox = zoom_bbox,
      manual_label_points = manual_label_points,
      extra_text      = first_text
    )
    
    second_map <- create_single_map(
      second_period_shp, 
      second_period_subtitle, 
      show_legend = FALSE, 
      show_main_title = second_map_title,
      is_zoomed = !is.null(zoom_phn),
      zoomed_legend = zoomed_legend,
      zoom_bbox = zoom_bbox,
      manual_label_points = manual_label_points,
      extra_text      = second_text
    )
    
    # Combine maps (always vertical layout)
    combined_plot <- tmap_arrange(
      first_map, 
      second_map, 
      ncol = 1, 
      nrow = 2
    )
  }
  
  # 8. Save plots if requested
  if (save_plots && !is.null(figFolder) && !is.null(filename_prefix)) {
    # Ensure output directory exists
    if (!dir.exists(figFolder)) {
      dir.create(figFolder, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Create filename
    current_date <- format(Sys.Date(), "%Y%m%d")
    zoom_suffix <- if (!is.null(zoom_phn)) "_zoomed" else ""
    map_type <- if (create_diff_map) "_diff_map" else "_composite_maps"
    filename <- paste0(filename_prefix, "_", subgroup_name, map_type, 
                       zoom_suffix, "_", current_date, ".png")
    filepath <- file.path(figFolder, filename)
    
    # Save combined plot
    if (!file.exists(filepath)) {
      tryCatch({
        # Adjust dimensions based on map type
        if (create_diff_map) {
          width <- 8
          height <- 5  # Single map height
        } else {
          width <- 8
          height <- 10  # Two maps stacked vertically
        }
        
        # Check if combined_plot is valid before saving
        if (!is.null(combined_plot)) {
          tmap_save(combined_plot, 
                    filename = filepath,
                    width = width,
                    height = height,
                    dpi = 300)
          message("Saved plot to: ", filepath)
        } else {
          message("Combined plot is NULL, cannot save")
        }
      }, error = function(e) {
        message("Error saving plot: ", e$message)
        message("This might be due to missing data or invalid map parameters")
      })
    } else {
      message("File already exists: ", filepath)
    }
  }
  
  # 9. Return results
  result_list <- list(
    combined_plot = combined_plot,
    map_data = map_data,
    scale_info = list(
      subgroup = subgroup_name,
      first_period = first_period,
      second_period = second_period,
      is_zoomed = !is.null(zoom_phn),
      is_diff_map = create_diff_map
    )
  )
  
  # Add period-specific or difference-specific data to results
  if (create_diff_map) {
    result_list$diff_map <- diff_map
    result_list$scale_info$diff_min <- diff_min
    result_list$scale_info$diff_max <- diff_max
  } else {
    result_list$first_map <- first_map
    result_list$second_map <- second_map
    result_list$scale_info$index_min <- index_min
    result_list$scale_info$index_max <- index_max
  }
  
  return(result_list)
}
