# =============================================================================
# Scatter_plot_composite_index.R
# Purpose : create_quadrant_analysis() — per-PHN "late diagnosis composite index"
#           and the split-period scatter plot.
# Method  : composite index = w1*proportion + w2*normalized_count, where
#           normalized_count = count / max_total. In split-period mode the
#           weights (w1,w2) and max_total are computed ONCE across both halves
#           and shared, so the two periods are on a comparable scale.
# Input   : hiv_data (one row per notification; needs year_diag, phn_name,
#           the flag named by `varname`, and any filter columns used).
# Output  : list(plot, phn_summary, composite_index_info,
#           composite_index_comparison [paired t-test + Wilcoxon HL], ...).
# Depends : dplyr, ggplot2, scales, rlang.
# =============================================================================

#### Function to create PHN quadrant analysis with customizable PHN labels, composite index option, and variable selection ###
create_quadrant_analysis <- function(
    hiv_data,
    start_year = NULL,
    end_year = NULL,
    previ_diag_overseas = NULL,
    # Variable selection
    varname = "late_hiv_diag_flag",     # Variable to analyze (default: late diagnosis)
    # Filtering options
    exposure_filter = NULL,      # hiv_exposure_risk
    sex_filter = NULL,           # sex
    gender_filter = NULL,        # gender
    region_birth_filter = NULL,  # region_birth
    au_birth_filter = NULL,      # au_birth
    lang_home_filter = NULL,     # lang_home
    place_acq_filter = NULL,     # place_acq
    state_res_filter = NULL,     # state_res
    phn_res_filter = NULL,       # phn_res
    age_filter = NULL,           # age_hiv_notif (e.g., c(18:49) for under 50)
    cd4_filter = NULL,           # cd4_count_diag (e.g., c(0:199) for low CD4)
    # Plot options
    title = NULL,
    sub_title = NULL,           # Manual subtitle
    x_max = NULL,
    y_max = NULL,
    break_scale = 50,         # Breaks for x-axis
    average_per_year = FALSE,   # Whether to average counts per year
    legend = TRUE,
    # Composite index options
    composite_index = FALSE,     # Toggle composite index coloring
    index_palette = "viridis",   # Color palette for composite index
    color_range_data = FALSE,    # Toggle color scale range
    # PHN labels in four different directions
    label_lefttop = NULL,       # PHNs to label with lines to upper left
    label_righttop = NULL,      # PHNs to label with lines to upper right  
    label_leftbottom = NULL,    # PHNs to label with lines to lower left
    label_rightbottom = NULL,   # PHNs to label with lines to lower right
    label_top = NULL,          # PHNs to label with lines to top
    label_bottom = NULL,       # PHNs to label with lines to bottom
    label_right = NULL,         # PHNs to label with lines to right
    label_left = NULL,          # PHNs to label with lines to left
    label_length = 0.03,      # Length of label lines
    label_rightbottom_extralower = NULL,
    # Colors for quadrants
    color_high_high = "#e41a1c",     # Red for high priority
    color_high_low = "#ff7f00",      # Yellow/orange for medium priority
    color_low_low = "#4daf4a",        # Green for lower priority
    # Split by period
    split_period = FALSE,
    period = "first"  # or "second"
) {
  library(ggplot2)
  library(dplyr)
  library(viridis)  # For viridis color palettes
  
  # 1. Filter data
  filtered_data <- hiv_data %>%
    filter(!is.na(phn_res)) # Ensure PHN is not NA
  
  # Apply year filters
  if (!is.null(start_year)) filtered_data <- filtered_data %>% filter(year_diag >= start_year)
  if (!is.null(end_year)) filtered_data <- filtered_data %>% filter(year_diag <= end_year)
  
  
  
  
  # Apply filter for previously diagnosed overseas if specified
  if (!is.null(previ_diag_overseas)) {
    if (previ_diag_overseas == TRUE) {
      filtered_data <- filtered_data %>%
        filter(previ_diag_overseas == 1)
    } else if (previ_diag_overseas == FALSE) {
      filtered_data <- filtered_data %>%
        filter(previ_diag_overseas == 0)
    }
  }
  
  # Apply demographic filters
  if (!is.null(exposure_filter)) filtered_data <- filtered_data %>% 
    filter(hiv_exposure_risk %in% exposure_filter)
  if (!is.null(sex_filter)) filtered_data <- filtered_data %>% 
    filter(sex %in% sex_filter)
  if (!is.null(gender_filter)) filtered_data <- filtered_data %>% 
    filter(gender %in% gender_filter)
  if (!is.null(region_birth_filter)) filtered_data <- filtered_data %>% 
    filter(region_birth %in% region_birth_filter)
  if (!is.null(au_birth_filter)) filtered_data <- filtered_data %>%
    filter(au_birth %in% au_birth_filter)
  if (!is.null(lang_home_filter)) filtered_data <- filtered_data %>% 
    filter(lang_home %in% lang_home_filter)
  if (!is.null(place_acq_filter)) filtered_data <- filtered_data %>% 
    filter(place_acq %in% place_acq_filter)
  if (!is.null(state_res_filter)) filtered_data <- filtered_data %>% 
    filter(state_res %in% state_res_filter)
  if (!is.null(phn_res_filter)) filtered_data <- filtered_data %>% 
    filter(phn_res %in% phn_res_filter)
  
  # Apply age filter
  if (!is.null(age_filter)) {
    filtered_data <- filtered_data %>% 
      filter(!is.na(age_hiv_notif), age_hiv_notif %in% age_filter)
  }
  
  # Apply CD4 filter
  if (!is.null(cd4_filter)) {
    filtered_data <- filtered_data %>% 
      filter(!is.na(cd4_count_diag), cd4_count_diag %in% cd4_filter)
  }
  
  # 2. Handle variable selection - define variables, filtering, and aggregation functions
  # Setup variable names, filtering, and aggregation function based on varname
  switch(varname,
         "late_hiv_diag_flag" = {
           filtered_data <- filtered_data %>% filter(!is.na(late_hiv_diag_flag))
           var_col <- "late_hiv_diag_flag"
           var_label <- "Late HIV Diagnosis"
           x_axis_label <- "Number of late HIV diagnoses"
           y_axis_label <- "Proportion of late HIV diagnoses"
           agg_fn <- function(x) sum(x, na.rm = TRUE)
         },
         "advanced_hiv_diag_flag" = {
           filtered_data <- filtered_data %>% filter(!is.na(advanced_hiv_diag_flag))
           var_col <- "advanced_hiv_diag_flag"
           var_label <- "Advanced HIV"
           x_axis_label <- "Number of Advanced HIV Cases"
           y_axis_label <- "Proportion of Advanced HIV"
           agg_fn <- function(x) sum(x, na.rm = TRUE)
         },
         "overseas_born_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(au_birth))
           var_col <- "au_birth"
           var_label <- "Overseas Born"
           x_axis_label <- "Number of Overseas Born"
           y_axis_label <- "Proportion of Overseas Born"
           agg_fn <- function(x) sum(x == "Overseas", na.rm = TRUE)
         },
         "australia_born_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(au_birth))
           var_col <- "au_birth"
           var_label <- "Australia Born"
           x_axis_label <- "Number of Australia Born"
           y_axis_label <- "Proportion of Australia Born"
           agg_fn <- function(x) sum(x == "Australia", na.rm = TRUE)
         },
         "newly_acq_hiv_flag" = {
           filtered_data <- filtered_data %>% filter(!is.na(newly_acq_hiv_flag))
           var_col <- "newly_acq_hiv_flag"
           var_label <- "Newly Acquired HIV"
           x_axis_label <- "Number of Newly Acquired HIV"
           y_axis_label <- "Proportion of Newly Acquired HIV"
           agg_fn <- function(x) sum(x, na.rm = TRUE)
         },
         "prev_diag_overseas_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(previ_diag_overseas))
           var_col <- "previ_diag_overseas"
           var_label <- "Previous Diagnosis Overseas"
           x_axis_label <- "Number Previously Diagnosed Overseas"
           y_axis_label <- "Proportion of Previous Overseas Diagnosis"
           agg_fn <- function(x) sum(x == 1, na.rm = TRUE)
         },
         "msm_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(hiv_exposure_risk))
           var_col <- "hiv_exposure_risk"
           var_label <- "MSM Exposure"
           x_axis_label <- "Number of MSM Exposures"
           y_axis_label <- "Proportion of MSM Exposure"
           agg_fn <- function(x) sum(x %in% c("MSM", "MSMIDU"), na.rm = TRUE)
         },
         "hetero_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(hiv_exposure_risk))
           var_col <- "hiv_exposure_risk"
           var_label <- "Heterosexual Exposure"
           x_axis_label <- "Number of Heterosexual Exposures"
           y_axis_label <- "Proportion of Heterosexual Exposure"
           agg_fn <- function(x) sum(x == "Hetero", na.rm = TRUE)
         },
         "female_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(sex))
           var_col <- "sex"
           var_label <- "Female"
           x_axis_label <- "Number of Females"
           y_axis_label <- "Proportion of Female"
           agg_fn <- function(x) sum(x == "Female", na.rm = TRUE)
         },
         "male_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(sex))
           var_col <- "sex"
           var_label <- "Male"
           x_axis_label <- "Number of Males"
           y_axis_label <- "Proportion of Male"
           agg_fn <- function(x) sum(x == "Male", na.rm = TRUE)
         },
         "english_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(lang_home))
           var_col <- "lang_home"
           var_label <- "English Speaking"
           x_axis_label <- "Number of English Speakers"
           y_axis_label <- "Proportion of English Speaking"
           agg_fn <- function(x) sum(x == "English", na.rm = TRUE)
         },
         "non_english_prop" = {
           filtered_data <- filtered_data %>% filter(!is.na(lang_home))
           var_col <- "lang_home"
           var_label <- "Non-English Speaking"
           x_axis_label <- "Number of Non-English Speakers"
           y_axis_label <- "Proportion of Non-English Speaking"
           agg_fn <- function(x) sum(x == "Non-English", na.rm = TRUE)
         },
         {
           stop("Unsupported varname: ", varname)
         }
  )
  
  # Handle period splitting if requested
  if (split_period) {
    if (is.null(start_year) || is.null(end_year)) {
      stop("Both start_year and end_year must be provided when split_period = TRUE.")
    }
    
    total_years <- end_year - start_year + 1
    midpoint <- floor(total_years / 2)
    mid_year <- start_year + midpoint - 1
    
    # Store original filtered data for calculating max(sum) across both periods
    full_filtered_data <- filtered_data
    
    # Filter by the selected half-period
    if (period == "first") {
      filtered_data <- filtered_data %>% filter(year_diag >= start_year & year_diag <= mid_year)
    } else if (period == "second") {
      filtered_data <- filtered_data %>% filter(year_diag > mid_year & year_diag <= end_year)
    } else {
      stop("Invalid period value. Use 'first' or 'second'.")
    }
  }  
  
  # Check if we have data left after all the filtering
  if (nrow(filtered_data) == 0) {
    stop("No data remaining after applying all filters. Please adjust your filter criteria.")
  }
  
  # Determine divisor for averaging
  if (average_per_year) {
    if (is.null(start_year) || is.null(end_year)) {
      stop("Both start_year and end_year must be provided when average_per_year = TRUE.")
    }
    average <- end_year - start_year + 1
  } else {
    average <- 1
  }
  
  # 3. Create PHN-level summary data using the selected variable
  phn_summary <- filtered_data %>%
    # Group by PHN
    group_by(phn_name) %>%
    # Calculate metrics for each PHN
    summarize(
      total_cases = n()/average,
      # Count of cases with the selected variable
      var_count = agg_fn(!!sym(var_col))/average,
      # Proportion of cases with the selected variable
      var_prop = var_count / total_cases,
      .groups = "drop"
    ) %>%
    # Rename columns for consistency with rest of function
    rename(
      late_diagnoses = var_count,
      late_diag_prop = var_prop
    )
  
  # Compute median values for creating quadrants (only needed when composite_index = FALSE)
  median_diagnoses <- median(phn_summary$late_diagnoses, na.rm = TRUE)
  median_prop <- median(phn_summary$late_diag_prop, na.rm = TRUE)
  
  # 4a. Calculate composite index if requested
  if (composite_index) {
    if (split_period) {
      # Calculate late_diagnoses sums for both periods across all PHNs
      first_sum <- full_filtered_data %>%
        filter(year_diag >= start_year & year_diag <= mid_year) %>%
        group_by(phn_name) %>%
        summarize(late = agg_fn(!!sym(var_col)), .groups = "drop") %>%
        summarize(total = sum(late, na.rm = TRUE)) %>%
        pull(total)
      
      second_sum <- full_filtered_data %>%
        filter(year_diag > mid_year & year_diag <= end_year) %>%
        group_by(phn_name) %>%
        summarize(late = agg_fn(!!sym(var_col)), .groups = "drop") %>%
        summarize(total = sum(late, na.rm = TRUE)) %>%
        pull(total)
      # Shared denominator across both periods -> counts are comparable period-to-period.      
      max_total <- max(first_sum, second_sum, na.rm = TRUE)
      
      phn_summary <- phn_summary %>%
        mutate(
          normalized_count = late_diagnoses / max_total
        )
    } else {
      phn_summary <- phn_summary %>%
        mutate(
          normalized_count = late_diagnoses / sum(late_diagnoses, na.rm = TRUE)
        )
    }
    
    
    if (split_period) {
      # Compute combined ranges across both periods
      first_data <- full_filtered_data %>% filter(year_diag >= start_year & year_diag <= mid_year)
      second_data <- full_filtered_data %>% filter(year_diag > mid_year & year_diag <= end_year)
      
      get_range_stats <- function(data_half) {
        temp_phn_summary <- data_half %>%
          group_by(phn_name) %>%
          summarize(
            total_cases = n() / average,
            var_count = agg_fn(!!sym(var_col)) / average,
            var_prop = var_count / total_cases,
            .groups = "drop"
          ) %>%
          mutate(
            normalized_count = var_count / max_total
          )
        list(
          prop_range = range(temp_phn_summary$var_prop, na.rm = TRUE),
          norm_range = range(temp_phn_summary$normalized_count, na.rm = TRUE)
        )
      }
      
      range1 <- get_range_stats(first_data)
      range2 <- get_range_stats(second_data)
      
      range_prop_combined <- max(range1$prop_range[2], range2$prop_range[2]) -
        min(range1$prop_range[1], range2$prop_range[1])
      range_norm_combined <- max(range1$norm_range[2], range2$norm_range[2]) -
        min(range1$norm_range[1], range2$norm_range[1])
      
      # Range-based weighting: each component is weighted by the OTHER component's range, so the two components contribute comparably regardless of their scales.
      w1 <- range_norm_combined / (range_prop_combined + range_norm_combined)
      w2 <- range_prop_combined / (range_prop_combined + range_norm_combined)
      
    } else {
      # Default behavior for non-split mode
      range_prop <- max(phn_summary$late_diag_prop, na.rm = TRUE) - min(phn_summary$late_diag_prop, na.rm = TRUE)
      range_norm <- max(phn_summary$normalized_count, na.rm = TRUE) - min(phn_summary$normalized_count, na.rm = TRUE)
      
      w1 <- range_norm / (range_prop + range_norm)
      w2 <- range_prop / (range_prop + range_norm)
    }
    
    
    # Calculate composite index
    phn_summary <- phn_summary %>%
      mutate(
        index_range_norm = (w1 * late_diag_prop) + (w2 * normalized_count)
      )
    
    if (split_period && color_range_data) {
      # Calculate composite index for both halves using full_filtered_data
      first_data <- full_filtered_data %>% filter(year_diag >= start_year & year_diag <= mid_year)
      second_data <- full_filtered_data %>% filter(year_diag > mid_year & year_diag <= end_year)
      
      get_index_range <- function(data_half) {
        temp_phn_summary <- data_half %>%
          group_by(phn_name) %>%
          summarize(
            total_cases = n() / average,
            var_count = agg_fn(!!sym(var_col)) / average,
            var_prop = var_count / total_cases,
            .groups = "drop"
          ) %>%
          mutate(
            normalized_count = var_count / max_total,
            index = (w1 * var_prop) + (w2 * normalized_count)
          )
        range(temp_phn_summary$index, na.rm = TRUE)
      }
      
      range3 <- get_index_range(first_data)
      range4 <- get_index_range(second_data)
      
      # Store min and max for color scale with rounding for consistency
      index_min_raw <- min(range3[1], range4[1])
      index_max_raw <- max(range3[2], range4[2])
      
      index_min <- floor(index_min_raw * 100) / 100
      index_max <- ceiling(index_max_raw * 100) / 100
      
    } else {
      # Use actual min/max from current phn_summary only
      index_min <- min(phn_summary$index_range_norm, na.rm = TRUE)
      index_max <- max(phn_summary$index_range_norm, na.rm = TRUE)
    }
  }
  
  # 4b. Create a column to assign quadrants and colors (only needed when composite_index = FALSE)
  if (!composite_index) {
    phn_summary <- phn_summary %>%
      mutate(
        quadrant = case_when(
          late_diag_prop >= median_prop & late_diagnoses >= median_diagnoses ~ "High-High",
          (late_diag_prop >= median_prop & late_diagnoses < median_diagnoses) | (late_diag_prop < median_prop & late_diagnoses >= median_diagnoses) ~ "High-Low or Low-High",
          late_diag_prop < median_prop & late_diagnoses < median_diagnoses ~ "Low-Low"
        ),
        color = case_when(
          quadrant == "High-High" ~ color_high_high,
          quadrant == "High-Low or Low-High" ~ color_high_low,
          quadrant == "Low-Low" ~ color_low_low
        )
      )
  }
  
  # Set defaults for axis limits if not provided
  if (is.null(x_max)) {
    x_max <- ceiling(max(phn_summary$late_diagnoses) * 1.1)
    # Round up to nearest 50
    x_max <- ceiling(x_max / 50) * 50
  }
  
  if (is.null(y_max)) {
    y_max <- 1  # Default to 1 for proportion
  }
  
  # Prepare PHN labels with offset positions in each direction
  # Upper left labels (high proportion, low count)
  lefttop_labels <- phn_summary %>% 
    filter(phn_name %in% label_lefttop) %>%
    mutate(
      x_text = late_diagnoses - (x_max * 0.03),
      y_text = late_diag_prop + (y_max * 0.02)
    )
  
  # Upper right labels (high proportion, high count)
  righttop_labels <- phn_summary %>% 
    filter(phn_name %in% label_righttop) %>%
    mutate(
      x_text = late_diagnoses + (x_max * 0.03),
      y_text = late_diag_prop + (y_max * 0.03)
    )
  
  # Upper labels (high proportion)
  top_labels <- phn_summary %>% 
    filter(phn_name %in% label_top) %>%
    mutate(
      x_text = late_diagnoses,
      y_text = late_diag_prop + (y_max * 0.07)
    )
  # Lower labels (low proportion)
  bottom_labels <- phn_summary %>% 
    filter(phn_name %in% label_bottom) %>%
    mutate(
      x_text = late_diagnoses,
      y_text = late_diag_prop - (y_max * 0.07)
    )
  # Left labels (low count)
  left_labels <- phn_summary %>% 
    filter(phn_name %in% label_left) %>%
    mutate(
      x_text = late_diagnoses - (x_max * 0.03),
      y_text = late_diag_prop
    )
  
  # Right labels (high count)
  right_labels <- phn_summary %>% 
    filter(phn_name %in% label_right) %>%
    mutate(
      x_text = late_diagnoses + (x_max * 0.03),
      y_text = late_diag_prop
    )
  # Lower left labels (low proportion, low count)
  leftbottom_labels <- phn_summary %>% 
    filter(phn_name %in% label_leftbottom) %>%
    mutate(
      x_text = late_diagnoses - (x_max * 0.03),
      y_text = late_diag_prop - (y_max * 0.03)
    )
  
  # Lower right labels (low proportion, high count)
  rightbottom_labels <- phn_summary %>% 
    filter(phn_name %in% label_rightbottom) %>%
    mutate(
      x_text = late_diagnoses + (x_max * 0.03),
      y_text = late_diag_prop - (y_max * label_length)
    )
  
  # Extra lower right labels (if provided)
  rightbottom_extralower_labels <- phn_summary %>% 
    filter(phn_name %in% label_rightbottom_extralower) %>%
    mutate(
      x_text = late_diagnoses + (x_max * 0.03),
      y_text = late_diag_prop - (y_max * 0.15)
    )
  
  
  # Build automatic subtitle with filters (if manual subtitle not provided)
  if (is.null(sub_title)) {
    subtitle_parts <- c()
    
    if (!is.null(start_year) || !is.null(end_year)) {
      year_range <- paste0(
        ifelse(is.null(start_year), "Start", start_year),
        "-",
        ifelse(is.null(end_year), "End", end_year)
      )
      subtitle_parts <- c(subtitle_parts, year_range)
    }
    
    if (!is.null(exposure_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Exposure: ", exposure_filter))
    if (!is.null(sex_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Sex: ", sex_filter))
    if (!is.null(gender_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Gender: ", gender_filter))
    if (!is.null(region_birth_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Region: ", region_birth_filter))
    if (!is.null(au_birth_filter))
      subtitle_parts <- c(subtitle_parts, paste0("Birthplace: ", au_birth_filter))
    if (!is.null(lang_home_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Language: ", lang_home_filter))
    if (!is.null(place_acq_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("Acquired: ", place_acq_filter))
    if (!is.null(state_res_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("State: ", state_res_filter))
    if (!is.null(phn_res_filter)) 
      subtitle_parts <- c(subtitle_parts, paste0("PHN: ", phn_res_filter))
    
    if (!is.null(previ_diag_overseas)) {
      if (previ_diag_overseas) {
        subtitle_parts <- c(subtitle_parts, "Only previously diagnosed overseas")
      } else {
        subtitle_parts <- c(subtitle_parts, "Excluding previously diagnosed overseas")
      }
    }
    # Add age filter to subtitle
    if (!is.null(age_filter)) {
      age_range <- paste0("Age: ", min(age_filter), "-", max(age_filter))
      subtitle_parts <- c(subtitle_parts, age_range)
    }
    
    # Add CD4 filter to subtitle
    if (!is.null(cd4_filter)) {
      cd4_range <- paste0("CD4: ", min(cd4_filter), "-", max(cd4_filter))
      subtitle_parts <- c(subtitle_parts, cd4_range)
    }
    filter_subtitle <- if(length(subtitle_parts) > 0) {
      paste(subtitle_parts, collapse = ", ")
    } else {
      NULL
    }
    
    # Add median values to subtitle for quadrant mode only
    if (!composite_index) {
      final_subtitle <- if(is.null(filter_subtitle)) {
        paste0("Median values: ", median_diagnoses, " cases, ", 
               scales::percent(median_prop, accuracy = 0.1), " proportion")
      } else {
        paste0(filter_subtitle, "\nMedian values: ", median_diagnoses, " cases, ", 
               scales::percent(median_prop, accuracy = 0.1), " proportion")
      }
    } else {
      # For composite index, add weights to subtitle instead of median values
      final_subtitle <- if(is.null(filter_subtitle)) {
        paste0("Composite index weights: ", 
               round(w1, 2), " (proportion), ", 
               round(w2, 2), " (normalized count)")
      } else {
        paste0(filter_subtitle, "\nComposite index weights: ", 
               round(w1, 2), " (proportion), ", 
               round(w2, 2), " (normalized count)")
      }
    }
  } else {
    # Use manually provided subtitle
    final_subtitle <- sub_title
  }
  
  # 5. Create the quadrant plot
  # Base plot
  quadrant_plot <- ggplot(phn_summary, aes(x = late_diagnoses, y = late_diag_prop)) 
  
  # Add reference lines for quadrants only if not using composite index
  if (!composite_index) {
    quadrant_plot <- quadrant_plot +
      geom_vline(xintercept = median_diagnoses, linetype = "dashed", color = "gray50") +
      geom_hline(yintercept = median_prop, linetype = "dashed", color = "gray50")
  }
  
  # Add points with appropriate coloring based on composite_index flag
  if (composite_index) {
    # Continuous color scale based on composite index
    quadrant_plot <- quadrant_plot +
      geom_point(aes(color = index_range_norm), size = 3, alpha = 1)
    
    # Determine color scale limits based on color_range_data flag
    if (color_range_data) {
      # Use data min/max for color scale
      quadrant_plot <- quadrant_plot +
        scale_color_viridis_c(
          option = index_palette, 
          name = "Late diagnosis\nIndex",
          begin = 0.15,
          end = 1,
          limits = c(index_min, index_max),
          breaks = seq(floor(index_min*10)/10, ceiling(index_max*10)/10, length.out = 5)
        )
    } else {
      # Use fixed 0-1 range for color scale
      quadrant_plot <- quadrant_plot +
        scale_color_viridis_c(
          option = index_palette, 
          name = "Late diagnosis\nIndex",
          begin = 0.15,
          end = 1,
          limits = c(0, 1),
          breaks = seq(0, 1, by = 0.2)
        )
    }
  } else {
    # Categorical color scale based on quadrants
    quadrant_plot <- quadrant_plot +
      geom_point(aes(color = quadrant), size = 3, alpha = 1) +
      scale_color_manual(
        values = c(
          "High-High" = color_high_high,
          "High-Low or Low-High" = color_high_low,
          "Low-Low" = color_low_low
        ),
        labels = c(
          "High-High" = "High Priority",
          "High-Low or Low-High" = "Medium Priority",
          "Low-Low" = "Lower Priority"
        ),
        name = "Priority Level"
      )
  }
  
  # Scale axes with proper formatting
  quadrant_plot <- quadrant_plot +
    scale_y_continuous(
      labels = scales::percent_format(accuracy = 1),
      limits = c(0, y_max),
      breaks = seq(0, y_max, 0.25),
      expand = c(0, 0)
    ) +
    scale_x_continuous(
      limits = c(0, x_max),
      breaks = seq(0, x_max, break_scale),
      expand = c(0, 0)
    ) +
    
    # Set plot aesthetics and use dynamic axis labels based on variable
    labs(
      title = if(is.null(title)) {
        ifelse(composite_index, 
               paste0("PHN ", var_label, " - Composite Index Analysis"),
               paste0("PHN ", var_label, " Quadrant Analysis"))
      } else title,
      subtitle = final_subtitle,
      x = x_axis_label,
      y = y_axis_label
    ) +
    theme_minimal() +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black"),
      axis.text = element_text(color = "black"),
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      legend.position = if (legend) "bottom" else "none",
      aspect.ratio = 0.66  # Square aspect ratio for balanced visual
    )
  
  # 6. Add label connectors and text for each direction
  # Upper left labels
  if (!is.null(label_lefttop) && nrow(lefttop_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = lefttop_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = lefttop_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 1, vjust = 0, size = 3)
  }
  
  # Upper right labels
  if (!is.null(label_righttop) && nrow(righttop_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = righttop_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = righttop_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0, vjust = 0, size = 3)
  }
  
  # Upper labels
  if (!is.null(label_top) && nrow(top_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = top_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = top_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0.5, vjust = 0, size = 3)
  }
  
  # Lower labels
  if (!is.null(label_bottom) && nrow(bottom_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = bottom_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = bottom_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0.5, vjust = 1, size = 3)
  }
  
  # Left labels
  if (!is.null(label_left) && nrow(left_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = left_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = left_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 1, vjust = 0.5, size = 3)
  }
  
  # Right labels
  if (!is.null(label_right) && nrow(right_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = right_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = right_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0, vjust = 0.5, size = 3)
  }
  
  # Lower left labels
  if (!is.null(label_leftbottom) && nrow(leftbottom_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = leftbottom_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = leftbottom_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 1, vjust = 1, size = 3)
  }
  
  # Lower right labels
  if (!is.null(label_rightbottom) && nrow(rightbottom_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = rightbottom_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = rightbottom_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0, vjust = 1, size = 3)
  }
  
  # Extra lower right labels
  if (!is.null(label_rightbottom_extralower) && nrow(rightbottom_extralower_labels) > 0) {
    quadrant_plot <- quadrant_plot +
      geom_segment(data = rightbottom_extralower_labels,
                   aes(x = x_text, y = y_text,
                       xend = late_diagnoses, yend = late_diag_prop),
                   color = "black") +
      geom_text(data = rightbottom_extralower_labels,
                aes(x = x_text, y = y_text, label = phn_name),
                hjust = 0, vjust = 1.5, size = 3)
  }
  
  # 7. Create summary statistics by quadrant or composite index
  if (composite_index) {
    # For composite index, group by quartiles
    phn_summary <- phn_summary %>%
      mutate(
        index_quartile = ntile(index_range_norm, 4)
      ) %>%
      mutate(
        index_quartile_label = case_when(
          index_quartile == 4 ~ "Q4 (Highest Priority)",
          index_quartile == 3 ~ "Q3 (High Priority)",
          index_quartile == 2 ~ "Q2 (Medium Priority)",
          index_quartile == 1 ~ "Q1 (Lower Priority)"
        )
      )
    
    quadrant_summary <- phn_summary %>%
      group_by(index_quartile_label) %>%
      summarize(
        count = n(),
        mean_index = mean(index_range_norm),
        mean_var_count = mean(late_diagnoses),
        mean_var_prop = mean(late_diag_prop),
        phns = paste(phn_name, collapse = ", "),
        .groups = "drop"
      ) %>%
      arrange(desc(mean_index))
  } else {
    # For regular quadrants
    quadrant_summary <- phn_summary %>%
      group_by(quadrant) %>%
      summarize(
        count = n(),
        mean_var_count = mean(late_diagnoses),
        mean_var_prop = mean(late_diag_prop),
        phns = paste(phn_name, collapse = ", "),
        .groups = "drop"
      ) %>%
      arrange(match(quadrant, c("High-High", "High-Low or Low-High", "Low-Low")))
  }
  
  
  # Return results as a list
  return_list <- list(
    plot = quadrant_plot,
    phn_summary = phn_summary,
    quadrant_summary = quadrant_summary,
    variable_info = list(
      varname = varname,
      var_label = var_label,
      var_col = var_col
    ),
    filter_info = list(
      start_year = start_year,
      end_year = end_year,
      exposure_filter = exposure_filter,
      sex_filter = sex_filter,
      gender_filter = gender_filter,
      region_birth_filter = region_birth_filter,
      au_birth_filter = au_birth_filter,
      lang_home_filter = lang_home_filter,
      place_acq_filter = place_acq_filter,
      state_res_filter = state_res_filter,
      phn_res_filter = phn_res_filter,
      previ_diag_overseas = previ_diag_overseas
    )
  )
  
  # Add median values only for quadrant (non-composite) mode
  if (!composite_index) {
    return_list$median_values <- list(
      median_diagnoses = median_diagnoses,
      median_prop = median_prop
    )
  }
  
  # Add composite index info if used
  if (composite_index) {
    return_list$composite_index_info <- list(
      weight_proportion = w1,
      weight_normalized_count = w2,
      method = "Range-Based Weighting",
      index_min = index_min,
      index_max = index_max,
      color_range_data = color_range_data
    )
  }
  
  # 8. If split_period = TRUE, compute paired comparison of composite index (if applicable)
  if (split_period && composite_index) {
    # Recreate full PHN-level composite indices for both halves
    first_data <- full_filtered_data %>%
      filter(year_diag >= start_year & year_diag <= mid_year) %>%
      group_by(phn_name) %>%
      summarise(
        total_cases = n() / average,
        var_count = agg_fn(!!sym(var_col)) / average,
        var_prop = var_count / total_cases,
        .groups = "drop"
      ) %>%
      mutate(index_first = (w1 * var_prop) + (w2 * (var_count / max_total))) %>%
      select(phn_name, index_first)
    
    second_data <- full_filtered_data %>%
      filter(year_diag > mid_year & year_diag <= end_year) %>%
      group_by(phn_name) %>%
      summarise(
        total_cases = n() / average,
        var_count = agg_fn(!!sym(var_col)) / average,
        var_prop = var_count / total_cases,
        .groups = "drop"
      ) %>%
      mutate(index_second = (w1 * var_prop) + (w2 * (var_count / max_total))) %>%
      select(phn_name, index_second)
    
    # Join both periods
    phn_compare <- inner_join(first_data, second_data, by = "phn_name") %>%
      mutate(change = index_second - index_first)
    
    # Compute paired t-test and Wilcoxon
    if (nrow(phn_compare) > 2) {
      shapiro_p <- tryCatch(
        shapiro.test(phn_compare$change)$p.value,
        error = function(e) NA_real_
      )
      normality <- ifelse(!is.na(shapiro_p) && shapiro_p > 0.05, "normal", "non-normal")
      
      t_result <- tryCatch(
        t.test(phn_compare$index_first, phn_compare$index_second, paired = TRUE),
        error = function(e) NULL
      )
      w_result <- tryCatch(
        wilcox.test(phn_compare$index_first, phn_compare$index_second, paired = TRUE),
        error = function(e) NULL
      )
      mean_change <- mean(phn_compare$change, na.rm = TRUE)
      
      median_first  <- median(phn_compare$index_first, na.rm = TRUE)
      median_second <- median(phn_compare$index_second, na.rm = TRUE)
      
      diff_medians <- median_second - median_first
      median_of_change <- median(phn_compare$change, na.rm = TRUE)  
      w <- wilcox.test(phn_compare$index_second, phn_compare$index_first,
                       paired = TRUE, exact = FALSE, conf.int = TRUE)
      
      hl_change <- unname(w$estimate)                 # HL estimate of shift
      hl_ci <- w$conf.int
      relative_change_pct_hl <- 100 * hl_change / median_first
      p_ttest <- if (!is.null(t_result)) t_result$p.value else NA_real_
      p_wilcox <- if (!is.null(w_result)) w_result$p.value else NA_real_
      
      comparison_summary <- data.frame(
        n_phn = nrow(phn_compare),
        mean_change = mean_change,
        diff_medians = diff_medians,
        median_change = median_of_change,
        hl_change = hl_change,
        hl_ci_lower = hl_ci[1],
        hl_ci_upper = hl_ci[2],
        relative_change_pct_hl = relative_change_pct_hl,
        sd_change = sd(phn_compare$change, na.rm = TRUE),
        normality_p = shapiro_p,
        normality_result = normality,
        p_ttest = p_ttest,
        p_wilcox = p_wilcox
      )
      
      return_list$composite_index_comparison <- comparison_summary
    }
  }
  
  
  return(return_list)
}
