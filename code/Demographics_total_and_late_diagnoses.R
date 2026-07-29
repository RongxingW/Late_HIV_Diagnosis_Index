# =============================================================================
# Demographics_total_and_late_diagnoses.R
# Purpose : Table 1 helpers — demographics of notifications and late diagnoses
#           across periods, plus proportion tests between two chosen periods.
# Key fns : create_demographics_table(), calculate_pvalues_prop() [chi-sq, or
#           Fisher when any expected cell <5], save_formatted_table_as_csv().
# Input   : hiv_data; periods_list (list of list(start, end)).
# Output  : wide demographics table; formatted CSV with p-values + significance.
# Depends : dplyr, tidyr, purrr, stringr, tidyselect.
# =============================================================================
#Demographics functions for HIV notifications and late diagnoses (Table 1)

# Function to calculate demographics for HIV notifications and late diagnoses
count_demographics_flexible <- function(data, start_year, end_year, include_state = FALSE) {
  
  # Filter data for the specified year range
  filtered_data <- data %>%
    filter(
      !is.na(phn_res),
      !is.na(late_hiv_diag_flag),
      previ_diag_overseas == 0,
      year_diag %in% start_year:end_year
    )
  
  # Create year range label
  year_label <- paste0(start_year, "-", end_year)
  
  # Calculate overall statistics
  overall_stats <- filtered_data %>%
    reframe(
      demographic = "All",
      period = year_label,
      total_notifications = n(),
      late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
      late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
    )
  
  # Calculate gender statistics
  gender_stats <- filtered_data %>%
    filter(!is.na(sex)) %>%
    group_by(sex) %>%
    reframe(
      demographic = case_when(
        sex == "Female" ~ "  Female",
        sex == "Male" ~ "  Male",
        TRUE ~ "  Other"
      ),
      period = year_label,
      total_notifications = n(),
      late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
      late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
    ) %>%
    distinct()
  
  # Calculate age group statistics
  age_stats <- filtered_data %>%
    mutate(
      age_group = case_when(
        age_hiv_notif >= 18 & age_hiv_notif <= 49 ~ "18-49",
        age_hiv_notif >= 50 ~ "50 and above",
        TRUE ~ "Unknown"
      )
    ) %>%
    filter(age_group != "Unknown") %>%
    group_by(age_group) %>%
    reframe(
      demographic = paste0("  ", age_group),
      period = year_label,
      total_notifications = n(),
      late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
      late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
    ) %>%
    distinct()
  
  # Calculate birthplace statistics
  birthplace_stats <- filtered_data %>%
    mutate(
      birthplace = case_when(
        au_birth == "Australia" ~ "Australian-born",
        au_birth == "Overseas" ~ "Overseas-born",
        TRUE ~ "Unknown"
      )
    ) %>%
    filter(birthplace != "Unknown") %>%
    group_by(birthplace) %>%
    reframe(
      demographic = paste0("  ", birthplace),
      period = year_label,
      total_notifications = n(),
      late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
      late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
    ) %>%
    distinct()
  
  # Calculate exposure risk statistics
  exposure_stats <- filtered_data %>%
    filter(!is.na(hiv_exposure_risk)) %>%
    mutate(
      exposure = case_when(
        hiv_exposure_risk %in% c("MSM", "MSMIDU") ~ "MSM",
        hiv_exposure_risk == "Hetero" ~ "Heterosexual",
        TRUE ~ "Others"
      )
    ) %>%
    #filter(exposure %in% c("MSM", "Heterosexual")) %>%
    group_by(exposure) %>%
    reframe(
      demographic = paste0("  ", exposure),
      period = year_label,
      total_notifications = n(),
      late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
      late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
    ) %>%
    distinct()
  
  # Calculate state statistics if requested
  state_stats <- NULL
  if (include_state) {
    state_stats <- filtered_data %>%
      filter(!is.na(state_res)) %>%
      group_by(state_res) %>%
      reframe(
        demographic = paste0("  ", state_res),
        period = year_label,
        total_notifications = n(),
        late_diag_count = sum(late_hiv_diag_flag, na.rm = TRUE),
        late_diag_proportion = round(mean(late_hiv_diag_flag, na.rm = TRUE) * 100, 1)
      ) %>%
      arrange(state_res) %>%
      distinct()
  }
  
  # Create section headers
  gender_header <- data.frame(
    demographic = "Gender",
    period = year_label,
    total_notifications = NA,
    late_diag_count = NA,
    late_diag_proportion = NA
  )
  
  age_header <- data.frame(
    demographic = "Age",
    period = year_label,
    total_notifications = NA,
    late_diag_count = NA,
    late_diag_proportion = NA
  )
  
  birthplace_header <- data.frame(
    demographic = "Birthplace",
    period = year_label,
    total_notifications = NA,
    late_diag_count = NA,
    late_diag_proportion = NA
  )
  
  exposure_header <- data.frame(
    demographic = "Exposure",
    period = year_label,
    total_notifications = NA,
    late_diag_count = NA,
    late_diag_proportion = NA
  )
  
  # Combine all statistics
  if (include_state) {
    state_header <- data.frame(
      demographic = "State",
      period = year_label,
      total_notifications = NA,
      late_diag_count = NA,
      late_diag_proportion = NA
    )
    
    result <- bind_rows(
      overall_stats,
      gender_header,
      gender_stats,
      age_header,
      age_stats,
      birthplace_header,
      birthplace_stats,
      exposure_header,
      exposure_stats,
      state_header,
      state_stats
    )
  } else {
    result <- bind_rows(
      overall_stats,
      gender_header,
      gender_stats,
      age_header,
      age_stats,
      birthplace_header,
      birthplace_stats,
      exposure_header,
      exposure_stats
    )
  }
  
  return(result)
}

# Function to create formatted table for multiple periods
create_demographics_table <- function(data, periods_list, include_state = FALSE) {
  
  # Calculate demographics for each period
  all_periods <- map_dfr(periods_list, function(period) {
    count_demographics_flexible(data, period$start, period$end, include_state)
  })
  
  # Check for duplicates and remove them
  all_periods <- all_periods %>%
    distinct(demographic, period, .keep_all = TRUE)
  
  # Pivot to wide format for table display
  wide_table <- all_periods %>%
    select(demographic, period, total_notifications, late_diag_count, late_diag_proportion) %>%
    pivot_wider(
      names_from = period,
      values_from = c(total_notifications, late_diag_count, late_diag_proportion),
      names_sep = "_",
      values_fn = first
    )
  
  return(wide_table)
}

# Function to save formatted table to a specific folder
save_formatted_table_as_csv <- function(wide_table, periods_list, resultsFolder,
                                        filename = "formatted_demographics.csv",
                                        p_period1 = NULL, p_period2 = NULL) {
  
  # Create the full file path
  # Create the full file path and avoid overwriting existing files
  full_path <- file.path(resultsFolder, filename)
  if (file.exists(full_path)) {
    base_name <- tools::file_path_sans_ext(filename)
    ext <- tools::file_ext(filename)
    i <- 1
    repeat {
      new_filename <- paste0(base_name, "_v", i, ifelse(ext != "", paste0(".", ext), ""))
      new_path <- file.path(resultsFolder, new_filename)
      if (!file.exists(new_path)) {
        full_path <- new_path
        break
      }
      i <- i + 1
    }
    message("⚠️ File already exists — saving as ", basename(full_path))
  }
  
  
  # Extract period labels from the table
  all_cols <- names(wide_table)
  period_cols <- all_cols[all_cols != "demographic"]
  periods <- unique(stringr::str_extract(period_cols, "[0-9-]+$"))
  periods <- periods[!is.na(periods)]
  periods <- sort(periods)
  
  # Add p-value column comparing the two periods the caller specified.
  # Fall back to the last two (sorted) periods only if none were given.
  if (is.null(p_period1) || is.null(p_period2)) {
    if (length(periods) >= 2) {
      last_two <- tail(periods, 2)
      p_period1 <- last_two[1]
      p_period2 <- last_two[2]
      message("No p_period1/p_period2 given — defaulting to last two periods: ",
              p_period1, " vs ", p_period2)
    }
  }
  
  if (!is.null(p_period1) && !is.null(p_period2)) {
    pvalues_table <- calculate_pvalues_prop(wide_table, p_period1, p_period2)
    wide_table <- wide_table %>%
      left_join(pvalues_table, by = "demographic") %>%
      mutate(
        p_value = round(p_value, 4),
        sig = case_when(
          p_value < 0.001 ~ "***",
          p_value < 0.01  ~ "**",
          p_value < 0.05  ~ "*",
          TRUE ~ ""
        )
      )
  }
  
  # Build header rows
  header_row1 <- c("Demographic")
  header_row2 <- c("")
  
  for (period in periods) {
    header_row1 <- c(header_row1, period, "", "")
    header_row2 <- c(header_row2, "Total Notifications", "Late Diagnoses", "Late Diag %")
  }
  header_row1 <- c(header_row1, "P-value", "")
  header_row2 <- c(header_row2, "", "Signif.")
  
  # Assemble data rows
  data_rows <- wide_table %>%
    select(demographic,
           tidyselect::matches("^total_notifications_"),
           tidyselect::matches("^late_diag_count_"),
           tidyselect::matches("^late_diag_proportion_"),
           p_value, sig)
  
  # Rename columns nicely for readability
  col_names <- c("Demographic")
  for (period in periods) {
    col_names <- c(col_names,
                   paste0("Total_", period),
                   paste0("Late_", period),
                   paste0("Percent_", period))
  }
  col_names <- c(col_names, "P_value", "Sig")
  names(data_rows) <- col_names
  
  # Write file
  con <- file(full_path, "w")
  writeLines(paste(header_row1, collapse = ","), con)
  writeLines(paste(header_row2, collapse = ","), con)
  write.table(data_rows, con, sep = ",", row.names = FALSE, col.names = FALSE, na = "")
  close(con)
  
  cat("✅ Table with p-values saved to", full_path, "\n")
}

# function to calculate p-values for proportion differences between two periods
calculate_pvalues_prop <- function(wide_table, period1, period2) {
  results <- wide_table %>%
    rowwise() %>%
    mutate(
      p_value = {
        # Extract counts
        late1 <- get(paste0("late_diag_count_", period1))
        total1 <- get(paste0("total_notifications_", period1))
        late2 <- get(paste0("late_diag_count_", period2))
        total2 <- get(paste0("total_notifications_", period2))
        
        if (any(is.na(c(late1, total1, late2, total2))) ||
            total1 == 0 || total2 == 0) {
          NA_real_
        } else {
          mat <- matrix(
            c(late1, total1 - late1,
              late2, total2 - late2),
            nrow = 2, byrow = TRUE
          )
          # Check expected counts
          expected <- chisq.test(mat, correct = FALSE)$expected
          if (any(expected < 5)) {
            fisher.test(mat)$p.value
          } else {
            suppressWarnings(chisq.test(mat, correct = FALSE)$p.value)
          }
        }
      }
    ) %>%
    ungroup() %>%
    select(demographic, p_value)
  
  return(results)
}