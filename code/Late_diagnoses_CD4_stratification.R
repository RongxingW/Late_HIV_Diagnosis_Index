# =============================================================================
# Late_diagnoses_CD4_stratification.R
# Purpose : generate_hiv_summary_stats() — late / advanced / CD4<50 counts and
#           ratios, overall and per-PHN, for all populations and subgroups.
# Input   : hiv_data (needs late_hiv_diag_flag, advanced_hiv_diag_flag,
#           cd4_50_hiv_diag_flag, phn_name, year_diag, previ_diag_overseas).
# Output  : list(summary_table, summary_table_by_phn [PHN names as row names],
#           metadata). The by-PHN table feeds the CD4 stacked-bar figure.
# Depends : dplyr.
# =============================================================================

#### Function to generate HIV diagnosis summary statistics for all populations ####
generate_hiv_summary_stats <- function(
    hiv_data,
    start_year = NULL,
    end_year = NULL,
    previ_diag_overseas = FALSE,  # Default to exclude previously diagnosed overseas
    include_totals = TRUE         # Whether to include overall totals
) {
  library(dplyr)
  
  # Helper function to calculate statistics for a given filtered dataset
  calculate_stats <- function(data, population_name) {
    # Filter for required variables
    filtered_data <- data %>% 
      filter(!is.na(late_hiv_diag_flag), !is.na(advanced_hiv_diag_flag), !is.na(cd4_50_hiv_diag_flag))
    
    if (nrow(filtered_data) == 0) {
      return(data.frame(
        Population = population_name,
        Late_Diagnoses = 0,
        Advanced_Diagnoses = 0,
        Advanced_Late_Ratio = NA,
        CD4_50_Diagnoses = 0,
        CD4_50_Late_Ratio = NA
      ))
    }
    
    # Calculate summary statistics
    late_count <- sum(filtered_data$late_hiv_diag_flag, na.rm = TRUE)
    advanced_count <- sum(filtered_data$advanced_hiv_diag_flag, na.rm = TRUE)
    cd4_50_count <- sum(filtered_data$cd4_50_hiv_diag_flag, na.rm = TRUE)
    
    # Calculate ratios (handle division by zero)
    advanced_late_ratio <- if(late_count > 0) round(advanced_count / late_count, 3) else NA
    cd4_50_late_ratio <- if(late_count > 0) round(cd4_50_count / late_count, 3) else NA
    
    return(data.frame(
      Population = population_name,
      Late_Diagnoses = late_count,
      Advanced_Diagnoses = advanced_count,
      Advanced_Late_Ratio = advanced_late_ratio,
      CD4_50_Diagnoses = cd4_50_count,
      CD4_50_Late_Ratio = cd4_50_late_ratio
    ))
  }
  
  # Base filtering
  filtered_data <- hiv_data %>%
    filter(!is.na(phn_res)) # Ensure PHN is not NA
  
  # Apply year filters
  if (!is.null(start_year)) filtered_data <- filtered_data %>% filter(year_diag >= start_year)
  if (!is.null(end_year)) filtered_data <- filtered_data %>% filter(year_diag <= end_year)
  
  # Apply filter for previously diagnosed overseas
  if (!is.null(previ_diag_overseas)) {
    if (previ_diag_overseas == TRUE) {
      filtered_data <- filtered_data %>%
        filter(previ_diag_overseas == 1)
    } else if (previ_diag_overseas == FALSE) {
      filtered_data <- filtered_data %>%
        filter(previ_diag_overseas == 0)
    }
  }
  
  # Initialize results list
  results_list <- list()
  
  # 1. Total population (if requested)
  if (include_totals) {
    results_list[["Total"]] <- calculate_stats(filtered_data, "Total")
  }
  
  # 2. MSM (including MSMIDU)
  msm_data <- filtered_data %>% filter(hiv_exposure_risk %in% c("MSM", "MSMIDU"))
  results_list[["MSM"]] <- calculate_stats(msm_data, "MSM")
  
  # 3. Heterosexual
  hetero_data <- filtered_data %>% filter(hiv_exposure_risk == "Hetero")
  results_list[["Heterosexual"]] <- calculate_stats(hetero_data, "Heterosexual")
  
  # 4. Female
  female_data <- filtered_data %>% filter(sex == "Female")
  results_list[["Female"]] <- calculate_stats(female_data, "Female")
  
  # 5. Male (Heterosexual)
  male_hetero_data <- filtered_data %>% filter(sex == "Male", hiv_exposure_risk == "Hetero")
  results_list[["Male_Heterosexual"]] <- calculate_stats(male_hetero_data, "Male (Heterosexual)")
  
  # 6. Australian born
  aus_born_data <- filtered_data %>% filter(au_birth == "Australia")
  results_list[["Australian_Born"]] <- calculate_stats(aus_born_data, "Australian Born")
  
  # 7. Overseas born
  overseas_born_data <- filtered_data %>% filter(au_birth == "Overseas")
  results_list[["Overseas_Born"]] <- calculate_stats(overseas_born_data, "Overseas Born")
  
  # 8. Younger age (18-49)
  younger_data <- filtered_data %>% filter(!is.na(age_hiv_notif), age_hiv_notif %in% c(18:49))
  results_list[["Younger_Age"]] <- calculate_stats(younger_data, "Younger Age (18-49)")
  
  # 9. Older age (50+)
  older_data <- filtered_data %>% filter(!is.na(age_hiv_notif), age_hiv_notif %in% c(50:100))
  results_list[["Older_Age"]] <- calculate_stats(older_data, "Older Age (50+)")
  
  # Combine all results into a single dataframe
  combined_results <- do.call(rbind, results_list)
  rownames(combined_results) <- NULL
  
  # Add metadata about the analysis
  metadata <- list(
    start_year = start_year,
    end_year = end_year,
    previ_diag_overseas = previ_diag_overseas,
    total_records_analyzed = nrow(filtered_data),
    analysis_date = Sys.Date()
  )
  
  # Generate PHN-level summary table
  phn_summary_list <- list()
  
  # Helper function to calculate PHN statistics for a given filtered dataset and population name
  calculate_phn_stats <- function(data, pop_name) {
    if (nrow(data) == 0) {
      return(data.frame())
    }
    
    # Filter for required variables
    filtered_data <- data %>% 
      filter(!is.na(late_hiv_diag_flag), !is.na(advanced_hiv_diag_flag), !is.na(cd4_50_hiv_diag_flag))
    
    if (nrow(filtered_data) == 0) {
      return(data.frame())
    }
    
    # Calculate PHN-level statistics
    phn_stats <- filtered_data %>%
      group_by(phn_name) %>%
      summarize(
        late_count = sum(late_hiv_diag_flag, na.rm = TRUE),
        advanced_count = sum(advanced_hiv_diag_flag, na.rm = TRUE),
        cd4_50_count = sum(cd4_50_hiv_diag_flag, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        advanced_late_ratio = ifelse(late_count > 0, round(advanced_count / late_count, 3), NA),
        cd4_50_late_ratio = ifelse(late_count > 0, round(cd4_50_count / late_count, 3), NA)
      ) %>%
      # Only include PHNs with at least 1 late diagnosis
      filter(late_count > 0)
    
    # Add population identifier and rename columns
    if (nrow(phn_stats) > 0) {
      colnames(phn_stats) <- c(
        "phn_name",
        paste0("Late_", pop_name),
        paste0("Advanced_", pop_name), 
        paste0("CD4_50_", pop_name),
        paste0("Adv_Late_Ratio_", pop_name),
        paste0("CD4_50_Late_Ratio_", pop_name)
      )
      return(phn_stats)
    } else {
      return(data.frame())
    }
  }
  
  # Calculate PHN stats for each population
  if (include_totals) {
    phn_total <- calculate_phn_stats(filtered_data, "Total")
    if (nrow(phn_total) > 0) phn_summary_list[["Total"]] <- phn_total
  }
  
  # MSM
  msm_data <- filtered_data %>% filter(hiv_exposure_risk %in% c("MSM", "MSMIDU"))
  phn_msm <- calculate_phn_stats(msm_data, "MSM")
  if (nrow(phn_msm) > 0) phn_summary_list[["MSM"]] <- phn_msm
  
  # Heterosexual
  hetero_data <- filtered_data %>% filter(hiv_exposure_risk == "Hetero")
  phn_hetero <- calculate_phn_stats(hetero_data, "Heterosexual")
  if (nrow(phn_hetero) > 0) phn_summary_list[["Heterosexual"]] <- phn_hetero
  
  # Female
  female_data <- filtered_data %>% filter(sex == "Female")
  phn_female <- calculate_phn_stats(female_data, "Female")
  if (nrow(phn_female) > 0) phn_summary_list[["Female"]] <- phn_female
  
  # Male (Heterosexual)
  male_hetero_data <- filtered_data %>% filter(sex == "Male", hiv_exposure_risk == "Hetero")
  phn_male_hetero <- calculate_phn_stats(male_hetero_data, "Male_Hetero")
  if (nrow(phn_male_hetero) > 0) phn_summary_list[["Male_Hetero"]] <- phn_male_hetero
  
  # Australian born
  aus_born_data <- filtered_data %>% filter(au_birth == "Australia")
  phn_aus_born <- calculate_phn_stats(aus_born_data, "Australian_Born")
  if (nrow(phn_aus_born) > 0) phn_summary_list[["Australian_Born"]] <- phn_aus_born
  
  # Overseas born
  overseas_born_data <- filtered_data %>% filter(au_birth == "Overseas")
  phn_overseas_born <- calculate_phn_stats(overseas_born_data, "Overseas_Born")
  if (nrow(phn_overseas_born) > 0) phn_summary_list[["Overseas_Born"]] <- phn_overseas_born
  
  # Younger age (18-49)
  younger_data <- filtered_data %>% filter(!is.na(age_hiv_notif), age_hiv_notif %in% c(18:49))
  phn_younger <- calculate_phn_stats(younger_data, "Younger_18_49")
  if (nrow(phn_younger) > 0) phn_summary_list[["Younger_18_49"]] <- phn_younger
  
  # Older age (50+)
  older_data <- filtered_data %>% filter(!is.na(age_hiv_notif), age_hiv_notif %in% c(50:100))
  phn_older <- calculate_phn_stats(older_data, "Older_50_plus")
  if (nrow(phn_older) > 0) phn_summary_list[["Older_50_plus"]] <- phn_older
  
  # Merge all PHN summaries by phn_name
  if (length(phn_summary_list) > 0) {
    # Start with the first dataframe
    phn_combined <- phn_summary_list[[1]]
    
    # Merge with subsequent dataframes
    if (length(phn_summary_list) > 1) {
      for (i in 2:length(phn_summary_list)) {
        phn_combined <- merge(phn_combined, phn_summary_list[[i]], by = "phn_name", all = TRUE)
      }
    }
    
    # Replace NA values with 0 for counts and ratios where appropriate
    phn_combined[is.na(phn_combined)] <- 0
    
    # Set phn_name as row names and remove the phn_name column
    rownames(phn_combined) <- phn_combined$phn_name
    phn_combined <- phn_combined[, !names(phn_combined) %in% "phn_name"]
    
  } else {
    phn_combined <- data.frame()
  }
  
  # Return both results and metadata
  return(list(
    summary_table = combined_results,
    summary_table_by_phn = phn_combined,
    metadata = metadata
  ))
}