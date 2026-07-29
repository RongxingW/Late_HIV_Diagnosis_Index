# =============================================================================
# Demographics_CD4_stratification.R
# Purpose : create_cd4_stratified_table() — late diagnoses split into CD4 bands
#           (<50 / 50-199 / 200-349) across demographic subgroups. Denominator is
#           late diagnoses.
# Input   : data (hiv_data); start_year, end_year; include_state.
# Output  : long data.frame (Table S1).
# Depends : dplyr, tidyr.
# =============================================================================

#Description: This function creates a stratified table of late HIV diagnoses by CD4 count strata across various demographics.

create_cd4_stratified_table <- function(
    data,
    start_year,
    end_year,
    previ_diag_overseas = FALSE,
    include_state = FALSE
) {
  library(dplyr)
  library(tidyr)
  
  # Filter base data 
  filtered <- data %>%
    filter(
      !is.na(phn_res),
      !is.na(late_hiv_diag_flag),
      previ_diag_overseas == 0,
      year_diag %in% start_year:end_year
    )
  
  # Define CD4 stratum for all rows
  filtered <- filtered %>%
    mutate(
      cd4_stratum = case_when(
        cd4_count_diag >= 200 & cd4_count_diag < 350 ~ "CD4 200–349",
        cd4_count_diag >= 50 & cd4_count_diag < 200 ~ "CD4 50–199",
        cd4_count_diag < 50 ~ "CD4 <50",
        TRUE ~ NA_character_
      )
    )
  
  calc_cd4_stats <- function(subset, label) {
    if (nrow(subset) == 0) {
      return(data.frame(
        Demographic = label,
        Late_diagnoses_n = 0,
        CD4_200_349_n = 0, CD4_200_349_pct = NA,
        CD4_50_199_n = 0,  CD4_50_199_pct = NA,
        CD4_lt50_n = 0,    CD4_lt50_pct = NA
      ))
    }
    
    # Get late diagnoses with CD4 data
    late_subset <- subset %>%
      filter(late_hiv_diag_flag == TRUE & !is.na(cd4_stratum))
    
    total_late <- nrow(late_subset)
    
    # Count each stratum directly
    n_200_349 <- sum(late_subset$cd4_stratum == "CD4 200–349", na.rm = TRUE)
    n_50_199 <- sum(late_subset$cd4_stratum == "CD4 50–199", na.rm = TRUE)
    n_lt50 <- sum(late_subset$cd4_stratum == "CD4 <50", na.rm = TRUE)
    
    # Calculate percentages directly
    pct_200_349 <- if(total_late > 0) round(100 * n_200_349 / total_late, 1) else NA
    pct_50_199 <- if(total_late > 0) round(100 * n_50_199 / total_late, 1) else NA
    pct_lt50 <- if(total_late > 0) round(100 * n_lt50 / total_late, 1) else NA
    
    return(data.frame(
      Demographic = label,
      Late_diagnoses_n = total_late,
      CD4_200_349_n = n_200_349,
      CD4_200_349_pct = pct_200_349,
      CD4_50_199_n = n_50_199,
      CD4_50_199_pct = pct_50_199,
      CD4_lt50_n = n_lt50,
      CD4_lt50_pct = pct_lt50
    ))
  }
  
  
  # Generate subgroups
  results <- list()
  year_label <- paste0(start_year, "-", end_year)
  
  results[["All"]] <- calc_cd4_stats(filtered, "All")
  
  # Gender
  results[["Gender_header"]] <- data.frame(Demographic = "Gender", Late_diagnoses_n = NA)
  results[["Female"]] <- calc_cd4_stats(filtered %>% filter(sex == "Female"), "  Female")
  results[["Male"]]   <- calc_cd4_stats(filtered %>% filter(sex == "Male"), "  Male")
  results[["Other"]]  <- calc_cd4_stats(filtered %>% filter(!(sex %in% c("Male", "Female"))), "  Other")
  
  # Age
  results[["Age_header"]] <- data.frame(Demographic = "Age", Late_diagnoses_n = NA)
  results[["18_49"]] <- calc_cd4_stats(filtered %>% filter(age_hiv_notif >= 18 & age_hiv_notif <= 49), "  18–49")
  results[["50_plus"]] <- calc_cd4_stats(filtered %>% filter(age_hiv_notif >= 50), "  50+")
  
  # Birthplace
  results[["Birthplace_header"]] <- data.frame(Demographic = "Birthplace", Late_diagnoses_n = NA)
  results[["AUS"]] <- calc_cd4_stats(filtered %>% filter(au_birth == "Australia"), "  Australian-born")
  results[["OS"]]  <- calc_cd4_stats(filtered %>% filter(au_birth == "Overseas"), "  Overseas-born")
  
  # Exposure
  results[["Exposure_header"]] <- data.frame(Demographic = "Exposure", Late_diagnoses_n = NA)
  results[["MSM"]] <- calc_cd4_stats(filtered %>% filter(hiv_exposure_risk %in% c("MSM", "MSMIDU")), "  MSM")
  results[["Hetero"]] <- calc_cd4_stats(filtered %>% filter(hiv_exposure_risk == "Hetero"), "  Heterosexual")
  results[["Others"]] <- calc_cd4_stats(filtered %>% filter(!(hiv_exposure_risk %in% c("MSM", "MSMIDU", "Hetero"))), "  Others")
  
  # State (optional)
  if (include_state) {
    state_list <- unique(na.omit(filtered$state_res))
    results[["State_header"]] <- data.frame(Demographic = "State", Late_diagnoses_n = NA)
    for (st in state_list) {
      subset_st <- filtered %>% filter(state_res == st)
      results[[paste0("State_", st)]] <- calc_cd4_stats(subset_st, paste0("  ", st))
    }
  }
  
  # Combine all results 
  df <- bind_rows(results)
  df$Period <- year_label
  
  df <- df %>%
    select(
      Period, Demographic, Late_diagnoses_n,
      CD4_200_349_n, CD4_200_349_pct,
      CD4_50_199_n, CD4_50_199_pct,
      CD4_lt50_n, CD4_lt50_pct
    )
  
  return(df)
}
