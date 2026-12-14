#' @title Total Consumption under the source reduction function.
#' @param consum_bau Data frame output of consumption under the business as usual (BAU) scenario.
#' @param target_sr The target source reduction, as a proportion.
#' @param target_year_sr The target year for the source reduction to take full effect. 
#' @param interim_tar1 percent reduction goal for SB 54 interim target 1. 10% for SR and 30% for RR in CA SB54. 
#' @param interim_yr1 The year the first interim target should be met. 
#' @param interim_tar2 percent reduction goal for SB 54 interim target 2. 20% for SR and 40% for RR in CA SB54.
#' @param interim_yr2 The year the second interim target should be met. 
#' @param target_sector_sr The sector which will be the target of the source reduction policy.
#' @param baseline_year_sr The baseline year of consumption under business as usual. Used to pull consumption value for source reduction
#' @param implement_year_sr The year of implementation of the source reduction policy. Reduction multipliers will be used in the following year, and baseline consumption will be pulled from the year prior.
#' @param linear_model Allows SB54 to run comparisons between interim targets when TRUE. FALSE for all other uses. 
#' @description This function calculates the plastic consumption under source reduction in the build your own scenario (BYO). Uses linear scaling to forecast source reduction rates based on the target source reduction policy input, and multiplies by the baseline year's consumption under the business as usual scenario.
#' @return A data frame 'consum_sr" with columns for year, sector, and mega tones of plastic (mt_plastic_sr). Also contains an “all_sec” row each year with the total consumption across all sectors for that year.


calc_consum_sr <- function(consum_bau, 
                           target_sr, 
                           target_year_sr, 
                           target_sector_sr,
                           baseline_year_sr,
                           implement_year_sr,
                           linear_model,  # updated to include interim target inputs 
                           interim_tar1=NULL,
                           interim_yr1=NULL, 
                           interim_tar2=NULL,
                           interim_yr2=NULL) {
  
  # calculating the baseline sector value -----------------------------------
  
  baseline_sec_value <- consum_bau |> 
    filter(year == (baseline_year_sr), sector == target_sector_sr) |> 
    pull(mt_plastic_bau) 
  
  
  # per sector consumption  ------------------------------------------------
  
  ## interim targets for main analysis
  if(linear_model==FALSE){
    
    consum_sr <- consum_bau |> 
      filter(sector != "all_sec") |> 
      mutate(
        reduction_multiplier = case_when(
          # after target year is reached 
          year > target_year_sr ~ 1-target_sr,
          # between interim target yr 2 and target year
          year > interim_yr2 & year <= target_year_sr~ 1 - (interim_tar2 + ((target_sr- interim_tar2)/ (target_year_sr- interim_yr2)) * (year - interim_yr2)),
          # between interim target yr 1 and 2 
          year > interim_yr1 & year <= interim_yr2 ~ 1 - (interim_tar1 + ((interim_tar2 - interim_tar1)/(interim_yr2 - interim_yr1)) * (year - interim_yr1)),
          # between implementation year and interim target yr1
          year > implement_year_sr & year <= interim_yr1 ~ 1 - (interim_tar1/ (interim_yr1 - implement_year_sr)) * (year - implement_year_sr),
          # before implementation year 
          year <= implement_year_sr ~ 1
        )) |> 
      mutate(mt_plastic_scenario = ifelse(sector == target_sector_sr& year > implement_year_sr, baseline_sec_value * reduction_multiplier, mt_plastic_bau)) |> 
      dplyr::select(year, sector, mt_plastic_scenario)
  }
  
  ## basic linear model for sensitivity analysis
  if(linear_model==TRUE){
    
    consum_sr <- consum_bau |> 
      filter(sector != "all_sec") |> 
      mutate(reduction_multiplier = case_when (
        year > target_year_sr~ 1-target_sr,
        year > implement_year_sr & year <= target_year_sr~ (1 - target_sr* (year - implement_year_sr) / (target_year_sr- implement_year_sr)),
        year <= implement_year_sr ~ 1
      )) |>
      mutate(mt_plastic_sr = ifelse(sector == target_sector_sr& year > implement_year_sr, baseline_sec_value * reduction_multiplier, mt_plastic_bau)) |> 
      dplyr::select(year, sector, mt_plastic_sr)
    
  }
  
  # calculating yearly totals across all sectors ----------------------------
  all_sec <- consum_sr |>  #calculating the totals per year to later bind with full dataframe
    group_by(year) |> 
    summarize(
      sector = "all_sec",
      mt_plastic_sr = sum(mt_plastic_sr), # switch mt_plastic_scenario to mt_plastic_sr to match outputs
      .groups = "drop")
  
  combine_consum <- consum_sr |> 
    bind_rows(all_sec) |> 
    arrange(desc(year), sector == "all_sec", sector)
  
  return(combine_consum)
  
}