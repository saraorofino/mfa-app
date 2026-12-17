#' @title SB 54 Policy Analysis
#' @description
#' Pulls in reactive settings from Shiny users to run the model under CA SB54 targets.
#' @return Returns a list of data frames and summary outputs for consumption, greenhouse gases and disposal outcomes cumulatively from implementation year.




run_policy_sb54 <- function(params, bau_results, incineration, consum_bau, bau_rr_sect, lifetimes, emission_factors){
  
  sr_yr1 <- 2027 + delay   # source reduction
  sr_yr2 <- 2030 + delay
  rr_yr1 <- 2028 + delay   # recycling rate
  rr_yr2 <- 2030 + delay
  target_sr   <- 0.25
  target_rr <- 0.65
  implement_year <- 2026 # expected implement year hard coded. Model has 1 year lag between implement and impact 
  input_target_year   <- params$target_year #assuming same target year 
  expected_target_year <- 2032
  baseline_year_sr  <- 2023
  target_sector <- 'pack' #assuming all have same target sector
  
  
# run the page with target year 2032
  target_year <- ifelse(is.null(input_target_year), expected_target_year, input_target_year)

# delay 
  delay <- target_year - expected_target_year #this should work out to zero for the initial run that way you don't need if statements for the interim years below, they should always be correct 
  
  # add this delay amount to the interim targets
  interim_yr1 <- 2027+ delay 
  interim_yr2 <- 2030 + delay
  
# Consumption -------------------------------------------------------------

 # consum_sb54 <- calc_consum_sr( 
    #consum_bau,
   # target_year,
   # target_sr,
  #  target_sector,
  #  baseline_year_sr,
  #  implement_year
#  )
  
  consum_sb54  <- calc_consum_sr( # new inputs updated here to reflect function changes in calc_consum_sr
  consum_bau = consum_bau, 
  target_sr = target_sr, 
  target_year_sr = target_year, 
  target_sector_sr = target_sector,
  baseline_year_sr = baseline_year_sr,
  implement_year_sr = implement_year,
  linear_model = FALSE,  # updated to include interim target inputs 
  interim_tar1= 0.1,
  interim_yr1= 2027, 
  interim_tar2=0.2,
  interim_yr2= 2030)
  
  

  
# Waste Generation  -------------------------------------------------------
  wastegen_sb54 <- calc_wastegen(lifetimes, consum_sb54)

# Waste Management --------------------------------------------------------

  pcr_flows_sb54 <- calc_pcr_flows(consum_scenario = consum_sb54,
                                   rc_perc = NULL,           # no recycled content target
                                   r_yield = 0.7,
                                   is_scrap_consum = 0.5)
  
  eol_sb54 <- calc_eol_policy(target_year = target_year, 
                              implement_year = implement_year,  
                              target_rr = target_rr,  
                              wastegen = wastegen_sb54, 
                              bau_eol = bau_results$eol_bau, 
                              pcr_flows = pcr_flows_sb54,
                              incineration = incineration, 
                              r_yield = 0.7, 
                              target_sect = target_sector,
                              interim_tar1= 0.3,
                              interim_yr1= 2028, 
                              interim_tar2=0.4,
                              interim_yr2= 2030,
                              linear_model = FALSE)
  

  # Avoided Primary Production ----------------------------------------------  
  secondary_impacts_sb54 <- calc_secondary_impacts(pcr_flows = pcr_flows_sb54,
                                                   eol_bau = bau_results$eol_bau,
                                                   eol_scenario = eol_sb54,
                                                   r_yield = 0.7,
                                                   displacement_pcr = 1,
                                                   is_scrap_consum = 0.5)
  
  avoid_prod_sb54 <- calc_avoid_prod(consum_bau = consum_bau,
                                     consum_scenario = consum_sb54,
                                     eol_bau = bau_results$eol_bau,
                                     eol_scenario = eol_sb54,
                                     secondary_impacts = secondary_impacts_sb54,
                                     r_yield = 0.7,
                                     displacement_rate = 0.8,
                                     displacement_pcr = 1,
                                     implement_year = implement_year)
  
  
# ghg ---------------------------------------------------------------------

  # total emitted
  ghg_sb54 <- calc_ghg(consum_sb54,
                       emission_factors,
                       eol_sb54,
                       target_sector,
                       implement_year)
  
  # change compared to BAU                                                    
  ghg_diff_sb54 <- calc_ghg_diff(avoid_prod = avoid_prod_sb54$by_lever,
                                 emission_factors = emission_factors,
                                 target_sector = target_sector)

# Summary Output List ---------------------------------------------------------------

  # consumption 
  consum_sb54_summary <- consum_sb54 |>
    filter(sector == 'all_sec') |>
    filter(year > implement_year) 
  
  total_consumption_sb54 <-  sum(consum_sb54_summary$mt_plastic_sr)
  
  #avoided primary production                                                 # CHANGED
  total_avoid_prod_sb54 <- avoid_prod_sb54$total_avoid_prod
  
  # Avoided GHG Compared to BAU                                                # CHANGED
  total_ghg_diff_sb54 <- ghg_diff_sb54$total_ghg_diff
  
  #returning list of outputs
  return(
    list(
      # values for policy comparison table
      total_consumption_sb54 = total_consumption_sb54,
      total_avoid_prod_sb54  = total_avoid_prod_sb54,
      total_ghg_diff_sb54 = total_ghg_diff_sb54, # Avoided Compared to BAU 
      # data frames for graphing later
      consum_sb54_data = consum_sb54,
      eol_sb54_data = eol_sb54,
      avoid_prod_sb54_data = avoid_prod_sb54$by_lever,   # NEW
      ghg_sb54_data = ghg_sb54,
      ghg_diff_sb54 = ghg_diff_sb54
    )
  )
  
  
}
