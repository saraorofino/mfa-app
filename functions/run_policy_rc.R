#' @title Recycled Content Policy Analysis 
#' @description
#' Pulls in reactive settings from Shiny users to run the model under stand alone policy of a recycled content target. 
#' @return Returns a list of data frames and summary outputs for consumption, greenhouse gases and disposal outcomes cumulatively from implementation year. 



run_policy_rc <- function(params, bau_results, incineration, consum_bau, bau_rr_sect, lifetimes, emission_factors) {
  # pull in reactive inputs names will likely need to change 
  target_rc          <- params$target_rc
  implement_year_rc  <- params$implement_year_rc
  target_year_rc     <- params$target_year_rc
  target_sector_rc   <- params$target_sector_rc
  
  # Consumption -------------------------------------------------------------
  # Consumption is not affected by recycled content rate
  consum_rc <- consum_bau
  
  # Avoided Primary Production ----------------------------------------------
  rc_perc <- calc_rc_perc(
    consum_rc,
    target_rc,
    target_year_rc,
    implement_year_rc,
    target_sector_rc,
    baseline_rc = 0
  ) # how much recycled content is produced

   
  
  # Waste Generation  -------------------------------------------------------
  # Waste generation is not affected by recycling rate
  wastegen_rc <- calc_wastegen(lifetimes, consum_rc)
  
  # Waste Management  ------------------------------------------------------------
  pcr_flows_rc <- calc_pcr_flows(consum_scenario = consum_rc,
                                 rc_perc = rc_perc,
                                 r_yield = 0.7,
                                 is_scrap_consum = 0.5)
  
  eol_rc <- calc_eol_policy(target_year = target_year_rc, 
                            implement_year = implement_year_rc,  
                            target_rr = 0,  #will use BAU's recycling rate
                            wastegen = wastegen_rc, 
                            bau_eol = bau_results$eol_bau, 
                            pcr_flows = pcr_flows_rc,
                            incineration = incineration, 
                            r_yield = 0.7, 
                            target_sect = target_sector_rc,
                            linear_model = TRUE) 
  

  # Avoided Primary Production ---------------------------------------------- 
  secondary_impacts_rc <- calc_secondary_impacts(pcr_flows = pcr_flows_rc,
                                                 eol_bau = bau_results$eol_bau,
                                                 eol_scenario = eol_rc,
                                                 r_yield = 0.7,
                                                 displacement_pcr = 1,
                                                 is_scrap_consum = 0.5)
  
  avoid_prod_rc <- calc_avoid_prod(consum_bau = consum_bau,
                                   consum_scenario = consum_rc,
                                   eol_bau = bau_results$eol_bau,
                                   eol_scenario = eol_rc,
                                   secondary_impacts = secondary_impacts_rc,
                                   r_yield = 0.7,
                                   displacement_rate = 0.8,
                                   displacement_pcr = 1,
                                   implement_year = implement_year_rc)
  
  
  # Greenhouse Gas Emissions ------------------------------------------------
  # total emitted (Emitted summary box)
  ghg_rc <- calc_ghg(consum_rc, emission_factors, eol_rc, target_sector_rc, implement_year_rc) 
  
  # change compared to BAU                                                     
  ghg_diff_rc <- calc_ghg_diff(avoid_prod = avoid_prod_rc$by_lever,
                               emission_factors = emission_factors,
                               target_sector = target_sector_rc)
  
  # Summary Outputs List ---------------------------------------------------------
  # Plastic Consumption 
  consum_rc_summary <- consum_rc |> 
    filter(sector == 'all_sec') |>
    filter(year >= implement_year_rc) # Totals only for implement year on 
  
 
  
  total_consumption_rc <-  sum(consum_rc_summary$mt_plastic_bau)
  
  # Avoided Primary Production                                               
  total_avoid_prod_rc <- avoid_prod_rc$total_avoid_prod
  
  # Total avoided GHG compared to BAU                                          
  total_ghg_diff_rc <- ghg_diff_rc$total_ghg_diff
  
  # total ghg
  total_ghg_rc <- ghg_rc$ghg_total
    
  return(
    list(
      # values for policy comparison
      total_consumption_rc = total_consumption_rc,
      total_avoid_prod_rc  = total_avoid_prod_rc,
      total_ghg_diff_rc = total_ghg_diff_rc, # compared to BAU
      total_ghg_rc = total_ghg_rc,
      # data frames for graphing later
      consum_rc_data = consum_rc,
      wastegen_rc_data = wastegen_rc,
      eol_rc_data = eol_rc,
      avoid_prod_rc_data = avoid_prod_rc$by_lever,   # NEW
      ghg_rc_data = ghg_rc,
      ghg_diff_rc = ghg_diff_rc
    )
  )
  
}

