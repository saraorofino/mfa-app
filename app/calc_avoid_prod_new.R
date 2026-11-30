


calc_avoid_prod_temp <- function(consum_bau, consum_scenario, eol_bau, eol_scenario, secondary_impacts,
                            r_yield = 0.7, displacement_rate = 0.8, displacement_pcr = 1,
                            implement_year, end_year = 2050){
  
  #RR, and RC use consum_bau DF with column name "mt_plastic_bau", renaming to "mt_plastic_sr" to be compatible below
  
  if ("mt_plastic_bau" %in% names(consum_scenario)) {
    consum_scenario <- consum_scenario |> 
      rename(mt_plastic_sr = mt_plastic_bau)
  }
  
  # source reduction impact (direct)
  
  delta_sr <- consum_bau |> 
    left_join(consum_scenario, by = c("year", "sector")) |>
    mutate(mt_avoid_prod = -(mt_plastic_bau - mt_plastic_sr),   # app: mt_plastic_sr instead of mt_plastic_scenario
           lever = "sr") |>
    filter(sector == "all_sec") |> 
    dplyr::select(sector, year, lever, mt_avoid_prod)
  
  # recycled content impact
  
  delta_pcr <- secondary_impacts |> 
    mutate(mt_avoid_prod = -mt_diff_pcr_only * r_yield * displacement_pcr,
           lever = "pcr_is") |> 
    dplyr::select(sector, year, lever, mt_avoid_prod) |> 
    bind_rows(secondary_impacts |> 
                mutate(mt_avoid_prod = -mt_avoid_prod_oos,
                       lever = "pcr_oos") |> 
                dplyr::select(sector, year, lever, mt_avoid_prod))
  
  
  
  
  
}