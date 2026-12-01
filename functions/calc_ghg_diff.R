#' @title calculating GHG differences / avoided GHG from scenario
#' @param avoid_prod avoided production, df output from calc_avoid_prod
#' @param emission_factors static dataframe of emission factors
#' @param target_sector the target sector
#' @description calculates the greenhouse gasses avoided from a policy intervention. based on new MFA publication repo code from Sara.

# note: In the MFA publication repo, this function is named "calc_ghg", however here, it is named calc_ghg_diff to avoid duplicating the current calc_ghg function, which produces a total emissions, rather than a difference from BAU.

calc_ghg_diff <- function(avoid_prod,
                     emission_factors,
                     target_sector){
  
  # part 1: emission factors for each type of avoided production -----------------------------------
  both_vprod_conv <- emission_factors |> 
    filter(type == 'both' & sector == target_sector) |> 
    pull(emission_factor)
  
  v_prod_ef <- emission_factors |> 
    filter(type == 'virgin' & sector == target_sector) |> 
    pull(emission_factor) 
  
  landfill_ef <- emission_factors |> 
    filter(sector == 'landfill') |> 
    pull(emission_factor)
  
  recyc_ef <- emission_factors |> 
    filter(sector == 'recycling') |> 
    pull(emission_factor)
  
  oos_ef <- v_prod_ef + landfill_ef - recyc_ef
  is_ef <- v_prod_ef - recyc_ef
  
  # build on df of the efs for each lever 
  efs <- data.frame(lever = c('sr', 'pcr_is', 'pcr_oos', 'rr', 'rr and pcr', 'sr prim prod', 'landfill', 'recycling'),
                    emission_factor = c(both_vprod_conv, is_ef, oos_ef, rep(v_prod_ef, 3), landfill_ef, recyc_ef))
  
  # part 2: calculating a total ghg ------------------------
  ghg <- avoid_prod |> 
    left_join(efs, by = "lever") |> 
    mutate(mt_co2e = mt_avoid_prod * emission_factor) |> 
    dplyr::select(sector, lever, mt_co2e)   # app: no year column, already aggregated
  
  # app: total ghg change (positive = emissions reduced), matches the get_arrow_icon() convention
  total_ghg_diff <- ghg |> 
    summarize(total_ghg_diff = -sum(mt_co2e, na.rm = TRUE)) |> 
    pull(total_ghg_diff)
  
  return(list(
    by_lever = ghg,
    total_ghg_diff = total_ghg_diff
  ))
  
}