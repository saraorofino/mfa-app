#' @title Calculating Post Consumer Recycled Content
#' @param consum_scenario the consumption from the scenario, dataframe output from calc_consum_sr
#' @param rc_perc the recycled content rate, dataframe output from calc_rc_perc
#' @param r_yield recycling yield, hard coded default at 0.7
#' @param is_scrap_consum in-state scrap consumption, hardcoded at 0.5

calc_pcr_flows <- function(consum_scenario, rc_perc = NULL, r_yield = 0.7, is_scrap_consum = 0.5){
  
  # renaming columns for consistency across app
  if ("mt_plastic_bau" %in% names(consum_scenario)) {
    consum_scenario <- consum_scenario |> rename(mt_plastic_sr = mt_plastic_bau)
  }
  
  flows <- consum_scenario |> 
    filter(sector != "all_sec")
  
  # no pcr target -> rc_rate of 0 so everything downstream is 0
  if (is.null(rc_perc)) {
    flows <- flows |> mutate(rc_rate = 0)
  } else {
    flows <- flows |> 
      left_join(rc_perc |> dplyr::select(year, sector, rc_rate), by = c("year", "sector"))
  }
  
  flows |> 
    mutate(rc_rate = coalesce(rc_rate, 0),
           mt_plastic_secondary = mt_plastic_sr * rc_rate,
           mt_plastic_scrap = mt_plastic_secondary / r_yield,
           mt_plastic_scenario = mt_plastic_sr,
           mt_plastic_virgin = mt_plastic_sr - mt_plastic_secondary,
           mt_collected_pcr_is = mt_plastic_scrap * is_scrap_consum) |> 
    dplyr::select(year, sector, mt_plastic_scenario, mt_plastic_virgin, mt_collected_pcr_is)
}
