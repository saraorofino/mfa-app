#' @title Avoided production (updated)
#' @param consum_bau the consumption under business as usual
#' @param consum_scenario the consumption under the scenario, dataframe output from calc_consum_sr
#' @param eol_bau the end of life management from business as usual, dataframe output from calc_eol_bau
#' @param eol_scenario the end of life management under the scenario, dataframe output from calc_eol_policy
#' @param sencondary_impacts the secondary plastic effects, dataframe output from calc_secondary_impacts
#' @param r_yield recycling yield, hard coded default at 0.7
#' @param displacement_rate the rate of displacement, hard coded default at 0.8
#' @param displacement_pcr the rate of displacement from post consumer recycled materials, hard coded at 1
#' @param implement_year the year of implementation
#' @param end_year the year of ending


calc_avoid_prod <- function(consum_bau, consum_scenario, eol_bau, eol_scenario, secondary_impacts,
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
  
  
  #recycling rate
  
  delta_rr <- secondary_impacts |> 
    mutate(mt_avoid_prod = -mt_diff_rr_only * r_yield * displacement_rate,
           lever = "rr") |> 
    dplyr::select(year, lever, mt_avoid_prod) |> 
    bind_rows(secondary_impacts |> 
                mutate(mt_avoid_prod = -mt_diff_both * r_yield * displacement_pcr,
                       lever = "rr and pcr") |> 
                dplyr::select(year, lever, mt_avoid_prod)) |> 
    mutate(sector = "all_sec")
  
  # change in landfill and reycling collection
  
  delta_eol <- eol_scenario |> 
    dplyr::select(year, mt_landfilled = mt_plastic_landfill,     # app: eol column names
                  mt_collected_eol = mt_plastic_collected) |> 
    left_join(eol_bau |> 
                dplyr::select(year, mt_landfilled_bau = mt_plastic_landfill,
                              mt_collected_bau = mt_plastic_collected), by = "year") |> 
    mutate(mt_diff_landfill = mt_landfilled - mt_landfilled_bau,
           mt_diff_collected = mt_collected_eol - mt_collected_bau,
           mt_diff_recyc_rr = mt_diff_collected * r_yield,
           sector = "all_sec") |> 
    dplyr::select(sector, year, mt_diff_landfill, mt_diff_recyc_rr) |> 
    pivot_longer(cols = c(mt_diff_landfill:mt_diff_recyc_rr),
                 names_to = "lever",
                 values_to = "mt_avoid_prod") |> 
    mutate(lever = ifelse(lever == "mt_diff_landfill", "landfill", "recycling"))
  
  # secondary change in primary production due to source reduction 
  ## only included if the total change to recycling is negative 
  delta_recyc <- delta_eol |> 
    filter(year > implement_year & year <= end_year & lever == "recycling") |>   # app: same window as the totals
    summarize(mt_avoid_prod = sum(mt_avoid_prod)) |>                            # app: no group_by, always returns 1 value
    pull(mt_avoid_prod)
  
  if(delta_recyc < 0){
    delta_prim_prod <- delta_eol |> 
      filter(lever == "recycling") |> 
      mutate(mt_avoid_prod = -mt_avoid_prod * displacement_rate,
             lever = "sr prim prod")
  } else {
    delta_prim_prod <- delta_eol |> 
      filter(lever == "recycling") |> 
      mutate(mt_avoid_prod = 0,
             lever = "sr prim prod")
  }
  
  
  # net impact
  net_impact <- delta_sr |> 
    bind_rows(delta_pcr) |> 
    bind_rows(delta_rr) |> 
    bind_rows(delta_eol) |> 
    bind_rows(delta_prim_prod)
  
  # app: aggregate from implement_year + 1 to end_year (one row per lever)
  avoid_prod <- net_impact |> 
    filter(year > implement_year & year <= end_year) |> 
    group_by(sector, lever) |> 
    summarize(mt_avoid_prod = sum(mt_avoid_prod, na.rm = TRUE), .groups = "drop")
  
  # app: total avoided production (positive = avoided), landfill and recycling excluded
  total_avoid_prod <- avoid_prod |> 
    filter(!lever %in% c("landfill", "recycling")) |> 
    summarize(total_avoid_prod = -sum(mt_avoid_prod)) |> 
    pull(total_avoid_prod)
  
  return(list(
    by_lever = avoid_prod,
    total_avoid_prod = total_avoid_prod
  ))
  
}
  