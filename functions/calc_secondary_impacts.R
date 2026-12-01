#' @title: calc secondary impacts function
#' @param pcr_flows dataframe output from calc_pcr_flows
#' @param eol_bau dataframe output from calc_eol_bau, end of life values from business as usual secenario
#' @param eol_scenario dataframe output from calc_eol_scenario, end of life values from the scenario
#' @param r_yield recycling yield, hardcoded at 0.7
#' @param displacement_pcr displacement from post consumer recycling, hardcoded at 1
#' @param is_scrap_consum in-state scrap consumption, hardcoded at 0.5
#' @description calculates the secondary plastic effects



calc_secondary_impacts <- function(pcr_flows, eol_bau, eol_scenario,
                                   r_yield = 0.7, displacement_pcr = 1, is_scrap_consum = 0.5){   # app: defaults
  
  # plastic displaced by pcr interventions
  delta_pcr <- pcr_flows |>
    group_by(year) |>
    summarize(mt_consum = sum(mt_plastic_scenario),
              mt_virgin = sum(mt_plastic_virgin),
              # in-state scrap demand from PCR
              mt_collected_pcr_is = sum(mt_collected_pcr_is), .groups = "drop") |>
    # out-of-state virgin plastic displacement
    mutate(mt_avoid_prod_oos = (mt_consum - mt_virgin) * (1 - is_scrap_consum),
           # in state avoided production
           mt_avoid_prod_is = mt_collected_pcr_is * r_yield * displacement_pcr) |> #assume 100% displacement
    left_join(eol_bau |>
                filter(sector == "all_sec") |>
                dplyr::select(year, sector, mt_plastic_collected_bau = mt_plastic_collected), by = "year") |>
    # pcr-bau (BYO Waste Man P)
    mutate(mt_diff_pcr_bau = pmax(mt_collected_pcr_is - mt_plastic_collected_bau, 0))
  
  # plastic displaced by rr intervention 
  delta_rr <- eol_bau |> 
    rename(mt_plastic_collected_bau = mt_plastic_collected) |>
    left_join(eol_scenario, by = c("year", "sector")) |> 
    filter(sector == "all_sec") |> 
    # cfr-bau (column O in spreadsheet)
    mutate(mt_diff_rr_bau = pmax(mt_plastic_collected - mt_plastic_collected_bau, 0)) |>   # app: scenario column is mt_plastic_collected
    dplyr::select(year, sector, mt_collected_eol = mt_plastic_collected, mt_diff_rr_bau)   # app: renamed to match repo
  
  # complete eol changes--will feed into the avoided production and ghg calculations  
  delta_eol <- delta_rr |> 
    left_join(delta_pcr, by = c("year", "sector")) |> 
    ## mt_diff_either = column S: this is the maximum difference from BAU whether that is from rr or pcr [since rr is usually greater than pcr this is often equal to rr-bau]
    ## mt_diff_rr_bau = column O: difference between rr and bau 
    ## mt_diff_rr_only = column Q: rr-pcr amt to be attributable to rr alone
    ## mt_diff_pcr_only = column R: pcr-rr amt attributable to pcr alone for in state pcr impacts when both rr/pcr are at play
    mutate(mt_diff_either = pmax(mt_diff_rr_bau, mt_diff_pcr_bau),
           mt_diff_rr_only = pmax(mt_diff_rr_bau - mt_diff_pcr_bau, 0),
           mt_diff_pcr_only = pmax(mt_diff_pcr_bau - mt_diff_rr_bau, 0),
           mt_diff_both = mt_diff_either - mt_diff_rr_only - mt_diff_pcr_only) |> 
    ## columns needed for avoided production 
    dplyr::select(year, sector, 
                  mt_collected_pcr = mt_collected_pcr_is, mt_collected_eol,
                  mt_avoid_prod_oos, mt_avoid_prod_is, 
                  mt_diff_pcr_bau, mt_diff_rr_bau, mt_diff_rr_only, mt_diff_pcr_only, mt_diff_both)
  
  return(delta_eol)
}