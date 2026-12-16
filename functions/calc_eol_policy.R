#' @title Calculating end of life measures under the chosen policy scenario
#' @param target_year the target year for the policy
#' @param implement_year the implementation year of the policy
#' @param target_rr the target recycling rate
#' @param wastegen dataframe output of calc_wastegen for the scenario
#' @param incineration static dataframe for incineration rates
#' @param r_yield hard coded assumption of a 0.7 recycling yield
#' @param target_sector the target sector to apply policy to
#' @description returns a dataframe with columns for weight of plastic landfilled, recycled and incinerated in million metric tons (Mt)




calc_eol_policy <- function(target_year, implement_year, target_rr, wastegen, bau_eol, pcr_flows, incineration, r_yield = 0.7, target_sect, linear_model, interim_tar1 = NULL , interim_yr1 = NULL , interim_tar2 = NULL , interim_yr2 = NULL ){ # added interim inputs 
  
  # comparison rate in 2050
  rate2050 <- bau_eol |> 
    filter(year == 2050) |> 
    pull(target_sect_recyc_rate)
  
  # pull baseline bau rate in implementation year 
  baseline_rate <- bau_eol |> 
    filter(year==implement_year) |> 
    pull(target_sect_recyc_rate)
  
  # if target_rr = 0 use baseline rr values
  if(target_rr==0){
    rr <- wastegen |> 
      filter(sector == target_sect) |> 
      left_join(bau_eol |> 
                  dplyr::select(year, baseline_rr=target_sect_recyc_rate)) |> 
      mutate(rr_multiplier = baseline_rr)
  } else if(linear_model==FALSE){
    
    ## model interim targets for main analysis 
    rr <- wastegen |> 
      filter(sector == target_sect) |> 
      left_join(bau_eol |> 
                  dplyr::select(year, baseline_rr=target_sect_recyc_rate)) |> 
      mutate(rr_multiplier = case_when(
        # if target is less than current projected use bau 
        target_rr <= rate2050 ~ baseline_rr, 
        # after target year is reached 
        year > target_year ~ target_rr,
        # between interim target yr 2 and target year
        year > interim_yr2 & year <= target_year ~ interim_tar2 + ((target_rr - interim_tar2)/(target_year - interim_yr2)) * (year - interim_yr2),
        # between interim target yr 1 and 2 
        year > interim_yr1 & year <= interim_yr2 ~ interim_tar1 + ((interim_tar2 - interim_tar1)/(interim_yr2 - interim_yr1)) * (year - interim_yr1),
        # between implementation year and interim target yr1
        year > implement_year & year <= interim_yr1 ~  baseline_rate + ((interim_tar1 -  baseline_rate)/(interim_yr1 - implement_year)) * (year - implement_year),
        # before implementation year 
        year <= implement_year ~ baseline_rr
      ))
  } else if(linear_model==TRUE){
  
    ## use linear model for sensitivity analysis
  
  rr <- wastegen |> 
    filter(sector == target_sect) |> 
    left_join(bau_eol |> 
                dplyr::select(year, baseline_rr=target_sect_recyc_rate)) |> 
    mutate(rr_multiplier = case_when(
      target_rr <= rate2050 ~ baseline_rr,
      year <= implement_year ~ baseline_rr, 
      year > implement_year & year <= target_year ~ baseline_rate + (target_rr-baseline_rate) * (year-implement_year) / (target_year-implement_year),
      year >= target_year ~ target_rr
    )
    )
  }
  
  # apply rr for target sector, summarize amt collected by year
  ## compare to amount collected from PCR and select the highest (required if pcr levers are used)
  annual_amt_collected <- wastegen |> 
      filter(sector != "all_sec") |> 
      left_join(rr |> 
                  dplyr::select(sector, year, rr_multiplier), by = c('sector', 'year')) |> 
      mutate(mt_collected_eol = ifelse(!is.na(rr_multiplier), mt_plastic_wastegen * rr_multiplier, 0)) |> 
      left_join(pcr_flows |> 
                  dplyr::select(year, sector, mt_collected_pcr_is), by = c("year", "sector")) |> 
      # BYO Waste Man W--required for landfill/recycling calculations
      mutate(mt_plastic_collected = pmax(mt_collected_eol, mt_collected_pcr_is)) |> 
      group_by(year) |> 
      summarize(mt_plastic_collected = sum(mt_plastic_collected), .groups="drop")
  
  
  # annual amts by fate all sectors
  annual_eol <- wastegen |> 
    filter(sector == "all_sec") |> 
    left_join(annual_amt_collected, by = "year") |> 
    left_join(incineration, by=c("year", "sector")) |> 
    mutate(mt_secondary_plastic_output = mt_plastic_collected * r_yield,
           mt_plastic_landfill = mt_plastic_wastegen-mt_secondary_plastic_output-mt_incin)
  
  return(annual_eol)
}
