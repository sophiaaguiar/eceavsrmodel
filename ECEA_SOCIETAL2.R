

# municipality_data <- readRDS('/Users/CWPatron/Downloads/ECEA_municipality_data.rds')

#municipality_data <- read_excel('/Users/sophiaborges/Desktop/ECEA/aa_macro region analysis /code/municipalities_inputs.xlsx')
municipality_data <- read_excel('/Users/sophiaborges/Desktop/ECEA/aa_macro region analysis /code/municipalities_inputs_LE_corrigida.xlsx')

colSums(is.na(municipality_data))


ecea_model_societal <- function(municipality_data, fixed_params) {
  
  # Extract municipality-specific parameters
  macrorregiao <- municipality_data$macrorregiao
    #uf_name <- municipality_data$UF
  coverage <- municipality_data$coverage / 100 
  hosp_rate_0_2 <- municipality_data$hosp_rate_0_2 
  hosp_rate_3_5 <- municipality_data$hosp_rate_3_5
  hosp_rate_6_11 <- municipality_data$hosp_rate_6_11
  wages <- municipality_data$wages_usd
  transport <- municipality_data$transp_usd
  monthly_household_income <- municipality_data$hhi_household_usd
  lethality02 <- municipality_data$lethality_0_2
  lethality35 <- municipality_data$lethality_3_5
  lethality611 <- municipality_data$lethality_6_11
  count <- municipality_data$count
  los_0_2 <- municipality_data$los_0_2
  los_3_5 <- municipality_data$los_3_5
  los_6_11 <- municipality_data$los_6_11

  
  formal_prop <- municipality_data$formal_prop
  informal_prop <- municipality_data$informal_prop
  
  oop_proportion <- municipality_data$oop
  discounted_YLL <- municipality_data$discounted_YLL
  
  inpatient_cost_0_2 <- municipality_data$inpatient_cost_0_2 * 2.66  + (1 - oop_proportion)*fixed_params$outpatient_EC 
  inpatient_cost_3_5 <- municipality_data$inpatient_cost_3_5 * 2.66  + (1 - oop_proportion)*fixed_params$outpatient_EC 
  inpatient_cost_6_11 <- municipality_data$inpatient_cost_6_11 * 2.66  + (1 - oop_proportion)*fixed_params$outpatient_EC 
  
  # Fixed parameters
  
  outpatient_EC <- fixed_params$outpatient_EC  
  PCR_cost_dollar <- fixed_params$PCR_cost_dollar
  dose_price <- fixed_params$dose_price 
  administration_cost<-fixed_params$administration_cost 
  wastage_rate<-fixed_params$wastage_rate 
  DALY_severe <- fixed_params$DALY_severe
  DALY_moderate <- fixed_params$DALY_moderate
  duration_illness_hosp <- fixed_params$duration_illness_hosp
  duration_illness_outpatient <- fixed_params$duration_illness_outpatient
  
  prop0_2 <- fixed_params$prop0_2
  prop3_5 <- fixed_params$prop3_5
  prop6_11 <- fixed_params$prop6_11
  VE_hospitalization02 <- fixed_params$VE_hospitalization02
  VE_hospitalization35 <- fixed_params$VE_hospitalization35
  VE_hospitalization611 <- fixed_params$VE_hospitalization611
  VE_maLRTI02 <- fixed_params$VE_maLRTI02
  VE_maLRTI35 <- fixed_params$VE_maLRTI35
  VE_maLRTI611 <- fixed_params$VE_maLRTI611
  workingdays <- fixed_params$workingdays
  
  
  
  # Calculate livebirths by age group
  liveborns_0_2 <- prop0_2 * count
  liveborns_3_5 <- prop3_5 * count
  liveborns_6_11 <- prop6_11 * count
  
  vac_cost <- dose_price*(1+wastage_rate) + administration_cost
  
  daily_salary <- wages/workingdays
  
  inpatient_transport02 <- transport*2*(los_0_2+1.5)
  inpatient_transport35 <- transport*2*(los_3_5+1.5)
  inpatient_transport611 <- transport*2*(los_6_11+1.5)
  
  che_threshold_10 <- monthly_household_income * 0.10
  che_threshold_25 <- monthly_household_income * 0.25
  
  inpatient_wageloss02 <- 0
  inpatient_wageloss35 <- (daily_salary*2/3*(los_3_5+1.5))*informal_prop + (daily_salary*2/3*(los_3_5+1.5-1))*formal_prop
  inpatient_wageloss611 <- (daily_salary*(los_3_5+1.5))*informal_prop + (daily_salary*(los_3_5+1.5-1))*formal_prop
  
  oop_dmc <- oop_proportion*outpatient_EC
  
  oop_per_inpatient_0_2 <-  inpatient_transport02 + inpatient_wageloss02 + oop_dmc
  oop_per_inpatient_3_5 <- inpatient_transport35 + inpatient_wageloss35 + oop_dmc
  oop_per_inpatient_6_11 <- inpatient_transport611 + inpatient_wageloss611 + oop_dmc
  
  
  #---------- INTERVENTION SCENARIO ----------#
  
  #---- VACCINATED GROUP ----#
  
  # Vaccinated population by age group
  vaccinated_0_2 <- liveborns_0_2 * coverage
  vaccinated_3_5 <- liveborns_3_5 * coverage
  vaccinated_6_11 <- liveborns_6_11 * coverage
  
  
  # Hospital cases
  vacc_hospcases_0_2 <- vaccinated_0_2 * (hosp_rate_0_2/1000) * (1 - VE_hospitalization02)
  vacc_hospcases_3_5 <- vaccinated_3_5 * (hosp_rate_3_5/1000) * (1 - VE_hospitalization35)
  vacc_hospcases_6_11 <- vaccinated_6_11 * (hosp_rate_6_11/1000) * (1 - VE_hospitalization611)
  
  # Not sick
  vacc_notsick_0_2 <- vaccinated_0_2 - (vacc_hospcases_0_2)
  vacc_notsick_3_5 <- vaccinated_3_5 - (vacc_hospcases_3_5)
  vacc_notsick_6_11 <- vaccinated_6_11 - (vacc_hospcases_6_11)
  
  # Deaths
  vacc_deaths_0_2 <- vacc_hospcases_0_2 * lethality02
  vacc_deaths_3_5 <- vacc_hospcases_3_5 * lethality35
  vacc_deaths_6_11 <- vacc_hospcases_6_11 * lethality611
  
  # Hospitalized cure
  vacc_hospcure_0_2 <- vacc_hospcases_0_2 - vacc_deaths_0_2
  vacc_hospcure_3_5 <- vacc_hospcases_3_5 - vacc_deaths_3_5
  vacc_hospcure_6_11 <- vacc_hospcases_6_11 - vacc_deaths_6_11
  
  # Costs
  vacc_vaccost_0_2 <- vaccinated_0_2 * vac_cost
  vacc_vaccost_3_5 <- vaccinated_3_5 * vac_cost
  vacc_vaccost_6_11 <- vaccinated_6_11 * vac_cost
  
  vacc_inpatientcost_0_2 <- vacc_hospcases_0_2 * (inpatient_cost_0_2 + PCR_cost_dollar + oop_per_inpatient_0_2 ) 
  vacc_inpatientcost_3_5 <- vacc_hospcases_3_5 * (inpatient_cost_3_5 + PCR_cost_dollar + oop_per_inpatient_3_5  )
  vacc_inpatientcost_6_11 <- vacc_hospcases_6_11 * (inpatient_cost_6_11 + PCR_cost_dollar + oop_per_inpatient_6_11  )
  
  # CHE
  
  # For vaccination scenario - inpatient CHE calculations
  vacc_inpatient_che10_cases_0_2 <- vacc_hospcases_0_2 * ifelse(oop_per_inpatient_0_2 > che_threshold_10, 1, 0)
  vacc_inpatient_che10_cases_3_5 <- vacc_hospcases_3_5 * ifelse(oop_per_inpatient_3_5 > che_threshold_10, 1, 0)
  vacc_inpatient_che10_cases_6_11 <- vacc_hospcases_6_11 * ifelse(oop_per_inpatient_6_11 > che_threshold_10, 1, 0)
  
  # Same for 25% threshold
  #vacc_inpatient_che25_cases_0_2 <- vacc_hospcases_0_2 * ifelse(oop_per_inpatient_0_2 > che_threshold_25, 1, 0)
  #vacc_inpatient_che25_cases_3_5 <- vacc_hospcases_3_5 * ifelse(oop_per_inpatient_3_5 > che_threshold_25, 1, 0)
  #vacc_inpatient_che25_cases_6_11 <- vacc_hospcases_6_11 * ifelse(oop_per_inpatient_6_11 > che_threshold_25, 1, 0)
  
  che10_flag_0_2   <- ifelse(oop_per_inpatient_0_2   > che_threshold_10, 1, 0)
  che10_flag_3_5   <- ifelse(oop_per_inpatient_3_5   > che_threshold_10, 1, 0)
  che10_flag_6_11  <- ifelse(oop_per_inpatient_6_11  > che_threshold_10, 1, 0)
  
  vacc_che10_cases <- vacc_inpatient_che10_cases_0_2 + vacc_inpatient_che10_cases_3_5 + vacc_inpatient_che10_cases_6_11
  
  #vacc_che25_cases <- vacc_inpatient_che25_cases_0_2 + vacc_inpatient_che25_cases_3_5 + vacc_inpatient_che25_cases_6_11
  
  # DALYs
  vacc_daly_hospcure_0_2 <- vacc_hospcure_0_2 * DALY_severe * (duration_illness_hosp/365.25)
  vacc_daly_hospcure_3_5 <- vacc_hospcure_3_5 * DALY_severe * (duration_illness_hosp/365.25)
  vacc_daly_hospcure_6_11 <- vacc_hospcure_6_11 * DALY_severe * (duration_illness_hosp/365.25)
  
  vacc_daly_death_0_2 <- (vacc_deaths_0_2 * DALY_severe * (duration_illness_hosp/365.25)) +   (vacc_deaths_0_2 * (discounted_YLL ))
  vacc_daly_death_3_5 <- (vacc_deaths_3_5 * DALY_severe * (duration_illness_hosp/365.25)) +   (vacc_deaths_3_5 * (discounted_YLL ))
  vacc_daly_death_6_11 <- (vacc_deaths_6_11 * DALY_severe * (duration_illness_hosp/365.25)) +   (vacc_deaths_6_11 * (discounted_YLL))
  
  # Totals by age group
  vacc_total_dalys_0_2 <- vacc_daly_hospcure_0_2 + vacc_daly_death_0_2 
  vacc_total_dalys_3_5 <- vacc_daly_hospcure_3_5 + vacc_daly_death_3_5 
  vacc_total_dalys_6_11 <- vacc_daly_hospcure_6_11 + vacc_daly_death_6_11 
  
  vacc_total_costs_0_2 <- vacc_vaccost_0_2 + vacc_inpatientcost_0_2 
  vacc_total_costs_3_5 <- vacc_vaccost_3_5 + vacc_inpatientcost_3_5 
  vacc_total_costs_6_11 <- vacc_vaccost_6_11 + vacc_inpatientcost_6_11
  
  vacc_total_dalys <- vacc_total_dalys_0_2+vacc_total_dalys_3_5+vacc_total_dalys_6_11
  vacc_total_costs <- vacc_total_costs_0_2+vacc_total_costs_3_5+vacc_total_costs_6_11
  
  #---- UNVACCINATED GROUP ----#
  
  # Unvaccinated population by age group
  unvaccinated_0_2 <- liveborns_0_2 * (1 - coverage)
  unvaccinated_3_5 <- liveborns_3_5 * (1 - coverage)
  unvaccinated_6_11 <- liveborns_6_11 * (1 - coverage)
  
  # Hospital cases
  unvacc_hospcases_0_2 <- unvaccinated_0_2 * (hosp_rate_0_2/1000)
  unvacc_hospcases_3_5 <- unvaccinated_3_5 * (hosp_rate_3_5/1000)
  unvacc_hospcases_6_11 <- unvaccinated_6_11 * (hosp_rate_6_11/1000)
  
  # Not sick
  unvacc_notsick_0_2 <- unvaccinated_0_2 - (unvacc_hospcases_0_2 )
  unvacc_notsick_3_5 <- unvaccinated_3_5 - (unvacc_hospcases_3_5 )
  unvacc_notsick_6_11 <- unvaccinated_6_11 - (unvacc_hospcases_6_11 )
  
  # Deaths
  unvacc_deaths_0_2 <- unvacc_hospcases_0_2 * lethality02
  unvacc_deaths_3_5 <- unvacc_hospcases_3_5 * lethality35
  unvacc_deaths_6_11 <- unvacc_hospcases_6_11 * lethality611
  
  # Hospitalized cure
  unvacc_hospcure_0_2 <- unvacc_hospcases_0_2 - unvacc_deaths_0_2
  unvacc_hospcure_3_5 <- unvacc_hospcases_3_5 - unvacc_deaths_3_5
  unvacc_hospcure_6_11 <- unvacc_hospcases_6_11 - unvacc_deaths_6_11
  
  # Costs
  unvacc_inpatientcost_0_2 <- unvacc_hospcases_0_2 * (inpatient_cost_0_2 + PCR_cost_dollar + oop_per_inpatient_0_2 )
  unvacc_inpatientcost_3_5 <- unvacc_hospcases_3_5 * (inpatient_cost_3_5 + PCR_cost_dollar + oop_per_inpatient_3_5 )
  unvacc_inpatientcost_6_11 <- unvacc_hospcases_6_11 * (inpatient_cost_6_11 + PCR_cost_dollar+ oop_per_inpatient_6_11 )
  
  # CHE
  
  # For unvaccinated scenario - inpatient CHE calculations at 10% threshold
  unvacc_inpatient_che10_cases_0_2 <- unvacc_hospcases_0_2 * ifelse(oop_per_inpatient_0_2 > che_threshold_10, 1, 0)
  unvacc_inpatient_che10_cases_3_5 <- unvacc_hospcases_3_5 * ifelse(oop_per_inpatient_3_5 > che_threshold_10, 1, 0)
  unvacc_inpatient_che10_cases_6_11 <- unvacc_hospcases_6_11 * ifelse(oop_per_inpatient_6_11 > che_threshold_10, 1, 0)
  
  # Sum all unvaccinated CHE cases at 10% threshold
  unvacc_che10_cases <-  unvacc_inpatient_che10_cases_0_2 + unvacc_inpatient_che10_cases_3_5 + unvacc_inpatient_che10_cases_6_11
  
  # For unvaccinated scenario - inpatient CHE calculations at 25% threshold
  #unvacc_inpatient_che25_cases_0_2 <- unvacc_hospcases_0_2 * ifelse(oop_per_inpatient_0_2 > che_threshold_25, 1, 0)
  #unvacc_inpatient_che25_cases_3_5 <- unvacc_hospcases_3_5 * ifelse(oop_per_inpatient_3_5 > che_threshold_25, 1, 0)
  #unvacc_inpatient_che25_cases_6_11 <- unvacc_hospcases_6_11 * ifelse(oop_per_inpatient_6_11 > che_threshold_25, 1, 0)
  
  # Sum all unvaccinated CHE cases at 25% threshold
  #unvacc_che25_cases <-   unvacc_inpatient_che25_cases_0_2 + unvacc_inpatient_che25_cases_3_5 + unvacc_inpatient_che25_cases_6_11
  
  
  # Dalys
  
  unvacc_dalyhospcure_0_2 <- unvacc_hospcure_0_2 * DALY_severe * (duration_illness_hosp / 365.25)
  unvacc_dalyhospcure_3_5 <- unvacc_hospcure_3_5 * DALY_severe * (duration_illness_hosp / 365.25)
  unvacc_dalyhospcure_6_11 <- unvacc_hospcure_6_11 * DALY_severe * (duration_illness_hosp / 365.25)
  
  unvacc_dalyhospdeath_0_2 <- (unvacc_deaths_0_2 * DALY_severe * (duration_illness_hosp / 365.25)) +(unvacc_deaths_0_2 * discounted_YLL)
  unvacc_dalyhospdeath_3_5 <- (unvacc_deaths_3_5 * DALY_severe * (duration_illness_hosp / 365.25)) +  (unvacc_deaths_3_5 * discounted_YLL)
  unvacc_dalyhospdeath_6_11 <- (unvacc_deaths_6_11 * DALY_severe * (duration_illness_hosp / 365.25)) +(unvacc_deaths_6_11 * discounted_YLL)
  
  unvacc_totaldalys_0_2 <- unvacc_dalyhospcure_0_2 + unvacc_dalyhospdeath_0_2 
  unvacc_totaldalys_3_5 <- unvacc_dalyhospcure_3_5 + unvacc_dalyhospdeath_3_5 
  unvacc_totaldalys_6_11 <- unvacc_dalyhospcure_6_11 + unvacc_dalyhospdeath_6_11 
  
  unvacc_totalcosts_0_2 <- unvacc_inpatientcost_0_2 
  unvacc_totalcosts_3_5 <- unvacc_inpatientcost_3_5 
  unvacc_totalcosts_6_11 <- unvacc_inpatientcost_6_11 
  
  unvacc_total_dalys <- unvacc_totaldalys_0_2+unvacc_totaldalys_3_5+unvacc_totaldalys_6_11
  unvacc_total_costs <- unvacc_totalcosts_0_2+unvacc_totalcosts_3_5+unvacc_totalcosts_6_11
  
  
  #------------------- #      STATUS QUO SCENARIO       #------------------- #  
  
  # Status quo hospital cases 
  statusquo_hospcases02 <- liveborns_0_2 * (hosp_rate_0_2/1000)  # Add division by 1000
  statusquo_hospcases35 <- liveborns_3_5 * (hosp_rate_3_5/1000)  # Fix variable and add division
  statusquo_hospcases611 <- liveborns_6_11 * (hosp_rate_6_11/1000)  # Fix variable and add division
  
  
  # Status quo deaths
  statusquo_deaths_0_2 <- statusquo_hospcases02 * lethality02
  statusquo_deaths_3_5 <- statusquo_hospcases35 * lethality35
  statusquo_deaths_6_11 <- statusquo_hospcases611 * lethality611
  
  # Status quo hospitalized cures
  statusquo_hospcure_0_2 <- statusquo_hospcases02 - statusquo_deaths_0_2
  statusquo_hospcure_3_5 <- statusquo_hospcases35 - statusquo_deaths_3_5
  statusquo_hospcure_6_11 <- statusquo_hospcases611 - statusquo_deaths_6_11
  
  # Status quo cost inpatient
  statusquo_inpatientcost_0_2 <- statusquo_hospcases02 * (inpatient_cost_0_2 + PCR_cost_dollar + oop_per_inpatient_0_2 )
  statusquo_inpatientcost_3_5 <- statusquo_hospcases35 * (inpatient_cost_3_5 + PCR_cost_dollar + oop_per_inpatient_3_5 )
  statusquo_inpatientcost_6_11 <- statusquo_hospcases611 * (inpatient_cost_6_11 + PCR_cost_dollar+ oop_per_inpatient_6_11 )
  
  # For status quo scenario - inpatient CHE calculations at 10% threshold
  statusquo_inpatient_che10_cases_0_2 <- statusquo_hospcases02 * ifelse(oop_per_inpatient_0_2 > che_threshold_10, 1, 0)
  statusquo_inpatient_che10_cases_3_5 <- statusquo_hospcases35 * ifelse(oop_per_inpatient_3_5 > che_threshold_10, 1, 0)
  statusquo_inpatient_che10_cases_6_11 <- statusquo_hospcases611 * ifelse(oop_per_inpatient_6_11 > che_threshold_10, 1, 0)
  
  # Sum all status quo CHE cases at 10% threshold
  statusquo_che10_cases <-    statusquo_inpatient_che10_cases_0_2 + statusquo_inpatient_che10_cases_3_5 + statusquo_inpatient_che10_cases_6_11
  
  # For status quo scenario - inpatient CHE calculations at 25% threshold
  #statusquo_inpatient_che25_cases_0_2 <- statusquo_hospcases02 * ifelse(oop_per_inpatient_0_2 > che_threshold_25, 1, 0)
  #statusquo_inpatient_che25_cases_3_5 <- statusquo_hospcases35 * ifelse(oop_per_inpatient_3_5 > che_threshold_25, 1, 0)
  #statusquo_inpatient_che25_cases_6_11 <- statusquo_hospcases611 * ifelse(oop_per_inpatient_6_11 > che_threshold_25, 1, 0)
  
  # Sum all status quo CHE cases at 25% threshold
  #statusquo_che25_cases <-  statusquo_inpatient_che25_cases_0_2 + statusquo_inpatient_che25_cases_3_5 + statusquo_inpatient_che25_cases_6_11
  
  # DALYS
  statusquo_dalyhospcure_0_2 <- statusquo_hospcure_0_2 * DALY_severe * (duration_illness_hosp / 365.25)
  statusquo_dalyhospcure_3_5 <- statusquo_hospcure_3_5 * DALY_severe * (duration_illness_hosp / 365.25)
  statusquo_dalyhospcure_6_11 <- statusquo_hospcure_6_11 * DALY_severe * (duration_illness_hosp / 365.25)
  
  statusquo_dalyhospdeath_0_2 <- (statusquo_deaths_0_2 * DALY_severe * (duration_illness_hosp / 365.25)) +
    (statusquo_deaths_0_2 * discounted_YLL)
  statusquo_dalyhospdeath_3_5 <- (statusquo_deaths_3_5 * DALY_severe * (duration_illness_hosp / 365.25)) +
    (statusquo_deaths_3_5 * discounted_YLL)
  statusquo_dalyhospdeath_6_11 <- (statusquo_deaths_6_11 * DALY_severe * (duration_illness_hosp / 365.25)) +
    (statusquo_deaths_6_11 * discounted_YLL)
  
  statusquo_totaldalys_0_2 <- statusquo_dalyhospcure_0_2 + statusquo_dalyhospdeath_0_2 
  statusquo_totaldalys_3_5 <- statusquo_dalyhospcure_3_5 + statusquo_dalyhospdeath_3_5 
  statusquo_totaldalys_6_11 <- statusquo_dalyhospcure_6_11 + statusquo_dalyhospdeath_6_11
  
  statusquo_totalcosts_0_2 <- statusquo_inpatientcost_0_2 
  statusquo_totalcosts_3_5 <- statusquo_inpatientcost_3_5 
  statusquo_totalcosts_6_11 <- statusquo_inpatientcost_6_11
  
  statusquo_total_dalys <- statusquo_totaldalys_0_2+statusquo_totaldalys_3_5+statusquo_totaldalys_6_11
  statusquo_total_costs <- statusquo_totalcosts_0_2+statusquo_totalcosts_3_5+statusquo_totalcosts_6_11
  
  # COMBINED INTERVENTION TOTALS
  intervention_total_0_2 <- list(
    total_costs = sum(vacc_total_costs_0_2, unvacc_totalcosts_0_2),
    total_dalys = sum(vacc_total_dalys_0_2, unvacc_totaldalys_0_2)
  )
  
  intervention_total_3_5 <- list(
    total_costs = sum(vacc_total_costs_3_5, unvacc_totalcosts_3_5),
    total_dalys = sum(vacc_total_dalys_3_5, unvacc_totaldalys_3_5)
  )
  
  intervention_total_6_11 <- list(
    total_costs = sum(vacc_total_costs_6_11, unvacc_totalcosts_6_11),
    total_dalys = sum(vacc_total_dalys_6_11, unvacc_totaldalys_6_11)
  )
  
  
  intervention_total_all_ages <- list(
    total_costs = sum(intervention_total_0_2$total_costs, intervention_total_3_5$total_costs, intervention_total_6_11$total_costs),
    total_dalys = sum(intervention_total_0_2$total_dalys, intervention_total_3_5$total_dalys, intervention_total_6_11$total_dalys)
  )
  
  # COMBINED STATUS QUO TOTALS
  statusquo_total_0_2 <- list(
    total_costs = sum(statusquo_totalcosts_0_2),
    total_dalys = sum(statusquo_totaldalys_0_2)
  )
  
  statusquo_total_3_5 <- list(
    total_costs = sum(statusquo_totalcosts_3_5),
    total_dalys = sum(statusquo_totaldalys_3_5)
  )
  
  statusquo_total_6_11 <- list(
    total_costs = sum(statusquo_totalcosts_6_11),
    total_dalys = sum(statusquo_totaldalys_6_11)
  )
  
  statusquo_total_all_ages <- list(
    total_costs = sum(statusquo_total_0_2$total_costs, statusquo_total_3_5$total_costs, statusquo_total_6_11$total_costs),
    total_dalys = sum(statusquo_total_0_2$total_dalys, statusquo_total_3_5$total_dalys, statusquo_total_6_11$total_dalys)
  )
  # INCREMENTAL ANALYSIS
  incremental_all_ages <- list(
    incremental_cost = intervention_total_all_ages$total_costs - statusquo_total_all_ages$total_costs,
    incremental_dalys = statusquo_total_all_ages$total_dalys - intervention_total_all_ages$total_dalys 
  )
  
  incremental_all_ages$ICER <- incremental_all_ages$incremental_cost / incremental_all_ages$incremental_dalys
  
  che10_cases_averted <- as.numeric(statusquo_che10_cases - (vacc_che10_cases + unvacc_che10_cases))
  #che25_cases_averted <- as.numeric(statusquo_che25_cases - (vacc_che25_cases + unvacc_che25_cases))
  
  # And make sure these are numeric scalars, not empty vectors:
  if(length(che10_cases_averted) == 0) che10_cases_averted <- 0
  #if(length(che25_cases_averted) == 0) che25_cases_averted <- 0
  
  #STATUS QUO - Total OOP calculations
  
  statusquo_oop_medical_costs <- (statusquo_hospcases02 + statusquo_hospcases35+ statusquo_hospcases611) * outpatient_EC * oop_proportion 
  statusquo_oop_transport_costs <- statusquo_hospcases02 * (inpatient_transport02) + statusquo_hospcases35 * (inpatient_transport35 ) + statusquo_hospcases611 * (inpatient_transport611 ) 
  statusquo_oop_indirect_costs <- statusquo_hospcases02*inpatient_wageloss02 + statusquo_hospcases35*inpatient_wageloss35+ statusquo_hospcases611*inpatient_wageloss611
  statusquo_total_oop <- statusquo_oop_medical_costs + statusquo_oop_transport_costs + statusquo_oop_indirect_costs
  
  # WITH VACCINE – vaccinated group
  vacc_oop_medical_costs      <- (vacc_hospcases_0_2 + vacc_hospcases_3_5 + vacc_hospcases_6_11) * outpatient_EC * oop_proportion 
  vacc_oop_transport_costs    <- vacc_hospcases_0_2 * inpatient_transport02 + vacc_hospcases_3_5 * inpatient_transport35 + vacc_hospcases_6_11 * inpatient_transport611 
  vacc_oop_indirect_costs     <- vacc_hospcases_0_2 * inpatient_wageloss02 + vacc_hospcases_3_5 * inpatient_wageloss35 + vacc_hospcases_6_11 * inpatient_wageloss611 
  vacc_total_oop              <- vacc_oop_medical_costs + vacc_oop_transport_costs + vacc_oop_indirect_costs
  
  # WITH VACCINE – unvaccinated group
  unvacc_oop_medical_costs    <- (unvacc_hospcases_0_2 + unvacc_hospcases_3_5 + unvacc_hospcases_6_11) * outpatient_EC * oop_proportion 
  unvacc_oop_transport_costs  <- unvacc_hospcases_0_2 * inpatient_transport02 + unvacc_hospcases_3_5 * inpatient_transport35 + unvacc_hospcases_6_11 * inpatient_transport611 
  unvacc_oop_indirect_costs   <- unvacc_hospcases_0_2 * inpatient_wageloss02 + unvacc_hospcases_3_5 * inpatient_wageloss35 + unvacc_hospcases_6_11 * inpatient_wageloss611 
  unvacc_total_oop            <- unvacc_oop_medical_costs + unvacc_oop_transport_costs + unvacc_oop_indirect_costs
  
  vacc_oop_medical_costs_excel <- vacc_oop_medical_costs +unvacc_oop_medical_costs
  vacc_oop_transport_costs_excel <- vacc_oop_transport_costs + unvacc_oop_transport_costs
  vacc_oop_indirect_costs_excel <- vacc_oop_indirect_costs + unvacc_oop_indirect_costs
  
  # Total OOP with vaccine and savings
  total_oop_with_vaccine <- vacc_total_oop + unvacc_total_oop
  oop_savings <- statusquo_total_oop - total_oop_with_vaccine
  
  
  hospital_cases_vacc_0_2 <- vacc_hospcases_0_2 + unvacc_hospcases_0_2
  hospital_cases_vacc_3_5 <- vacc_hospcases_3_5 + unvacc_hospcases_3_5
  hospital_cases_vacc_6_11 <- vacc_hospcases_6_11 + unvacc_hospcases_6_11
  # Display results
  #cat("Incremental Cost:", incremental_all_ages$incremental_cost, "\n")
  #cat("Incremental DALYs:", incremental_all_ages$incremental_dalys, "\n")
  cat("ICER:", incremental_all_ages$ICER, "\n")
  #cat("household income:", monthly_household_income, "\n")
  #cat("che_threshold_10:", che_threshold_10, "\n")
  #cat("vacc_che10_cases:", vacc_che10_cases, "\n")
  #cat("statusquo_che10_cases:", statusquo_che10_cases, "\n")
  #cat("unvacc_che10_cases:", unvacc_che10_cases, "\n")
  cat("hospital_cases_vacc_0_2:", hospital_cases_vacc_0_2, "\n")
  cat("hospital_cases_vacc_3_5:", hospital_cases_vacc_3_5, "\n")
  cat("hospital_cases_vacc_6_11:", hospital_cases_vacc_6_11, "\n")
  
  cat("che10_flag_0_2:", che10_flag_0_2, "\n")
  cat("che10_flag_3_5:", che10_flag_3_5, "\n")
  cat("che10_flag_6_11:", che10_flag_6_11, "\n")
  cat("statusquo_che10_cases:", statusquo_che10_cases, "\n")
  
  cat("che10_cases_averted:", che10_cases_averted, "\n")
  #cat("che25_cases_averted:", che25_cases_averted, "\n")
  cat("total_oop_without_vaccine:", statusquo_total_oop, "\n")
  cat("total_oop_with_vaccine:", total_oop_with_vaccine, "\n")
  cat("oop_savings:", oop_savings, "\n")
  cat("vacc_oop_medical_costs_excel:", vacc_oop_medical_costs_excel, "\n")
  cat("vacc_oop_transport_costs_excel:", vacc_oop_transport_costs_excel, "\n")
  cat("vacc_oop_indirect_costs_excel:", vacc_oop_indirect_costs_excel, "\n")
  cat("statusquo_oop_medical_costs:", statusquo_oop_medical_costs, "\n")
  cat("statusquo_oop_transport_costs:", statusquo_oop_transport_costs, "\n")
  cat("statusquo_oop_indirect_costs:", statusquo_oop_indirect_costs, "\n")
  
  dbg <- function(x) {
    nm <- deparse(substitute(x))
    cat(nm, "=", x, "\n")
  }

  oop_with_vacc_02 <- inpatient_transport02 + inpatient_wageloss02 + oop_dmc
  oop_with_vacc_35 <- inpatient_transport35 + inpatient_wageloss35 + oop_dmc
  oop_with_vacc_611 <- inpatient_transport611 + inpatient_wageloss611 + oop_dmc
  oop_with_vacc <- oop_with_vacc_02*(vacc_hospcases_0_2 + unvacc_hospcases_0_2) + oop_with_vacc_35*(vacc_hospcases_3_5 + unvacc_hospcases_3_5) +  oop_with_vacc_611*(vacc_hospcases_6_11+ unvacc_hospcases_6_11)
  oop_wo_vacc <- statusquo_hospcases02*(oop_with_vacc_02)+statusquo_hospcases35*(oop_with_vacc_35)+statusquo_hospcases611*(oop_with_vacc_611)
  dbg(oop_with_vacc)
  dbg(oop_wo_vacc)
  oop_savings_2 <- oop_wo_vacc - oop_with_vacc
  dbg(oop_savings_2)
  
  return(list(
    incremental_cost = incremental_all_ages$incremental_cost,
    incremental_dalys = incremental_all_ages$incremental_dalys,
    ICER = incremental_all_ages$ICER,
    che_10_cases_averted = che10_cases_averted,
    #che_25_cases_averted = che25_cases_averted,
    che_10_without_vaccine = statusquo_che10_cases,
    che_10_with_vaccine = vacc_che10_cases + unvacc_che10_cases,
    #che_25_without_vaccine = statusquo_che25_cases,
    #che_25_with_vaccine = vacc_che25_cases + unvacc_che25_cases, 
    total_oop_without_vaccine = statusquo_total_oop,
    total_oop_with_vaccine = total_oop_with_vaccine,
    oop_savings = oop_savings,
    oop_savings_2 = oop_savings_2
    #debug = intermediate_results
  )) 
}

test_muni <- municipality_data %>% filter(macrorregiao == 1201)
try_result <- try(ecea_model_societal(test_muni, fixed_params), silent=TRUE)
print(try_result)

try_result <- ecea_model_societal(municipality_data[1,], fixed_params)

options(scipen = 999) 

# If the test is successful, run for all municipalities
if(!inherits(try_result, "try-error")) {
  
  results <- list()
  for(i in 1:nrow(municipality_data)) {
    if(i %% 100 == 0) print(paste("Processing municipality", i, "of", nrow(municipality_data)))
    results[[i]] <- ecea_model_societal(municipality_data[i,], fixed_params)
  }
  
  frp_combined_results <- data.frame(
    macrorregiao = municipality_data$macrorregiao,
    incremental_cost = sapply(results, function(x) x$incremental_cost),
    incremental_dalys = sapply(results, function(x) x$incremental_dalys),
    ICER = sapply(results, function(x) x$ICER),
    che_10_cases_averted = sapply(results, function(x) x$che_10_cases_averted),
    #che_25_cases_averted = sapply(results, function(x) x$che_25_cases_averted),
    che_10_without_vaccine = sapply(results, function(x) x$che_10_without_vaccine),
    #che_25_without_vaccine = sapply(results, function(x) x$che_25_without_vaccine),
    che_10_with_vaccine = sapply(results, function(x) x$che_10_with_vaccine),
    #che_25_with_vaccine = sapply(results, function(x) x$che_25_with_vaccine),
    total_oop_without_vaccine = sapply(results, function(x) x$total_oop_without_vaccine),
    total_oop_with_vaccine = sapply(results, function(x) x$total_oop_with_vaccine),
    oop_savings = sapply(results, function(x) x$oop_savings)
  )
  
  setwd('/Users/sophiaborges/Desktop/ECEA/aa_macro region analysis /code/12_results')
  saveRDS(frp_combined_results, "ECEA_societal_results_healthregion_LE_corrigida_HOSP_COST_MINUS20.rds")
  
  summary(frp_combined_results)
}

summary(frp_combined_results)


colSums(is.na(frp_combined_results))
