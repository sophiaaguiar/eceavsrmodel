fixed_params <- list(
  # Cohort data
  tot_cohort = 2537515,
  
  # Age group proportions
  prop0_2 = 0.26,
  prop3_5 = 0.26,
  prop6_11 = 0.48,
  
  # Costs
  dose_price = 39.1, 
  administration_cost = 3.60,
  wastage_rate = 0.05,
  PCR_cost_dollar = 2.66*96/4.99, #63.47,
  outpatient_EC = 17.3,
  outpatient_PC = 9.6,
  
  #oop_proportion = 0.21, 
  
  che_threshold_10 = 0.10,
  che_threshold_25 = 0.25,

  
  # DALY weights
  DALY_severe = 0.133,
  DALY_moderate = 0.051,
  
  # Life expectancy and duration
  #discounted_YLL = 20.5,
  
  duration_illness_hosp = 10,
  duration_illness_outpatient = 5,
  
  # Vaccine efficacy
  VE_hospitalization02 = 0.697, #0.371, #0.867,  
  VE_hospitalization35 =  0.427,#0.265, #0.59,
  VE_hospitalization611 = 0,
  
  workingdays = 22
)
