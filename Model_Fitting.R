# Taken and adapted from https://github.com/valiriel/USBBS_Biodiversity_LandCover_Delays

# Load packages ----
library(rstan)
library(loo)
library(cmdstanr)
library(posterior)
library(bayesplot)
options(mc.cores = parallel::detectCores())
color_scheme_set("viridis")

cmdstan_path()
cmdstan_version()


# Filter settings ----

# Settings in if statements so they can be managed by Main Script
if(!exists("Select_Months")){
  Select_Months <- c(4, 5, 6)
}

if(!exists("Filter_By_Both_Visits")){
  Filter_By_Both_Visits <- TRUE
}

if(!exists("Filter_By_Segments")){
  Filter_By_Segments <- TRUE
}

if(!exists("Min_Completed_Sections")){
  Min_Completed_Sections <- 10
}

if(!exists("Buffer_size")){
  Buffer_size <- 500
}

# Options are "min", "max", "mean" 
if(!exists("Early_Late_Temp_Aggregation")){
  Early_Late_Temp_Aggregation <- "min"
}
# And a check to make sure the inputted option is viable
if(Early_Late_Temp_Aggregation %in% c("min", "max", "mean")){
} else {
  stop("Early_Late_Temp_Aggregation input is not correct. Please input one of the following options: 'min', 'max', or 'mean'.")
}

# Options are "mean_3", "mean_2_earlier", "mean_2_later", and "single_year". mean_3 takes the mean biodiversity across 
# three years, centered on the year inputted. mean_2_earlier takes the mean of the year in question and the year before. 
# mean_2_later takes the mean of the year in question and the year after. single_year only takes the single year. 
if(!exists("Biodiversity_Aggregation")){
  Biodiversity_Aggregation <- "mean_3"
}
# And a check to make sure the inputted option is viable
if(Biodiversity_Aggregation %in% c("mean_3", "mean_2_earlier", "mean_2_later", "single_year")){
} else {
  stop("Biodiversity_Aggregation input is not correct. Please input one of the following options: 'mean_3', 'mean_2_earlier', 
  'mean_2_later', or 'single_year'.")
}

# This is the first year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2018. 
if(!exists("Comparison_Year_1")){
  Comparison_Year_1 <- 2018
}

# This is the second year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2023.
if(!exists("Comparison_Year_2")){
  Comparison_Year_2 <- 2023
}

# Model Compilation ----
#'* compile model into C++ for future fitting*

model.q1 <- cmdstan_model(stan_file = here::here("Model_Files", "stan_model_fitting_scripts", "q1_main_model_noupperboundary.stan"))
model.q1$print()
model.q1$exe_file()

# load modeling ready data
MR_Data <- readRDS(here::here("inter_data", "subsetted_model_ready_data", paste0(Comparison_Year_1, "-", Comparison_Year_2, 
  "_MRData_Months", min(Select_Months), "-", max(Select_Months), "_BV-", if(Filter_By_Both_Visits == TRUE){"T"} else {"F"}, 
  "_BSeg-", if(Filter_By_Segments == TRUE){"T"} else {"F"}, "_MinSeg-", Min_Completed_Sections, "_", Buffer_size, 
  "mBuff_TempAgg-", Early_Late_Temp_Aggregation, "_BioAgg-", Biodiversity_Aggregation, ".rds")))
  
# This model doesn't need route_ID, which didn't transfer properly it seems
MR_Data$routeID <- NULL

# setup inits for chains
inits.list <- purrr::map(
  1:4, ~ list("intercept" = runif(1, 0, 20), "sigma" = runif(1, 0, 5),
  # linear param
  "b_urban" = runif(1, 0, 2), "b_forest" = runif(1, 0, 2), "b_grass" = runif(1, 0, 2),
  "b_crop"= runif(1, 0, 2), "b_wet" = runif(1, 0, 2),
    
  # quadratic params
  "b2_urban" = runif(1, -2, 0), "b2_forest" = runif(1, -2, 0), "b2_grass" = runif(1, -2, 0),
  "b2_crop"= runif(1, -2, 0), "b2_wet" = runif(1, -2, 0), 
  
  # linear*linear interaction params
  "b_urban_forest" = runif(1, -2, 2), "b_urban_grass" = runif(1, -2, 2), "b_urban_crop" = runif(1, -2, 2),
  "b_forest_grass" = runif(1, -2, 2), "b_forest_crop" = runif(1, -2, 2), "b_grass_crop" = runif(1, -2, 2),
  "b_wet_urban" = runif(1, -2, 2), "b_wet_forest" = runif(1, -2, 2), "b_wet_grass" = runif(1, -2, 2),
  "b_wet_crop" = runif(1, -2, 2),
  
  # linear*quadratic interaction params
  "b_urban2_forest" = runif(1, -1, 1), "b_urban2_grass" = runif(1, -1, 1), "b_urban2_wet" = runif(1, -1, 1),
  "b_urban2_crop" = runif(1, -1, 1), "b_forest2_urban" = runif(1, -1, 1), "b_forest2_crop" = runif(1, -1, 1),
  "b_forest2_grass" = runif(1, -1, 1), "b_forest2_wet" = runif(1, -1, 1), "b_grass2_urban" = runif(1, -1, 1),
  "b_grass2_forest" = runif(1, -1, 1), "b_grass2_crop" = runif(1, -1, 1), "b_grass2_wet" = runif(1, -1, 1),
  "b_crop2_urban" = runif(1, -1, 1), "b_crop2_forest" = runif(1, -1, 1), "b_crop2_grass" = runif(1, -1, 1), 
  "b_crop2_wet" = runif(1, -1, 1), "b_wet2_urban" = runif(1, -1, 1), "b_wet2_forest" = runif(1, -1, 1),
  "b_wet2_grass" = runif(1, -1, 1), "b_wet2_crop" = runif(1, -1, 1),
  
  # delay params
  "c_pos_urban" = runif(1, 0, 1), "c_pos_forest" = runif(1, 0, 1), "c_pos_grass" = runif(1, 0, 1),
  "c_pos_crop" = runif(1, 0, 1), "c_pos_wet" = runif(1, 0, 1), #"c_pos_lc_q1" = runif(1, 0, 1),
   "c_neg_forest" = runif(1, 0, 1), "c_neg_grass" = runif(1, 0, 1), #"c_neg_urban"  = runif(1, 0, 1), 
  "c_neg_crop" = runif(1, 0, 1), "c_neg_wet" = runif(1, 0, 1), #"c_neg_lc_q1" = runif(1, 0, 1),
  
  # random effects and other params
  "sigma_observer" = runif(1, 0, 2),
  "b_time" = runif(1, -2, 2),   "b_lc_q1" = runif(1, 0, 2), #"b2_lc_q1" = runif(1, -2, 0),
  "b_temp" = runif(1, 0, 2), "b2_temp" = runif(1, -2, 0) 
  )
) 

result <- model.q1$sample(data = MR_Data,
  init = inits.list,
  refresh = 10,
  chains = 4, 
  parallel_chains = getOption("mc.cores", 1),
  iter_warmup = 500,
  iter_sampling = 1000,
  adapt_delta = 0.8, 
  max_treedepth = 10,
  save_warmup = TRUE)

result_filename <- paste0(Comparison_Year_1, "-", Comparison_Year_2, 
  "_Results_Months", min(Select_Months), "-", max(Select_Months), "_BV-", if(Filter_By_Both_Visits == TRUE){"T"} else {"F"}, 
  "_BSeg-", if(Filter_By_Segments == TRUE){"T"} else {"F"}, "_MinSeg-", Min_Completed_Sections, "_", Buffer_size, 
  "mBuff_TempAgg-", Early_Late_Temp_Aggregation, "_BioAgg-", Biodiversity_Aggregation)

result$save_output_files(dir = here::here("results"), basename = result_filename, random=F, timestamp=F)
result$save_object(file = here::here("results", paste0(result_filename, ".rds")))


params <- names(result$init()[[1]])[-55]

summary1 <- result1$summary(params)
summary2 <- result$summary(params)
summary3 <- result3$summary(names(result3$init()[[1]]))
summary4 <- result4$summary(names(result4$init()[[1]]))

# calculate WAIC-LOO
loo <- result$loo(cores=11)

# see sampling times
result$time()

# posterior distros
mcmc_dens_overlay(result$draws(params))

# parameters intervals
mcmc_intervals(result$draws(params))

# trace plots
mcmc_trace(result$draws(params))

# chains autocorrelation 
mcmc_acf(result$draws("sigma_observer"), lags = 10) #params

mcmc_rhat(rhat(result, pars=params))
mcmc_neff(neff_ratio(result, pars=params))

mcmc_nuts_treedepth(nuts_params(result), log_posterior(result))
mcmc_nuts_acceptance(nuts_params(result), log_posterior(result))
mcmc_nuts_divergence(nuts_params(result), log_posterior(result))
mcmc_nuts_energy(nuts_params(result), log_posterior(result))
mcmc_nuts_stepsize(nuts_params(result), log_posterior(result))