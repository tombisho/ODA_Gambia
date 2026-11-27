.libPaths(c("/home/trpb2/R/x86_64-pc-linux-gnu-library/4.3","/usr/local/Cluster-Apps/R/4.3.1-icelake/lib64/R/library"))
setwd('/rds/user/trpb2/hpc-work/ODA_Gambia')
library(tidyverse)
library(terra)

source('helper_functions.R')

#-----------------------------------------------------------------------
#Beginning of Settings

#pollutant = "pm2.5"
pollutant = "NO2"
# NO2 data is in ppb, this needs a conversion to ug/m3 1.88 is WHO value
NO2_conv = 1.88

poll_cap = "cap"

my_outcome = "IHD"
#my_outcome = "Dementia"
#my_outcome = "Stroke"
#my_outcome = "COPD"
#my_outcome = "All"
#my_outcome = "Asthma"

my_measure = "Incidence"
#my_measure = "Deaths"

#PM2.5
#WHO_target = 5
#WHO_target = 15

#NO2
WHO_target = 10
#WHO_target = 20

country = 'GMB'

# 4 works for 2 icelake cores
# x works for 4
#num_cores = 4
num_cores = 26
mem_per_core = 3.2
mem_frac = 0.6
terraOptions(memmax=num_cores*mem_per_core)
terraOptions(tempdir="/rds/user/trpb2/hpc-work/air_pollution/tmp")
terraOptions(memfrac = mem_frac)

#==========================================
# End of settings
# Load reference files

#CRFs
filename = paste(getwd(),"/data/All_CRFs.csv", sep="")
crfs <- read.csv2(filename, sep = ",") %>%
  mutate(across(c('RR', 'Rrlower', 'Rrupper', 'RRInterval', 'ageLower',
                  'ageUpper', 'lowerPoll', 'upperPoll'), as.numeric))

#Population counts generated from summing rasters
filename = paste(getwd(),"/data/population_count.csv", sep="")
population_count <- read.csv2(filename, sep = ",")

#outcome incidence rate data from IHME

filename = paste(getwd(),"/data/IHME-rates.csv", sep="")
IHME_data <- read.csv2(filename, sep = ",")
IHME_data <- IHME_data %>%
  select(-measure_id, -location_id, -sex_id, -age_id, -cause_id, -metric_id)

# Country names to codes
# This was manually created from this file https://hub.worldpop.org/resources/docs/national_boundaries/global-input-population-data-summary.xlsx
# The work was done in data/country_map_master.xslx
filename = paste(getwd(),"/data/country_map.csv", sep="")
country_map <- read.csv2(filename, sep = ",")


# convert IHME country names to the codes

IHME_data <- IHME_data %>%
  left_join(country_map, by = c("location_name" = "IHME_fixed")) %>%
  mutate(location_name = ISO) %>%
  select(-WorldPop_fixed, -OECD, -ISO) %>%
  filter(!is.na(location_name), age_name!="2-4 years") # important to remove 2-4 as not used later and causes duplication of the 1-5 age group

# simple file to map outcome terminology to simpler version

outcome_map <- read.csv2(paste(getwd(),"/data/outcome_map.csv", sep=""), sep = ",")


#age structures path


base_path = paste0(getwd(),"/data/pop-data/")


#=================================================
#start analysis

if (my_measure=='Incidence'){
  my_measure_short = 'i'
}
if (my_measure=='Deaths'){
  my_measure_short = 'd'
}
if (my_outcome=='IHD'){
  my_outcome_short = 'IHD'
}
if (my_outcome=='Dementia'){
  my_outcome_short = 'dem'
}
if (my_outcome=='Stroke'){
  my_outcome_short = 'str'
}
if (my_outcome=='All'){
  my_outcome_short = 'all'
}
if (my_outcome=='COPD'){
  my_outcome_short = 'copd'
}





#load the pollution data and population data

if (pollutant == "pm2.5"){
  poll_path = paste(getwd(),'/data/2022_PM2.5_Global.tif', sep="")
  pollution_data <- rast(poll_path)
  names(pollution_data) = "pm2.5"
} else if (pollutant == "NO2") {
  poll_path = paste0(getwd(),'/data/GlobalNO2LUR_2020.tif')
  pollution_data <- rast(poll_path)
  names(pollution_data) = "NO2"
} else { print("you must choose a pollutant")}


age_struct_path = paste0(base_path, country)

#first import all files in a single folder as a list 
rastlist <- list.files(path = age_struct_path, pattern='.tif$', all.files=TRUE, full.names=TRUE)

pop_rasters <- rast(rastlist)
pop_rasters_names <- data.frame(layers = names(pop_rasters))

pollution_crm <- crop_resample_mask(pollution = pollution_data, population = pop_rasters)
if (pollutant == "NO2") {
  # NO2 data is in ppb, this needs a conversion to ug/m3
  pollution_crm = NO2_conv * pollution_crm
}
rm(pollution_data)
gc()


# cap the pollution values in the raster according to the limit in the CRFs
# if the lower limit is higher than the chosen scenario, then use the scenario instead
# otherwise values less than the scenario are changed to being higher than the scenario
if (poll_cap == "cap"){
  CRF_poll_lower = crfs[which(crfs$outcome == my_outcome & crfs$pollutant == pollutant & crfs$measure == my_measure), "lowerPoll"]
  if(CRF_poll_lower > WHO_target){
    CRF_poll_lower <- WHO_target
  }
  CRF_poll_upper = crfs[which(crfs$outcome == my_outcome & crfs$pollutant == pollutant & crfs$measure == my_measure), "upperPoll"]
  pollution_crm[pollution_crm > CRF_poll_upper] <- CRF_poll_upper
  # We actually don't need to adjust for the lower limit as we assume the 
  # CRF is valid down to 0
  #pollution_crm[pollution_crm < CRF_poll_lower] <- CRF_poll_lower
}

# select the country from the IHME data
# convert the age ranges into an upper and lower limit
# get rid of less than
# get rid of + make it upper bound -85
# get rid of years/year after space
# split age range at the - into 2 columns, make them numeric and round to the nearest 5
# fix the 0 to 1 interval which gets rounded to 0 to 0
# The IHME and WorldPop age intervals don't quite match up. Worldpop has 0-1 and 1-5 but IHME 0-1 and 0-5
# ASSUMPTION - use 0-5 rate for 1-5 since it is a rate not count. Adjust the lower 0 to 1 in the IHME data.
# map the IHME outcome name to something more friendly

IHME_data_clean <- IHME_data %>%
  filter(grepl(country,location_name)) %>%
  filter(grepl(my_measure,measure_name)) %>%
  mutate(age_name = str_replace(age_name, '<', '0-')) %>%
  mutate(age_name = str_replace(age_name, '\\+', '-85')) %>%
  mutate(age_name = str_remove(age_name, ' .*')) %>% 
  separate_wider_delim(cols = "age_name", delim = "-",names = c("age_lower", "age_upper")) %>%
  mutate_at(c('age_lower', 'age_upper'), as.numeric) %>%
  mutate(across(c('age_lower', 'age_upper'), ~ round(.x/5)*5)) %>%
  mutate(age_upper = ifelse(age_upper==0, 1, age_upper)) %>%
  mutate(age_lower = ifelse(age_upper==5, 1, age_lower)) %>%
  left_join(outcome_map, by = "cause_name") %>%
  mutate(sex = case_when(sex_name == "Male" ~ "m",
                         sex_name == "Female" ~ "f"))


# 1. Select CRF based on outcome, pollutant and measure
# 2. This currently doesn't work for Asthma because there are different CRFs
#    for different age ranges

CRF_lower = crfs[which(crfs$outcome == my_outcome & crfs$pollutant == pollutant & crfs$measure == my_measure), "ageLower"]
CRF_upper = crfs[which(crfs$outcome == my_outcome & crfs$pollutant == pollutant & crfs$measure == my_measure), "ageUpper"]

# the names of the layers have the information about the age ranges
# extract this and put it into columns
# the CRF age ranges don't match whole age bands in the raster data
# calculate the proportion of overlap for layers that are included so we can interpolate

pop_rate_prop_df <- pop_rasters_names %>%
  mutate(layer_name = layers) %>%
  separate_wider_delim(cols = "layers", delim = "_",names = c("country", "sex", "age_lower", "year","WHO","adj")) %>%
  mutate(age_lower = as.numeric(age_lower)) %>%
  mutate(age_upper = case_when(age_lower == 0 ~ 1,
                               age_lower == 1 ~ 5,
                               age_lower >= 5 ~ age_lower + 5)) %>%
  rowwise() %>%
  mutate(proportion = max(0, min(age_upper, CRF_upper) - max(CRF_lower, age_lower))/(age_upper-age_lower)) %>%
  left_join(IHME_data_clean[which(IHME_data_clean$outcome == my_outcome),], join_by("sex"=="sex", "age_lower" == "age_lower", "age_upper" == "age_upper")) %>%
  mutate_at(c('val', 'upper' ,'lower'), as.numeric)

#if proportion == 0 then drop the layer for the rest, to reduce computation
# else, scale the population raster by the amount of of overlap (ie proportion)

# drop layers that have zero proportion - ie the CRF is not valid for the age range
pop_rasters_final <- subset(pop_rasters,unlist(pop_rate_prop_df[which(pop_rate_prop_df$proportion > 0),"layer_name"]))

#make a vector of proportions to apply to population layers later
proportions <- pop_rate_prop_df %>%
  filter(proportion>0) %>%
  pull("proportion")

#date stamped path
path <- paste0(getwd(),"/results/", format(Sys.time(), "%F_%H-%M"), "_", pollutant, "_",
               my_outcome_short, "_",  my_measure_short, "_", WHO_target, "_", poll_cap,"/")
if(!dir.exists(file.path(path))){
  dir.create(file.path(path))
}
start.time = Sys.time()


gc()

#Monte Carlo parameters
seed = 42
mc_iters = 500
set.seed(seed)
sigma_conc <- 0.10                     # ~10% systematic pollution error
sigma_pop  <- 0.05                     # ~5% systematic population error

# also need a set of base rates for the different population layers
# again remove the zeros 

inc_base_rates <- pop_rate_prop_df %>%
  filter(proportion>0) %>%
  select(val, lower, upper)

inc_base_rates$se_log_ir <- (log(inc_base_rates$upper) - log(inc_base_rates$lower)) / (2 * 1.96)

#CRF interval read from table

crf <- crfs[crfs$outcome   == my_outcome &
              crfs$pollutant == pollutant &
              crfs$measure   == my_measure, ]

if (nrow(crf) != 1) {
  stop(sprintf("Expected 1 CRF row for %s / %s / %s, found %d",
               my_outcome, my_pollutant, my_measure, nrow(crf)))
}

RR_CRF_hat   <- crf$RR
RR_CRF_lower <- crf$Rrlower
RR_CRF_upper <- crf$Rrupper
RR_interval <- crf$RRInterval

#Relative risks come from regression models (Cox, logistic, Poisson), which estimate the log of the RR. The standard error is symmetric around that log value
se_log  <- (log(RR_CRF_upper) - log(RR_CRF_lower)) / (2 * 1.96)

# --- all draws up front: one value per iteration ---
draws <- tibble(
  rr   = exp(rnorm(mc_iters, log(RR_CRF_hat), se_log)),
  conc = rnorm(mc_iters, 1, sigma_conc),
  pop  = rnorm(mc_iters, 1, sigma_pop),
  base_rates = lapply(seq_len(mc_iters), function(i) {
    exp(rnorm(nrow(inc_base_rates),
              mean = log(inc_base_rates$val),
              sd   = inc_base_rates$se_log_ir))
  })
)

# Override the first row to be the central value for each parameter to compare against previous work

draws$rr[1] = RR_CRF_hat
draws$conc[1] = 1
draws$pop[1] = 1
draws$base_rates[[1]] = inc_base_rates$val

layer_sums = list()
  
  for (j in 1:mc_iters){
  
  pollution_crm_j <- pollution_crm * draws$conc[j]
  RR_CRF_j <- draws$rr[j]
  base_rates_j <- draws$base_rates[[j]]
  
  #If the WHO target would be worse than the baseline (ie an increase in pollution), we set exponent to 0 ie RR=1
  # RR_CRF = exp(beta*10)
  # ln(RR_CRF) = beta * 10
  # (baseline - target)/10 * ln(RR_CRF) = beta * 10 * (baseline - target)/10 = beta *(baseline - target)
  # RR_CRF^(baseline - target)/10 = exp(beta *(baseline - target))
  
  RR_layer = app(pollution_crm_j, function(x) {RR_CRF_j ^ ((ifelse((x-WHO_target)>0, x-WHO_target, 0))/RR_interval)})
  gc()
  
  #This step is the PAF calculation
  RR_layer = (RR_layer-1)/RR_layer
  gc()
  
  # Calculate the AF * population for each gridcell and layer
  # this step is computationally expensive due to the many layers
  multiplier = base_rates_j/100000 * proportions
  
  #population error comes in here as a multiplier
  outcome_cell_layer = pop_rasters_final * draws$pop[j] * RR_layer * multiplier
  
  gc()
  
  names(outcome_cell_layer) = names(pop_rasters_final)
  
  temp_layer_sums <- global(outcome_cell_layer, sum, na.rm=TRUE)
  temp_layer_sums <- temp_layer_sums %>% rownames_to_column(.)
  names(temp_layer_sums)[names(temp_layer_sums) == 'sum'] <- "estimate"
  
  layer_sums[[j]] <- temp_layer_sums
}

layer_sums <- data.frame(do.call('rbind', layer_sums))

# the left joins are to get the baseline incidence rate and population per layer
layer_sums_df <- layer_sums %>%
  left_join(select(pop_rate_prop_df, layer_name, val), join_by("rowname" == "layer_name"), relationship = "many-to-many") %>%
  left_join(population_count, by = "rowname", relationship = "many-to-many") %>%
  rename(., population = sum, baseline_inc = val) %>%
  separate_wider_delim(cols = "rowname", delim = "_",names = c("country", "sex", "age_lower", "year","UN","adj"))%>%
  mutate(outcome = my_outcome, pollutant = pollutant, scenario = WHO_target, measure = my_measure) %>%
  select(-one_of("year","UN","adj")) %>%
  relocate(c("outcome", "pollutant", "scenario", "measure"), .after = "age_lower")

results <- layer_sums_df
end.time = Sys.time()

write.csv(results, file=paste0(path, pollutant, "_", my_outcome_short, "_",  my_measure_short, "_", WHO_target,"_", poll_cap, ".csv"), row.names = FALSE)

#save metadata
out_string <- paste0("pollutant = ", pollutant, "\n",
                     "poll_cap = ", poll_cap, "\n",
                     "my_outcome = ", my_outcome, "\n",
                     "my_measure = ", my_measure, "\n",
                     "RR_interval = ", RR_interval, "\n",
                     "WHO_target = ", WHO_target, "\n",
                     "mc_iters = ", mc_iters, "\n",
                     "seed = ", seed, "\n",
                     #"region = ", region, "\n",
                     #"codes = ", paste(codes, collapse = ", "), "\n",
                     "last complete = ", country, "\n",
                     "start = ", start.time, "\n",
                     "end = ", end.time, "\n",
                     "time diff = ", end.time-start.time
)
sink(paste0(path, pollutant, "_", my_outcome_short, "_",  my_measure_short, "_", WHO_target,"_", poll_cap, ".txt"))
cat(out_string)
sink()
write.table(crfs,paste0(path, "crfs.txt"), sep=",")


#save draws
saveRDS(draws, paste0(path,pollutant, "_", my_outcome_short, "_",  my_measure_short, "_", WHO_target,"_", poll_cap, "_draws.rds"))

# check convergence

results <- read.csv(file = "/rds/user/trpb2/hpc-work/ODA_Gambia/results/2026-11-27_13-35_NO2_IHD_i_10_cap/NO2_IHD_i_10_cap.csv")

to_check <- results[results$sex == 'f'& results$age_lower == 50,]
to_check_means <- c()
for (i in 1:nrow(to_check)){
  
  to_check_means[i] <- mean(to_check[1:i, ]$estimate)
}
