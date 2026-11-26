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
#WHO_target = 10
WHO_target = 20

#agg_1km = TRUE
agg_1km = FALSE

#choose lowerCI, estimate, upperCI or all
estimate_or_CI = c("estimate", "lowerCI", "upperCI")
#estimate_or_CI = "estimate"
#estimate_or_CI = "lowerCI"
#estimate_or_CI = "upperCI"


codes = c('GMB')
#codes = c('AFG', 'ALB', 'DZA')
#codes = c( 'MLI', 'MHL', 'MRT', 'MUS', 'MEX', 'FSM', 'MDA', 'MNG', 'MNE', 'MAR', 'MOZ', 'MMR', 'NAM', 'NRU', 'NPL', 'NIC', 'NER', 'NGA', 'NIU', 'MKD', 'PAK', 'PLW', 'PAN', 'PNG', 'PRY', 'PER', 'PHL', 'RWA', 'LCA', 'VCT', 'WSM', 'STP', 'SEN', 'SRB', 'SLE', 'SLB', 'SOM', 'ZAF', 'SSD', 'LKA', 'SDN', 'SUR', 'SYR', 'TJK', 'TZA', 'THA', 'TLS', 'TGO', 'TKL', 'TON', 'TUN', 'TUR', 'TKM', 'TUV', 'UGA', 'UKR', 'UZB', 'VUT', 'VEN', 'VNM', 'YEM', 'ZMB', 'ZWE')

# 4 works for 2 icelake cores
# x works for 4
num_cores = 2
#num_cores = 26
mem_per_core = 3.2
mem_frac = 0.6
terraOptions(memmax=num_cores*mem_per_core)
terraOptions(tempdir="/rds/user/trpb2/hpc-work/air_pollution/tmp")
terraOptions(memfrac = mem_frac)

#==========================================
# End of settings
# Load reference files

#CRFs
filename = paste(getwd(),"../ODA_LMIC_pollution/data/All_CRFs.csv", sep="")
crfs <- read.csv2(filename, sep = ",") %>%
  mutate(across(c('RR', 'Rrlower', 'Rrupper', 'RRInterval', 'ageLower',
                  'ageUpper', 'lowerPoll', 'upperPoll'), as.numeric))

#Population counts generated from summing rasters
filename = paste(getwd(),"../ODA_LMIC_pollution/data/population_count.csv", sep="")
population_count <- read.csv2(filename, sep = ",")

#outcome incidence rate data from IHME

filename = paste(getwd(),"../ODA_LMIC_pollution/data/IHME-rates.csv", sep="")
IHME_data <- read.csv2(filename, sep = ",")
IHME_data <- IHME_data %>%
  select(-measure_id, -location_id, -sex_id, -age_id, -cause_id, -metric_id)

# Country names to codes
# This was manually created from this file https://hub.worldpop.org/resources/docs/national_boundaries/global-input-population-data-summary.xlsx
# The work was done in data/ountry_map_master.xslx
filename = paste(getwd(),"../ODA_LMIC_pollution/data/country_map.csv", sep="")
country_map <- read.csv2(filename, sep = ",")


# convert IHME country names to the codes

IHME_data <- IHME_data %>%
  left_join(country_map, by = c("location_name" = "IHME_fixed")) %>%
  mutate(location_name = ISO) %>%
  select(-WorldPop_fixed, -OECD, -ISO) %>%
  filter(!is.na(location_name), age_name!="2-4 years") # important to remove 2-4 as not used later and causes duplication of the 1-5 age group

# simple file to map outcome terminology to simpler version

outcome_map <- read.csv2(paste(getwd(),"../ODA_LMIC_pollution/data/outcome_map.csv", sep=""), sep = ",")


#age structures path

if (agg_1km==TRUE){
  base_path = paste0(getwd(),"../ODA_LMIC_pollution/data/pop-data-agg-new/")
} else if (agg_1km==FALSE){
  base_path = paste0(getwd(),"../ODA_LMIC_pollution/data/pop-data/")
}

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


#initial empty df
results <- data.frame()
#date stamped path
path <- paste0(getwd(),"/results/", format(Sys.time(), "%F_%H-%M"), "_", pollutant, "_",
               my_outcome_short, "_",  my_measure_short, "_", WHO_target, "_", poll_cap,"/")
if(!dir.exists(file.path(path))){
  dir.create(file.path(path))
}
start.time = Sys.time()
}

gc()

#load the pollution data and population data

if (pollutant == "pm2.5"){
  poll_path = paste(getwd(),'/data/pollutants/2022_PM2.5_Global.tif', sep="")
  pollution_data <- rast(poll_path)
  names(pollution_data) = "pm2.5"
} else if (pollutant == "NO2") {
  if (agg_1km==TRUE){
    poll_path = paste0(getwd(),'/data/pollutants/GlobalNO2LUR_2020/GlobalNO2LUR_2020_1km.tif')
  } else if (agg_1km==FALSE){
    poll_path = paste0(getwd(),'/data/pollutants/GlobalNO2LUR_2020/GlobalNO2LUR_2020.tif')
  }
  pollution_data <- rast(poll_path)
  names(pollution_data) = "NO2"
} else { print("you must choose a pollutant")}

country = codes[i]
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


