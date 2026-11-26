#Crop, resample and mask the pollution data to the population data
#slow but not too bad

crop_resample_mask <- function (pollution, population, resample = "average") {
  #function to constrain and remap the pollution data to the population data
  #just use one of the populations layers
  # the layers all have NAs (ie no population) in the same place so it doesn't matter which one is used
  # if they had NAs in different places then we would need to find all the cells that were not NA across all layers and use that
  # Use snap out to capture partial pollution data
  poll_crop <- crop(pollution, population[[1]], snap = 'out')
  poll_resamp <- resample(poll_crop, population[[1]], resample)
  poll_masked <- mask(poll_resamp, population[[1]])
  return(poll_masked)
}