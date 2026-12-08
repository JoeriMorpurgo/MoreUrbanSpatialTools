#' Build Digital Height Model from terrain and surface models
#'
#' This function takes raster digital terrain models and digital surface models to calculate the digital height model. 
#' This reflects the height from the ground to a surface above it. NA values from the digital terrain model will be bilinearly interpolated based on a 3x3 grid.
#' @param dtm raster. Digital terrain model
#' @param dsm raster. Digital surface model
#' @export
#' @returns A terra spatRast Digitial Height Model based on the difference between the digital terrain model and the digital surface model. Missing cells are interatively estimated via the focal function from terra.
#' @examples
#' library(terra)
#' dtm <- terra::rast(nrows = 5, ncols = 5, vals = c(rep(1, 12), NA, rep(1, 12)))
#' dsm <- terra::rast(nrows = 5, ncols = 5, vals = 6)
#' dhm <- build_dhm(dtm, dsm)


#Function to calc DHM
build_dhm <- function(dtm, dsm) {

  #resample if needed
  if (!terra::compareGeom(dtm, dsm, stopOnError = FALSE)) { 
    dsm <- terra::resample(dsm, dtm, method = "bilinear")
  }
  
  # Interpolate NAs in DTM
  if (anyNA(terra::values(dtm))) { #interpolate the NA's
    mask_na <- is.na(dtm)
    dtm_filled <- terra::focal(dtm, w = 3, fun = mean, na.policy = "only", na.rm = TRUE)
    dtm[mask_na] <- dtm_filled[mask_na]
  }
  
  dhm <- dsm - dtm #estimate DHM
  
  #provide dhm
  return(dhm)
}
