#' HANTS for a spatRaster stack. 
#' 
#' Frequency should be the frequencies expected in the dataset. E.g. annual cycle would be freq = 1. 
#' Returns an identical stack with interpolated values at the NAs.
#'
#' NOTE: 
#' Literature: Roerink, G. J., Menenti, M., & Verhoef, W. (2000). Reconstructing cloudfree NDVI composites using Fourier analysis of time series. International Journal of Remote Sensing, 21(9), 1911–1917. https://doi.org/10.1080/014311600209814
#' @param stack stack raster Terra. Stack of rasters that need to be interpolated.
#' @param cores Numeric. Number of cores to be used in calculations
#' @param freq Numeric. Number of growth seasons expected
#' @param tolerance Numeric. Numeric distance allowed between the prediction and actual value. If larger than tolerance, the value is rejected.
#' @param max_iter Numeric. Maximum number of iterations for the HANTS algoritm
#' @param max_gap Numeric. Maximum number of consecutive NA to interpolate values for
#' @param max_NA_prop Proportion. Maximum proportion of NA before cancelling HANTS interpolation
#' @export
#' @returns Terra spatRaster
#' @examples
#' \donttest{
#' library(terra)
#'
#' r_list <- lapply(1:6, function(m) {
#'   terra::rast(
#'     nrows = 5, ncols = 5, xmin = 0, xmax = 5, ymin = 0, ymax = 5,
#'     crs = "EPSG:28992",
#'     vals = rep(0.5 + 0.2 * sin(2 * pi * m / 6), 25)
#'   )
#' })
#' s <- terra::rast(r_list)
#' HANTS_stack(s, freq = 1, cores = 1)
#' }

############ HANTS_curve #############
HANTS_stack <- function(stack, cores = 1, freq = 1, max_iter =3, tolerance = 0.1, max_gap = 5, max_NA_prop = 0.5) {
  
  # Check if input is a SpatRaster
  if (!inherits(stack, "SpatRaster")) {
    stop("Input must be a terra SpatRaster.")
  }
  
  # Applies the HANTS algorithm to every pixel.
  smoothed_raster <- terra::app(
    x = stack, 
    fun = HANTS_pixel, 
    cores = cores,
    freq = freq,
    max_iter = max_iter,
    tolerance = tolerance, 
    max_gap = 5, 
    max_NA_prop = 0.5
  )
  
  # Keep the original layer names (dates)
  names(smoothed_raster) <- names(stack)
  
  return(smoothed_raster)
}

