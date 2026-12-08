#' Retrieves raster files, equalises extent and stacks
#'
#' This function takes a list of raster file path and equalises their extent. After it stacks the rasters.
#' NOTE: 
#' Literature: 
#' @param rasterFiles path to raster files.
#' @export
#' @returns A terra spatRaster stack
#' @examples
#' library(terra)
#'
#' f1 <- tempfile(fileext = ".tif")
#' f2 <- tempfile(fileext = ".tif")
#'
#' r1 <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0,
#'  ymax = 2, crs = "EPSG:28992", vals = 1:4)
#' r2 <- terra::rast(nrows = 2, ncols = 2, xmin = 1, xmax = 3, ymin = 0,
#'  ymax = 2, crs = "EPSG:28992", vals = 5:8)
#'
#' terra::writeRaster(r1, f1, overwrite = TRUE)
#' terra::writeRaster(r2, f2, overwrite = TRUE)
#'
#' stacked <- stack_rasters_equalise_extent(c(f1, f2))
#' stacked 

#################### stack_rasters_equalise_extent() ##########
stack_rasters_equalise_extent <- function(rasterFiles) {
  
  # Load all rasters
  rasters <- lapply(rasterFiles, terra::rast)
  
  # Check that CRS are the same
  crs_list <- sapply(rasters, terra::crs)
  if (length(terra::unique(crs_list)) > 1) {
    stop("Not all rasters have the same CRS.")
  }
  
  # Find the largest extent
  all_extents <- lapply(rasters, terra::ext)
  combined_extent <- Reduce(terra::union, all_extents)
  
  # Pad each raster to match the largest extent
  padded_rasters <- lapply(rasters, function(r) {
    ext_r <- terra::ext(r)
    if (!ext_r == combined_extent) {
      terra::extend(r, combined_extent)
    } else {
      r
    }
  })
  
  # Stack the padded rasters
  raster_stack <- terra::rast(padded_rasters)
  return(raster_stack)
  
}