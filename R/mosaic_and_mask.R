#' Mosaic and mask overlapping GeoTIFFs to an AOI
#'
#' Checks `.tif` files in a directory for overlap with an area of interest
#' (AOI), crops and masks overlapping rasters, mosaics them into a single
#' `SpatRaster`, and writes the result to disk.
#' #' NOTE: 
#' Literature: 
#' @param raster_dir Character. Path to directory containing `.tif` files.
#' @param aoi_file Character. Path to a vector file readable by [terra::vect()].
#' @param out_file Character. Output path for the mosaicked and masked GeoTIFF
#'   (default `"mosaic_masked.tif"`).
#' @export
#' @returns A `SpatRaster` mosaicked and masked to the AOI.
#' @examples
#' library(terra)
#'
#' ras_dir <- tempfile("rasters_")
#' dir.create(ras_dir)
#'
#' r1 <- terra::rast(
#'   nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
#'   crs = "EPSG:28992", vals = 1:16
#' )
#' r2 <- terra::rast(
#'   nrows = 4, ncols = 4, xmin = 4, xmax = 8, ymin = 0, ymax = 4,
#'   crs = "EPSG:28992", vals = 17:32
#' )
#' terra::writeRaster(r1, file.path(ras_dir, "r1.tif"), overwrite = TRUE)
#' terra::writeRaster(r2, file.path(ras_dir, "r2.tif"), overwrite = TRUE)
#'
#' aoi <- terra::as.polygons(terra::ext(2, 6, 1, 3), crs = "EPSG:28992")
#' aoi_path <- tempfile(fileext = ".gpkg")
#' terra::writeVector(aoi, aoi_path, overwrite = TRUE)
#'
#' out_path <- tempfile(fileext = ".tif")
#' res <- mosaic_and_mask(ras_dir, aoi_path, out_file = out_path)
#' res

mosaic_and_mask <- function(raster_dir, aoi_file, out_file = "mosaic_masked.tif") {
  
  cat("Reading AOI...")
  aoi <- terra::vect(aoi_file)
  
  cat("Listing rasters...")
  ras_files <- list.files(raster_dir, pattern = "\\.tif$", full.names = TRUE)
  
  if (length(ras_files) == 0) {
    stop("No .tif files found in the directory.")
  }
  
  cat(length(ras_files), "rasters found. Checking overlaps with AOI..")
  
  pb <- utils::txtProgressBar(min = 0, max = length(ras_files), style = 3)
  masked_list <- list()
  
  for (i in seq_along(ras_files)) {
    r <- terra::rast(ras_files[i])
    r_ext_poly <- terra::as.polygons(terra::ext(r), crs = terra::crs(r))
    
    if (terra::relate(r_ext_poly, aoi, "intersects")) {
      # Crop and mask *before* storing
      cropped <- terra::crop(r, aoi)
      masked <- terra::mask(cropped, aoi)
      masked_list[[length(masked_list) + 1]] <- masked
    }
    utils::setTxtProgressBar(pb, i)
  }
  close(pb)
  
  if (length(masked_list) == 0) {
    stop("No rasters overlap with the AOI.")
  }
  
  cat(length(masked_list), "rasters will be mosaicked...")
  mos <- do.call(terra::mosaic, masked_list)
  
  cat("Saving output to:", out_file)
  terra::writeRaster(mos, out_file, overwrite = TRUE)

  return(mos)
}
