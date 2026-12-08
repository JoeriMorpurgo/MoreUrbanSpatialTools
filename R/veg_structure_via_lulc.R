#' Generates a classified height map based on LULC from OSM/OHSOME data.
#'
#' NOTE: 
#' Literature: 
#' @param lulc_map spatVector object from Terra. Should contain classes that relate to a CUGIC height class.
#' @param alternative_lookup dataframe. A dataframe that functions as a lookup-table, where the first column contains the names of the classes of your lulc_map and the second column contains the names of the CUGIC height classes (grass, shrub or wooded). 
#' @export
#' @returns A terra spatVector that has re-assigned land-use/land-cover names to link to the CUGIC classification
#' @examples
#' library(terra)
#'
#' # Standard MUST LULC map aligned with lulc_info$Value -> lulc_info$CUGIC.height
#' p1 <- terra::as.polygons(terra::ext(0, 1, 0, 1), crs = "EPSG:28992")
#' p2 <- terra::as.polygons(terra::ext(1, 2, 0, 1), crs = "EPSG:28992")
#' p3 <- terra::as.polygons(terra::ext(0, 1, 1, 2), crs = "EPSG:28992")
#' lulc_std <- rbind(p1, p2, p3)
#' lulc_std$lulc <- c("farmland", "vineyard", "forest")
#'
#' h_std <- veg_structure_via_lulc(lulc_std)
#' h_std
#'
#' # Alternative user-defined LULC map with a custom lookup table
#' lulc_custom <- terra::as.polygons(terra::ext(0, 2, 0, 2), crs = "EPSG:28992")
#' lulc_custom$lulc <- "custom_woodland"
#'
#' alt_lookup <- data.frame(
#'   from = c("custom_woodland", "custom_scrub", "custom_lawn"),
#'   to = c("wooded", "shrub", "grass"),
#'   stringsAsFactors = FALSE
#' )
#'
#' h_custom <- veg_structure_via_lulc(lulc_custom, alternative_lookup = alt_lookup)
#' h_custom

veg_structure_via_lulc <- function(lulc_map,
                                   alternative_lookup = NULL) {
  if(is.null(alternative_lookup)){
    #standard LULC lookup via CUGIC method
    lookup <- data.frame(
      old = lulc_info$Value,
      new = lulc_info$CUGIC.height
    )
  } else {
    #alternative option provided by the user.
    lookup <- alternative_lookup
    colnames(lookup) <- c("old", "new")
  }
  
  #reclassify based on vegetation structure names by LULC map.
  lulc_map$CUGIC_height <- lookup$new[match(lulc_map$lulc, lookup$old)]
  
  #extract it as a seperate map.
  heightmap <- lulc_map["CUGIC_height"]

  return(heightmap)  
}
