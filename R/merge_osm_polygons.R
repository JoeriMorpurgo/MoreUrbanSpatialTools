#' Combine OSM polygon and multipolygon features into one `sf` object
#'
#' Extracts `osm_polygons` and `osm_multipolygons` from an `osmdata` object,
#' aligns their shared attribute columns, and combines them with [dplyr::bind_rows()].
#' NOTE: 
#' Literature: 
#' @param osmdata_obj An `osmdata` list object containing `osm_polygons` and/or `osm_multipolygons`.
#' @export
#' @returns A combined `sf` object, or `NULL` if neither polygon slot is present.
#' @examples
#' library(sf)
#'
#' p1 <- sf::st_sf(
#'   osm_id = "1",
#'   name = "Park A",
#'   geometry = sf::st_sfc(sf::st_polygon(list(matrix(
#'     c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
#'     ncol = 2, byrow = TRUE
#'   ))))
#' )
#' mp1 <- sf::st_sf(
#'   osm_id = "2",
#'   extra_col = "only_multi",
#'   geometry = sf::st_sfc(sf::st_multipolygon(list(list(matrix(
#'     c(2, 2, 3, 2, 3, 3, 2, 3, 2, 2),
#'     ncol = 2, byrow = TRUE
#'   )))))
#' )
#'
#' osm_mock <- list(osm_polygons = p1, osm_multipolygons = mp1)
#' merged <- merge_osm_polygons(osm_mock)
#' merged

########### merge_osm_polygons ##################
merge_osm_polygons <- function(osmdata_obj) {
  poly <- osmdata_obj$osm_polygons
  multipoly <- osmdata_obj$osm_multipolygons
  
  # If both are missing, return NULL
  if (is.null(poly) && is.null(multipoly)) return(NULL)
  
  # If only one is present, return it
  if (is.null(poly)) return(multipoly)
  if (is.null(multipoly)) return(poly)
  
  # Find common columns to avoid bind_rows() errors
  common_cols <- base::intersect(names(poly), names(multipoly))
  
  poly <- poly[, common_cols]
  multipoly <- multipoly[, common_cols]
  
  # Combine both as an sf object
  dplyr::bind_rows(poly, multipoly)
}
