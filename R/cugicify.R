#' Make the Consolidated Urban Green Infrastructure Classification
#'
#' This function take in a ndvi map and classified height maps and combines to map the CUGIC. 
#' NOTE: 
#' Literature: CUGIC: The Consolidated Urban Green Infrastructure Classification for assessing ecosystem services and biodiversity. https://doi.org/10.1016/j.landurbplan.2023.104726
#' @param city_name character. Name of the city for the analysis
#' @param date character. dd-mm-yyyy of the analysis
#' @param veg_coverage raster. Fractional coverage by vegetation or absolute coverage by vegetation.
#' @param veg_structure spatialObject. Indicating vegetation height. Either raster with numeric values OR vector with values ("grass","shrub","wooded").
#' @param lulc SpatVector. Works best with LULC derived via the get_lulc_ohsome() function. SpatVector should contain LULC values in a `lulc` attribute column that relates to `lulc_info$Value` (e.g., `"farmland"`, `"forest"`, `"grass"`, `"industrial"`).
#' @param alternative_lookup data.frame. Optional lookup table overriding `lulc_info`. Its first column is matched against `lulc$lulc` (input values) and its second column supplies the mapped values assigned to `CUGIC_classes`. If omitted, `lulc_info$Value` is mapped to `lulc_info$CUGIC.classes`.
#' @export
#' @returns A terra spatRaster with numbers relating to the CUGIC classification. The first number relates to the vegetation density 1 = <10%, 2 = >10% & <50%, 3 = >50% & < 70%, 4 = >70% and the second number relates to the height of the vegetation with minimum 10% density. 0 = No height classified, 1 = grass, 2 = shrub, 3 = wooded, 4 = grass & shrub, 5 = grass & wooded, 6 = shrub & wooded, 7 = grass & shrub & wooded. For example, 42 = >70% shrubland.
#' @examples
#' \dontrun{
#' library(terra)
#'
#' # Example 1: Default mapping using lulc_info$Value -> lulc_info$CUGIC.classes
#' veg_cov <- terra::rast(
#'   nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
#'   crs = "EPSG:28992", vals = runif(16)
#' )
#' veg_hgt <- terra::rast(
#'   nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
#'   crs = "EPSG:28992", vals = c(0.4, 2.5, 8.0, 0.2)
#' )
#' lulc_v <- terra::as.polygons(terra::ext(0, 4, 0, 4), crs = "EPSG:28992")
#' lulc_v$lulc <- "farmland"
#' cugicify("TheHague", "2023-06-15", veg_cov, veg_hgt, lulc_v)
#'
#' # Example 2: Custom alternative_lookup (e.g., mapping lulc_info$Value to CUGIC_number)
#' lulc_v$lulc <- c("forest", "industrial")
#' alt_lookup <- data.frame(
#'   Value = lulc_info$Value,
#'   CUGIC_number = lulc_info$CUGIC_number
#' )
#' cugicify(
#'   city_name = "TheHague",
#'   date = "2023-06-15",
#'   veg_coverage = veg_cov,
#'   veg_structure = veg_hgt,
#'   lulc = lulc_v,
#'   alternative_lookup = alt_lookup
#' )
#' }

cugicify <- function(city_name, date,
                     veg_coverage, veg_structure, lulc,
                     alternative_lookup = NULL) {

year <- format(as.Date(date),"%Y")
  
#Check if we already have this data downloaded
pre_download_check_result <- pre_download_check(city_name = city_name,
                                                object = paste0("CUGIC",year))
if(is.null(pre_download_check_result)){ #if there is no file already, run the code.
  

#prep vegetation coverage
#back transform absolute values
  if(any(terra::values(veg_coverage) > 1)){
  cell_area <- prod(terra::res(veg_coverage))
  
  veg_coverage <- veg_coverage / cell_area

}

#account for some small rounding error possible.
veg_coverage[veg_coverage > 1] <- 1



#prep vegation structure
veg_structure <- terra::project(veg_structure, terra::crs(veg_coverage))
if(methods::is(veg_structure, "SpatRaster")){ #if dhm
  grass  <- veg_structure <= 1
  grass <- as.numeric(grass)
  grass <- terra::resample(grass, veg_coverage) #asess propotional grass cov.
  shrub  <- veg_structure > 1 & veg_structure <= 5
  shrub <- as.numeric(shrub)
  shrub <- terra::resample(shrub, veg_coverage)
  wooded <- veg_structure > 5
  wooded <- as.numeric(wooded)
  wooded <- terra::resample(wooded, veg_coverage)
}

if(methods::is(veg_structure, "SpatVector")){ #if from lulc
  veg_r <- terra::project(veg_structure, veg_coverage)
  veg_r <- terra::rasterize(veg_r, veg_coverage, field="CUGIC_height") #might need to be flipped?
  
  #individual maps
  grass <- veg_r == "grass"
  grass <- as.numeric(grass)
  shrub <- veg_r == "shrub"
  shrub <- as.numeric(shrub)
  wooded <- veg_r == "wooded"
  wooded <- as.numeric(wooded)
}


#Classifying vegetation structure
veg_stack <- c(veg_coverage, grass, shrub, wooded)
names(veg_stack) <- c(
  "coverage",
  "grass",
  "shrub",
  "wooded"
)

#function to classify
cugic_fun <- function(cover, grass, shrub, wooded) {

  # Initialize output with 0 (No Vegetation/Other)
  out <- rep(NA, length(cover))
  
  # --- Step A: Identify Height Type ---
  g <- grass > 0.1  # < 1m
  s <- shrub > 0.1  # 1-5m
  w <- wooded > 0.1  # > 5m
  
  # Logic for Height Classes
  h_type <- rep(0, length(cover))
  h_type[!g & !s & !w] <- 0 #unclassified height
  h_type[g & !s & !w] <- 1 #grass
  h_type[!g & s & !w] <- 2 #shrub
  h_type[!g & !s & w] <- 3 #wooded
  h_type[g & s & !w]  <- 4 #grass & shrub
  h_type[g & !s & w]  <- 5 #grass & wooded
  h_type[!g & s & w]  <- 6 #shrub and wooded
  h_type[g & s & w]   <- 7 #All
  
  # --- Step B: Identify Coverage Class ---
  # 10: Dense (>70%), 20: Closed (50-70%), 30: Open (10-50%), 40: Sparse (<10%)
  c_type <- rep(0, length(cover))
  c_type[cover > 0.7]                <- 40
  c_type[cover > 0.5 & cover <= 0.7]   <- 30
  c_type[cover > 0.1 & cover <= 0.5]   <- 20
  c_type[cover <= 0.1]               <- 10
  
  # --- Step C: Combine into unique IDs ---
  # Example: 11 = Dense Grassland, 43 = Sparse Forest
  # Valid only if a coverage class 
  valid <- !is.na(cover) & cover > 0
  out[valid] <- c_type[valid] + h_type[valid]
  
  return(out)
  
}

#run the function
cugic <- terra::lapp(veg_stack, fun = cugic_fun)
levels(cugic) <- lookuptable_veg_struc
names(cugic) <- "veg_struc_"


#prep lulc 
if(is.null(alternative_lookup)){
  lookup <- data.frame(
    old = lulc_info$Value,
    new = lulc_info$CUGIC.classes
  )
}else{
  lookup <- alternative_lookup
  colnames(lookup) <- c("old", "new")
}

lulc$CUGIC_classes <- lookup$new[match(lulc$lulc, lookup$old)]

cugic_class_vect <- lulc["CUGIC_classes"]
cugic_class_vect <- terra::project(cugic_class_vect, veg_coverage)
cugic_class_raster <- terra::rasterize(cugic_class_vect, veg_coverage, field="CUGIC_classes")

cugic <- c(cugic, cugic_class_raster)
names(cugic) <- paste0(names(cugic), year)

#save the raster
terra::writeRaster(cugic, filename = paste0("MUST_downloaded_data/",city_name,"/CUGIC",year,".tif"))

    return(cugic) #return to the environment
  }
else{return(pre_download_check_result)}
}
