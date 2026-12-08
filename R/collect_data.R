#' Collect multi-year remote sensing, LULC, and vegetation structure data
#'
#' Annual data retrieval across a specified date range for a city
#' by querying OSM municipal boundaries, Copernicus openEO spectral indicators
#' (Sentinel-2 and/or Landsat), Ohsome historical LULC data, and derives CUGIC
#' vegetation structure (or Dutch AHN elevation/height data when applicable),
#' writing outputs under MUST_downloaded_data/<city_name>.
#' 
#' NOTE: 
#' Literature: 
#' @param city_name Character. City and country formatted as "City, Country" (e.g., "The Hague, Netherlands").
#' @param path path Character. Directory path used as the working root where MUST_downloaded_data/ is created and populated.
#' @param method Character. Temporal aggregation method passed to
#'   get_data_openeo(), such as "max", "90th", "median",
#'   "monthly_max", "monthly_90th", "monthly_median", or "none".
#' @param indicators Character vector. One or more indicators to retrieve:
#'   "NDVI", "MSAVI", "EVI", "NDWI" (via Sentinel-2), and/or "LST"
#'   (via Landsat).
#' @param lulc Logical. If TRUE, retrieves historical LULC polygons from
#'   Ohsome for each annual step (default TRUE).
#' @param AHN Logical. If TRUE and city_name matches "Netherland",
#'   fetches Dutch AHN data via get_data_ahn() instead of deriving structure
#'   solely from LULC (default FALSE).
#' @param startdate Character. Start date in "YYYY-MM-DD" format (default "2017-01-01").
#' @param enddate Character or Date. End date in "YYYY-MM-DD" format (default Sys.Date()).
#' @returns NULL invisibly; writes downloaded and derived datasets into MUST_downloaded_data/<city_name>/ under path.
#' @export
#' @examples
#' \dontrun{
#' collect_data(
#'   city_name = "The Hague, Netherlands",
#'   path = tempdir(),
#'   indicators = c("NDVI", "LST"),
#'   lulc = TRUE,
#'   method = "median",
#'   startdate = "2022-01-01",
#'   enddate = "2023-01-01",
#'   AHN = FALSE
#' )
#' }

collect_data <- function(city_name,
                         path,
                         indicators, 
                         lulc = T,
                         method, #max, 90th, median, monthly_max, monthly_90th, median_90th or none.
                         startdate = "2017-01-01",
                         enddate = Sys.Date(), 
                         AHN = F){

  
  
#to revert the WD after function  
originalPath <- getwd()  
#set WD for this function
if(getwd()!=path){setwd(path)}

#temporal selection of  data
years_diff <- seq(lubridate::year(enddate)-lubridate::year(startdate))
steps <- seq_len(max(1, years_diff))-1
is_same_year <- (lubridate::year(startdate) == lubridate::year(enddate))

for(timestep in steps) { #steps depend on startdate and enddate

  #start and end time
  startdate_time <- as.character(as.POSIXct(startdate)+lubridate::years(timestep))
  enddate_time <- as.character(as.POSIXct(startdate)+lubridate::years(timestep+1))
    
  #request municipal border
  print(paste0("Retrieving municipal border for ",city_name, " in year ", startdate_time))
  municipal_border <- get_municipal_border(city_name = city_name,
                                           date = startdate_time)
  
  
      ##sentinel2 data retrieval
      #indicator subselection for s2
      sen2RSoptions <- c("NDVI","MSAVI","NDWI", "EVI") #indicator options currently in get_data_openeo
      sen2RS <- sen2RSoptions[sen2RSoptions %in% indicators] #pick the one from indicators
  
      print(paste0("Retrieving RS S2 data for ",city_name, " in year ", startdate_time))
      for (RS in sen2RS) {
        get_data_openeo(municipal_border,
                        city_name = city_name,
                        startdate = if(is_same_year){startdate} else {startdate_time},
                        enddate = if(is_same_year){enddate} else{enddate_time},
                        satellite = "sentinel2",
                        indicator = RS,
                        method = method,
                        cloud_threshold = 50)
      }
  
      #landsat data retrieval
      if("LST" %in% indicators){ #if LST is in the indicators request, fetch it.
      get_data_openeo(municipal_border,
                      city_name = city_name,
                      startdate = if(is_same_year){startdate} else {startdate_time},
                      enddate = if(is_same_year){enddate} else{enddate_time},
                      satellite = "landsat",
                      indicator = "LST",
                      method = method,
                      cloud_threshold = 50)
      }
      
      #get LULC data
      if(lulc == T){ #should we fetch LULC data?
      print(paste0("Retrieving LULC data for ",city_name, " in year ", startdate_time))
      lulcFetch <- get_lulc_ohsome(aoi = city_name,
                              date = startdate_time)
      }
      
      #get veg structure data
      print(paste0("Calculcating vegetation structure ",city_name, " in year ", startdate_time))
      if(stringr::str_detect(city_name, "Netherland") & AHN == T){
        get_data_ahn(city_name = city_name, date = startdate_time)}else{veg_structure_via_lulc(lulc_map = lulcFetch)}
        }

#revert WD
setwd(originalPath)

print(paste0("Data retrievel is done for ", city_name, " at ", date()))

}
