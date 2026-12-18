#' Retrieve current or historic municipal border 
#'
#' Retrieves the municipal border for either current time (Open Street Maps) or historic (Ohsome). Iteratively checks lower administrative levels if no data is found at level 8.
#' NOTE: limited to annual temporal resolution
#' Literature: 
#' @param city_name character value. name of a city to retrieve the bbox for.
#' @param date Numeric year. Which year to retrieve data from Ohsome. Retrieves data for the 1st of January.
#' @export
#' @returns A sf vector representing the municipal adminstrative border. A .RDS file is saved in the working directory under MUST_downloaded_data/city_name/municipal_border_year
#' @examples
#' \dontrun{
#' border <- get_municipal_border(
#'   city_name = "The Hague, Netherlands",
#'   date = "2022-01-01"
#' )
#' print(border)
#' }


############################ get_municipal_border #################
get_municipal_border <- function(city_name,
                                 date = NULL) {

#date to year  transformation
year <- ISOdate(date,1,1)  
dateYear <- lubridate::year(year)
    
#Check if we already have this data downloaded
pre_download_check_result <- pre_download_check(city_name = city_name,
                                                object = paste0("municipal_border_",dateYear))
if(is.null(pre_download_check_result)){ #if there is no file already, run the code.  
  
  

    
          #bbox
          city_bbox <- MUST::get_municipal_bbox(city_name)
          city_bbox <- sf::st_simplify(city_bbox, dTolerance = 0.1, preserveTopology = TRUE)
          city_bbox <- sf::st_make_valid(city_bbox)
          Sys.sleep(1)
          
          
          ### V2 OHSOME API REQUEST ###
          payload <- list(
            filter = paste0("boundary=administrative and admin_level in (6,7,8,9,10)"),
            aoi    = as.numeric(sf::st_bbox(city_bbox)),
            time   = year,      # ISO-8601 string, e.g., "2024-01-01"
            clip   = FALSE 
          )
          tmp_parquet <- tempfile(fileext = ".parquet")
          
          message("querying OHSOME v2 for municipal borders")
          resp <- httr2::request("https://api.heigit.org/ohsome-api/v2/extraction/features.parquet") |>
            httr2::req_headers(
                      "Authorization" = get_ohsome_key(), 
                      "Content-Type"  = "application/json"
                    ) |>
            httr2::req_body_json(payload) |>
            httr2::req_retry(max_tries = 1, max_seconds = 180) |>
            httr2::req_perform(path = tmp_parquet)
          
          message("Received border from query.")    
          
          #pull from storage
          res <- arrow::read_parquet(resp$body) #translate to legacy output
          res$geometry <- sf::st_as_sfc(res$geom, crs = 4326)
          res$geom <- NULL
          res <- sf::st_as_sf(res)
          res$tags <- lapply(as.vector(res$tags, mode = "list"), as.data.frame)
          res <- tidyr::unnest(res, cols = "tags")
          res <- res[res$key == "name"| res$key == "name:en"| res$key == "admin_level",]
          

          #Code to select best fit for city.... This is a bit roundabout but OK....
          max_dist = 0
          element <- integer(0)
          city <- sub(",.*", "", city_name)
          
          
          element_names <- res$value #check the names of the found borders
          if(city %in% element_names){ # Is the city name found?
            element <- which(element_names %in% city) # Which idx of found name?
            }else{ #Search similar strings for idx
              while (length(element) == 0 & max_dist < 1) {
                max_dist <- max_dist + 0.05
                element <- agrep(tolower(city), tolower(element_names), max.distance = max_dist, value = F)
              }
              if (length(element) > 1) {
                d <- utils::adist(tolower(city), tolower(element_names[element]))
                element <- element[which.min(d)]
              }
            }

          #Pull the geometry based on the element that matched best
          geometry <- res[element,]
          if(nrow(geometry)>1){geometry <- geometry[which.max(geometry$version),]} #take most recent version if multiple
          
          
          #Fix geometry
          admin_border <- geometry$geometry
          admin_border <- sf::st_sf(geometry = admin_border)
          
  
  #save the result
  base::saveRDS(admin_border,
              file = paste0("MUST_downloaded_data/",city_name,"/municipal_border_",dateYear))
  
  message("Requested border has been returned and saved")
  Sys.sleep(1)
  return(admin_border)
  
}
else
{
  return(pre_download_check_result)
  }
  
}
