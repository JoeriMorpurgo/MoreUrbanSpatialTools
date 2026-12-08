#' Assigns time to the OpenEo spatRaster stack.
#' 
#' Uses the naming scheme from OpenEO to assign a date/time to the time() slot for terra objects. Only applies to spatRaster Stacks. 
#'
#' @param rastStack terra raster stack from openEO. 
#' @export
#' @returns Input stack with time assigned from the names of the stack via the terra::time() function. 
#' @examples
#' library(terra)
#' stack <- terra::rast(nrows = 5,ncols = 5,nlyrs = 4,vals = runif(5 * 5 * 4))
#' days <- c(0, 31, 59, 365)
#' names(stack) <- paste0("var_t=", days)
#' stack_dated <- assign_time_stack(stack)
#' terra::time(stack_dated)


assign_time_stack <- function(rastStack){

days_since_1990 <- as.numeric(gsub("var_t=", "", names(rastStack)))
raster_dates <- as.Date("1990-01-01") + days_since_1990
terra::time(rastStack) <- raster_dates

return(rastStack)

}