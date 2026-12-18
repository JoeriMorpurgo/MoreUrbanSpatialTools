#' Fills in the temporally missing layers in a raster stack on monthly basis.
#'
#' @param r A terra SpatRaster object with time information (`terra::time(r)`).
#' @param interval Character. Expected interval between layers in a stack. 
#' Defaults to month, but supports "auto" for automatic detection via minimal difference between steps
#' @export
#' @return A terra spatRaster stack with empty layers for no data at time points when data is fully masked.
#' @examples
#' library(terra)
#' r <- terra::rast(nrows = 2, ncols = 2, nlyrs = 2, vals = 1:8)
#' terra::time(r) <- as.Date(c("2023-01-01", "2023-03-01"))
#' r_filled <- fill_missing_layers(r)
#' terra::time(r_filled)

fill_missing_layers <- function(r, interval = "month") {
  
  # Extract timestamps
  times <- terra::time(r)
  if(all(nchar(times)==4)){times <- paste0(times,"-01-01")}
  existing_times <- as.Date(times)
  
  if (all(is.na(existing_times))) {
    stop("The input SpatRaster has no valid time metadata assigned.")
  }
  
  #sorting the time variable so that if they are mixed up they are correct again
  existing_times <- sort(existing_times)
  
  if (interval == "auto") {
    diffs <- as.numeric(diff(existing_times), units = "days")
    step_days <- if (length(diffs) > 0) min(diffs[diffs > 0], na.rm = TRUE) else 30
    interval <- if (step_days <= 1.5) "day" else if (step_days <= 10) "week" else if (step_days <= 45) "month" else "year"
  }
  
  #retrieve first and final date of the stack
  min_date <- min(existing_times)
  max_date <- max(existing_times)
  
  # Generate full time sequence
  time_sequence <- seq(from = min_date, to = max_date, by = interval)

  # Find where we miss the layers
  match_sequences <- match(format(time_sequence, "%Y-%m"), format(existing_times, "%Y-%m"))
  
  # Make empty baselayer
  blank_layer <- terra::rast(r[[1]], vals = NA)
  
  layer_list <- lapply(match_sequences, function(idx) {
    if (is.na(idx)) {
      return(blank_layer)
    } else {
      return(r[[idx]])
    }
  })
  
  r_full <- terra::rast(layer_list)
  terra::time(r_full) <- time_sequence
  names(r_full) <- paste0(format(time_sequence, "%Y_%m_%d"))
  
  return(r_full)
}
