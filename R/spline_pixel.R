#' Spline interpolation for a vector. 
#' 
#' Allows for setting a max gap and NA proportion for the vector. These can be helpful to not predict time-series values in very data-spare pixels 
#' Also allows for clamping minimum and maximum values if the user has an idea of what values should be considered the minimum and maximum reasonable value.
#'
#' NOTE: 
#' Literature: 
#' @param y numeric vector. Time series for spline interpolation
#' @param maxVal Numeric (defaults to NULL). Maximum value allowed for interpolation
#' @param minVal Numeric (defaults to NULL). Minimum value allowed for interpolation
#' @param max_gap numeric (defaults to 5). Length of consecutive NA in the vector before interpolation to return the vector directly.
#' @param max_NA_prop proportion (defaults to 0.5). Proportion of NA in the vector before interpolation to return vector direclty.
#' @export
#' @returns Numeric vector. Predicted time series
#' @examples
#' t <- 1:12
#' y <- 0.5 + 0.25 * sin(2 * pi * (t - 3) / 12)
#' y[c(5, 6)] <- NA
#' spline_pixel(y, max_gap = 5, max_NA_prop = 0.5, minVal = 0, maxVal = 1)

############ smooth spline #############
spline_pixel <- function(y, max_gap = 5, max_NA_prop = 0.5, maxVal = NULL, minVal = NULL){
  
  valid_mask <- !is.na(y) #which values are present?
  n <- length(y)
  if(sum(valid_mask) < 1){return(y)} 
  if(sum(valid_mask)/n < max_NA_prop){return(y)}
  rle <- rle(valid_mask)
  gaps <- rle$lengths[rle$values==FALSE]
  if(length(gaps) > 0 && any(gaps > max_gap)){return(y)}
  
  #Time series steps
  t <- seq_along(y)

  #fit the spline.
  fit <- tryCatch({
    stats::smooth.spline(
    x = t[valid_mask], #drop values that are not valid
    y = y[valid_mask]
  )
    }, error = function(e) {return(NULL)})
  
  # Return NAs if spline fitting still fails (e.g., duplicate/identical x points)
  if (is.null(fit)) {
    return(rep(NA, length(y)))
  }
  
  predictions <- stats::predict(fit, t)$y #make predictions
  
  #clamp
  if(!is.null(maxVal)){predictions[predictions > maxVal] <- maxVal}
  if(!is.null(minVal)){predictions[predictions < minVal] <- minVal}
  
  # Return the smoothed time series
  return(predictions)
  
  
} 
