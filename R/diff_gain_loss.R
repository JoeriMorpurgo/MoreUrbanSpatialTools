#' Map the gains and losses over a time series stack
#'
#' Takes a raster stack, representing a time-series, to calculate the loss and gains per step in the time series.
#' It does so by calculating the difference per time step and creates a stack of differences, gains or losses in separate stacks.
#' NOTE: 
#' Literature: 
#' @param raster_stack A raster stack representing a time series
#' @export
#' @returns Returns 6 terra spatRasters which represent annual difference, annual gains, annual losses and cummalative difference, cummalative gains and cummalative losses
#' @examples
#' library(terra)
#' r <- terra::rast(nrows = 3, ncols = 3, nlyrs = 3,
#'                  vals = c(rep(0.4, 9), rep(0.6, 9), rep(0.5, 9)))
#' names(r) <- c("t1", "t2", "t3")
#' out <- diff_gain_loss(r)
#' out$total_diff


diff_gain_loss <- function(raster_stack){
  
    
    #pull NDVI stack for a city
    baseline <- raster_stack
    
    #Stacks of gain and loss
    diff_stack <- terra::rast()
    gains_stack <- terra::rast()
    losses_stack <- terra::rast()
    
    for (j in c(2:terra::nlyr(baseline))) {
      prev <- baseline[[j - 1]] #take prev layer
      curr <- baseline[[j]] #Take current layer
      
      # Calculate change
      diff <- curr - prev
      
      # Extract gains and losses
      gain <- diff
      gain[diff <= 0] <- NA
      
      loss <- diff
      loss[diff >= 0] <- NA
      
      # Add to stacks
      diff_stack <- c(diff_stack, diff)
      gains_stack <- c(gains_stack, gain)
      losses_stack <- c(losses_stack, loss)

    }
    
    #Name layers
    names(diff_stack) <- paste("difference", names(diff_stack))
    names(gains_stack) <- paste("gains", names(gains_stack))
    names(losses_stack) <- paste("losses", names(losses_stack))
    
    #Cumulative gains/losses
    total_gain <- terra::app(gains_stack, sum, na.rm = TRUE)
    total_loss <- terra::app(losses_stack, sum, na.rm = TRUE)
    total_diff <- total_gain + total_loss

    
  return(list(
    diff       = diff_stack,
    gains      = gains_stack,
    losses     = losses_stack,
    total_gain = total_gain,
    total_loss = total_loss,
    total_diff = total_diff
  ))
  
}
