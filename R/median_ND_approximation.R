#' Approximate missing raster layers values via median normalized difference
#'
#' Imputes missing cell values across sequential layers of a `SpatRaster`
#' stack using global median normalized differences and multiplicative scaling
#' from preceding layers.
#'
#' NOTE: 
#' Literature: 
#' @param stack A `SpatRaster` stack of sequential layers to interpolate.
#' @export
#' @returns A `SpatRaster` with missing values filled across layers.
#' @examples
#' library(terra)
#'
#' r1 <- terra::rast(nrows = 3, ncols = 3, vals = seq(0.2, 0.6, length.out = 9))
#' r2 <- terra::rast(nrows = 3, ncols = 3, vals = c(0.30, NA, 0.45, 0.35, NA, 0.55, 0.40, NA, 0.65))
#' r3 <- terra::rast(nrows = 3, ncols = 3, vals = seq(0.25, 0.70, length.out = 9))
#' s <- c(r1, r2, r3)
#'
#' out <- median_ND_approximation(s)
#' out

############ temporal interpolation by spatial patterns #############
median_ND_approximation <- function(stack){
  
  #clamp values
  stackFun <- terra::clamp(stack, lower = 0, upper = 1, values = FALSE)
  
  #calc norm diff
  diff_stack <- (stackFun[[-1]] - stackFun[[-terra::nlyr(stackFun)]]) / 
    (stackFun[[-1]] + stackFun[[-terra::nlyr(stackFun)]])
  
  #mean per diff layer
  ##memory intensive for big stack so looping
  median <- numeric(terra::nlyr(diff_stack))
  for(i in seq_along(median)){
    median[i] <- terra::global(diff_stack[[i]], fun = stats::median, na.rm = TRUE)[[1]]
  }

  
  #release memory
  rm(diff_stack, stackFun)
  gc(verbose = F)
  
  #multipliers
  #median[is.na(median) | is.nan(median)] <- 0
  multipliers <- (1 + median) / (1 - median)
  
  #list for calcs
  out_layers <- vector("list", terra::nlyr(stack))
  out_layers[[1]] <- stack[[1]]
  
  #impute
  for (i in 2:terra::nlyr(stack)) {
    mult <- multipliers[i - 1]
    imputed <- out_layers[[i - 1]] * mult
    out_layers[[i]] <- terra::cover(stack[[i]], imputed)
    print(paste0("STATUS: Approximated layer ", i, " with a multiplier of ", round(mult, digits = 3)))
  }
  
  out_stack <- terra::rast(out_layers)
  
  #release memory
  rm(out_layers)
  gc(verbose = F)
  
  # return the stack
  return(out_stack)
  
  
} 
