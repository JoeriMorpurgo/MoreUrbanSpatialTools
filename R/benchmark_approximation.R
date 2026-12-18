#' Benchmark gap-filling methods on a time-series `SpatRaster` stack
#'
#' Artificially masks a fraction of valid cells across a time-series
#' `SpatRaster` stack, reconstructs missing values using selected methods
#' (`"linear"`, `"spline"`, `"HANTS"`, `"ND"`) plus an inverse-error/R2
#' weighted ensemble, and reports accuracy metrics (MAE, RMSE, Bias, R2, and
#' error quantiles) alongside interpolated raster stacks.
#'
#' NOTE: This function can run into std::bad_alloc errors. Reducing terraOptions(mem_frac) tends to help.
#' Literature: 
#' @param stack A `SpatRaster` time-series stack to evaluate.
#' @param methods Character vector of interpolation methods from `c("linear", "spline", "HANTS", "ND")`.
#' @param HANTS_freq Integer. Integer. Harmonic phenology frequency passed to `HANTS_stack()`. Should be the frequency of phenology.
#' @param max_gap Integer. Maximum consecutive `NA` steps allowed before returning original pixel values (default `5`).
#' @param max_NA_prop Numeric. Maximum proportion of `NA` values per pixel allowed for interpolation (default `0.5`). Applies to HANTS and Spline. 
#' @param maxVal Numeric. Upper bound for spline clamping (default `1`).
#' @param minVal Optional numeric. Lower bound for spline clamping.
#' @param prop_NA Numeric in `[0, 1]`. Proportion of valid cells artificially masked per layer (default `0.1`).
#' @param seed Optional integer random seed for reproducible masking (default `43`).
#' @param ncore Integer. Number of cores for spline interpolation (default `1`).
#' @param verbose Logical. Print progress messages (default `FALSE`).
#' @param figure_path Optional character prefix path to save `smoothScatter` diagnostic PNGs per method.
#' @returns A named list containing `metrics` (data frame of error statistics and quantiles)
#'  and the interpolated `SpatRaster` stacks for each selected method plus `stack_pred_ensemble`
#' @export
#' @examples
#' \dontrun{
#' library(terra)
#'
#' set.seed(123)
#' r_list <- lapply(1:12, function(m) {
#'   terra::rast(
#'     nrows = 20, ncols = 20, xmin = 0, xmax = 20, ymin = 0, ymax = 20,
#'     crs = "EPSG:28992",
#'     vals = pmin(pmax(0.45 + 0.25 * sin(2 * pi * (m - 3) / 12) + rnorm(400, 0, 0.03), 0), 1)
#'   )
#' })
#' ts_stack <- terra::rast(r_list)
#'
#' bench <- benchmark_approximation(
#'   stack = ts_stack,
#'   methods = c("linear", "spline", "ND"),
#'   HANTS_freq = 1,
#'   prop_NA = 0.2,
#'   seed = 43
#' )
#' bench$metrics
#' }

############ get_municipal_bbox #############
benchmark_approximation <- function(stack,
                                    methods,
                                    HANTS_freq,
                                    max_gap = 5,
                                    max_NA_prop = 0.5,
                                    maxVal = 1,
                                    minVal = NULL,
                                    prop_NA = 0.1,
                                    seed = 43,
                                    verbose = F,
                                    ncore = 1,
                                    figure_path = NULL){
  
  #seed
  if (!is.null(seed)){set.seed(seed)}
  
  # params
  nlyrs <- terra::nlyr(stack) 
  stack_NA <- stack #copy
  
  # Track sample positions and true values
  track_df <- list()
  
  #calc NA to sample per layer
  NA_samples <- round(as.numeric(terra::global(!is.na(stack), "sum", na.rm = TRUE)[, 1])*prop_NA, digits =0)
  
  mat_vals <- terra::values(stack)
  
  #########################################
  ### Identify and replace valid cells  ###
  #########################################
  for (i in 1:nlyrs) {
    
    #check if 100 cells found
    if(NA_samples[i]<100){
      print(paste0("Found less than 100 cells to sample in layer ",i))
      next #if not skip the layer
    } 
    
    #pull valid cells
    valid_cells <- which(!is.na(mat_vals[, i]))
    if (length(valid_cells) == 0) next #empty raster layer = skip
    
    #sample and replace by NA
    sampled_idx <- sample(valid_cells, size = NA_samples[i])
    track_df[[i]] <- data.frame(
      layer = i,
      cell = sampled_idx, 
      y_true = mat_vals[sampled_idx, i] #pull real values
    )
    mat_vals[sampled_idx, i] <- NA #make real values NA to approximate later
    
    
    if (verbose) { #status update
      print(paste0("STATUS: Selected NA locations for layer ", i))
    }
  }
  
  #combine into 1 list
  track_df <- if(length(track_df) > 0){do.call(rbind, track_df)
  }else{
    data.frame(layer = integer(), cell = integer(), y_true = numeric())}
  
  # Error check if anything was present at all
  if (nrow(track_df) == 0) {
    warning("No valid cells were sampled. Check prop_NA or raster non-NA cell counts.")
    return(NULL)
  }
  
  stack_NA <- stack
  terra::values(stack_NA) <- mat_vals  # Writes back to the stack in one fast step
  
  #release memory
  mat_vals <- NULL 
  rm(mat_vals)
  gc(verbose = F)
  
  if(verbose){message("STATUS: Random NAs applied across stack")}
  
  ########################################
  ### INTERPOLATION METHODS BELOW HERE ###
  ########################################
  
    ###LINEAR INTERPOLATION###
    if("linear" %in% methods){
        if(verbose){message("Evaluating: Linear approximation")}  
      
        #predict linearly
        stack_pred_lin <- terra::approximate(stack_NA, method = "linear")
    
        # Make vector to store predictions
        track_df$y_pred_linear <- 0
        
        #retrieve predictions
        for (i in unique(track_df$layer)) {
          NAidx <- track_df$cell[track_df$layer == i]
          track_df$y_pred_linear[track_df$layer == i] <- as.numeric(stack_pred_lin[[i]][NAidx][,1])
        }
        
    }
    
    ###SPLINE INTERPOLATION###
    if("spline" %in% methods){
      if(verbose){message("Evaluating: Spline approximation")}  
      
      #spline prediction
      time_stack <- terra::time(stack_NA) #this will be double but ok
      stack_pred_spline <- terra::app(stack_NA, fun = spline_pixel,
                                      max_gap = max_gap, max_NA_prop = max_NA_prop,
                                      maxVal = 1, minVal = minVal,
                                      cores = ncore)
      terra::time(stack_pred_spline) <- time_stack
      names(stack_pred_spline) <- time_stack
      # Make vector to store predictions
      track_df$y_pred_spline <- 0
      
      #retrieve predictions
      for (i in unique(track_df$layer)) {
        NAidx <- track_df$cell[track_df$layer == i]
        track_df$y_pred_spline[track_df$layer == i] <- as.numeric(stack_pred_spline[[i]][NAidx][,1])
      }
    }
  
    ###HANTS INTERPOLATION###
    if("HANTS" %in% methods){
      if(verbose){message("Evaluating: HANTS approximation")}  
      
      #HANTS
      time_stack <- terra::time(stack_NA)
      stack_pred_HANTS <- HANTS_stack(stack_NA, cores = 8,
                                      freq = HANTS_freq, max_iter = 5, tolerance = 0.1,
                                      max_gap = max_gap, max_NA_prop = max_NA_prop)
      terra::time(stack_pred_HANTS) <- time_stack
      # Make vector to store predictions
      track_df$y_pred_HANTS <- 0
      
      #retrieve predictions
      for (i in unique(track_df$layer)) {
        NAidx <- track_df$cell[track_df$layer == i]
        track_df$y_pred_HANTS[track_df$layer == i] <- as.numeric(stack_pred_HANTS[[i]][NAidx][,1])
      }
    }
  
    ###SPATIAL INTERPOLATION
    if("ND" %in% methods){
      if(verbose){message("Evaluating: Normalized Difference approximation")}  
      
      #spat interpolation
      stack_pred_ND <- median_ND_approximation(stack_NA)
      
      # Extract predicted values at the sampled cell/layer positions
      track_df$y_pred_ND <- 0
      
      #retrieve predictions
      for (i in unique(track_df$layer)) {
        NAidx <- track_df$cell[track_df$layer == i]
        track_df$y_pred_ND[track_df$layer == i] <- as.numeric(stack_pred_ND[[i]][NAidx][,1])
      }
    }
    
  #########################################
  ### INTERPOLATION ACCURACY ASSESSMENT ###
  #########################################
  results<- list()
  for (method in methods) {
    
    #subset column based on method
    ApproxColNm <- paste0("y_pred_",method)
    
    # Filter valid pairs
    valid <- !is.na(track_df[[ApproxColNm]]) & !is.na(track_df$y_true)
    yt <- track_df$y_true[valid]
    yp <- track_df[[ApproxColNm]][valid]
    
    if (length(yt) == 0) {
      mae <- NA; rmse <- NA; bias <- NA; r2 <- NA
      q_2.5  <- NA; q_16   <- NA; q_84   <- NA; q_97.5 <- NA
    } else {
      #error
      err  <- yp - yt
      mae  <- mean(abs(err))
      rmse <- sqrt(mean(err^2))
      bias <- mean(err) # Over/under-estimation
      r2   <- suppressWarnings(stats::cor(yp, yt, use = "complete.obs")^2)
      
      #quantile
      q_err <- stats::quantile(err, probs = c(0.025, 0.16, 0.84, 0.975), na.rm = TRUE)
      q_2.5  <- q_err["2.5%"]
      q_16   <- q_err["16%"]
      q_84   <- q_err["84%"]
      q_97.5 <- q_err["97.5%"]
    }
    
    results[[method]] <- data.frame(
      Method       = method,
      MAE          = round(mae, 4),
      RMSE         = round(rmse, 4),
      Bias         = round(bias, 4),
      R2           = round(r2, 4),
      Q2.5         = round(q_2.5, 4),  
      Q16          = round(q_16, 4),   
      Q84          = round(q_84, 4),   
      Q97.5        = round(q_97.5, 4), 
      Unfilled_NAs = sum(is.na(track_df[[ApproxColNm]]))
    )
  }
    
  #combine results
  results <- do.call(rbind, results)
  
  #######################
  ### ENSEMBLE METHOD ###
  #######################
  
  #sapply methods to assign weights
  weights <- sapply(methods, function(m) {
    idx <- which(results$Method == m)
    # Give a weight of 0 if method failed entirely
    if (length(idx) == 0 || is.na(results$RMSE[idx]) || results$RMSE[idx] == 0) return(0)
    
    (1 / results$RMSE[idx]) * (1 / results$MAE[idx]) * results$R2[idx]
  })
  
  #matrices
  val_mat <- as.matrix(track_df[, c(paste0("y_pred_",methods))])
  
  # 2. Create weight matrix matching NAs in the data
  weight_mat <- matrix(weights, nrow = nrow(val_mat), ncol = length(weights), byrow = TRUE)
  weight_mat[is.na(val_mat)] <- 0
  
  # 3. Replace NAs with 0 in data matrix for clean matrix multiplication
  val_mat_clean <- val_mat
  val_mat_clean[is.na(val_mat)] <- 0
  
  # 4. Compute weighted sum / sum of weights per row
  numerator <- rowSums(val_mat_clean * weight_mat)
  denominator <- rowSums(weight_mat)
  
  # 5. Assign result (returns NA if all 4 methods are NA for a row)
  track_df$y_pred_ensemble <- ifelse(denominator > 0, numerator / denominator, NA)

  # check performance of the ensemble method
  valid_ens <- !is.na(track_df$y_pred_ensemble) & !is.na(track_df$y_true)
  err_ens <- track_df$y_pred_ensemble[valid_ens] - track_df$y_true[valid_ens]
  q_ens   <- stats::quantile(err_ens, probs = c(0.025, 0.16, 0.84, 0.975), na.rm = TRUE)
  results <- results |> dplyr::add_row(Method = "ensemble",
                                 MAE = round(mean(abs(err_ens)),4),
                                 RMSE = round(sqrt(mean(err_ens^2)),4),
                                 Bias = round(mean(err_ens),4),
                                 Q2.5 = round(q_ens["2.5%"], 4),
                                 Q16 = round(q_ens["16%"], 4),
                                 Q84= round(q_ens["84%"], 4),
                                 Q97.5 = round(q_ens["97.5%"], 4),
                                 R2 = round(suppressWarnings(stats::cor(track_df$y_pred_ensemble, track_df$y_true, use = "complete.obs")^2),4)
                                 )
  row.names(results)[nrow(results)] <- "ensemble" #fix this rowname.
  ######################################
  ### CREATION OF THE ENSEMBLE STACK ###
  ######################################
  # 1. Collect all generated method stacks into a named list
  method_stacks <- list()
  if ("linear" %in% methods && exists("stack_pred_lin"))    method_stacks[["linear"]] <- stack_pred_lin
  if ("spline" %in% methods && exists("stack_pred_spline")) method_stacks[["spline"]] <- stack_pred_spline
  if ("HANTS"  %in% methods && exists("stack_pred_HANTS"))  method_stacks[["HANTS"]]  <- stack_pred_HANTS
  if ("ND"     %in% methods && exists("stack_pred_ND"))     method_stacks[["ND"]]     <- stack_pred_ND
  
  # 2. Extract matching scalar weights calculated in your performance step
  active_methods <- names(method_stacks)
  active_weights <- weights[active_methods]
  
  # 3. Compute pixel-wise weighted sum and weight denominator
  # Initialize zero-valued rasters matching the dimensions/crs of the input stack
  weighted_sum_stack <- terra::rast(stack_NA, vals = 0)
  weight_denom_stack <- terra::rast(stack_NA, vals = 0)
  
  for (m in active_methods) {
    w <- active_weights[[m]] #retrieve weight
    r_stack <- method_stacks[[m]] #retrieve stack
    
    if (w > 0) {
      # Identify where predictions are non-NA
      valid_mask <- !is.na(r_stack)
      
      # Set NAs to 0 in copy for clean addition
      r_clean <- terra::classify(r_stack, cbind(NA, 0))
      
      # Accumulate weighted values and weight mask
      weighted_sum_stack <- weighted_sum_stack + (r_clean * w) # value * weight 
      weight_denom_stack <- weight_denom_stack + (valid_mask * w) # always the weight (i.e. will be total weight of approx cells)
      
      rm(r_clean, valid_mask) #clean-up
    }
  }
  
  # 4. Divide numerator by denominator (returns NA where weight_denom_stack is 0)
  weight_denom_stack[weight_denom_stack == 0] <- NA
  stack_pred_ensemble <- weighted_sum_stack / weight_denom_stack
  names(stack_pred_ensemble) <- paste0(names(stack), "_ensemble")
  
  rm(weighted_sum_stack, weight_denom_stack) #cleanup
  
  ########################################
  ### FIGURE TO SAVE APPROXIMATION FIT ###
  ########################################
  if(!is.null(figure_path)){
      for (i in results$Method) {
        predName <- paste0("y_pred_",i)
        dir.create(paste0(figure_path,"_",i), showWarnings = F, recursive = T) #to make the directory
        grDevices::png(file = paste0(figure_path,"_",i,".png"), width = 2000, height = 2000, res = 300)
        graphics::smoothScatter(track_df[[predName]] ~ track_df$y_true,
                      bandwidth = 0.1, nrpoints=10000,
                      xlab = "True Y", ylab = paste0("Predicted Y by ",i),
                      main = i)
        grDevices::dev.off()
      }
  }
  
  #################################
  ### CONSTRUCT THE OUTPUT LIST ###
  #################################
  # Initialize the output list with 'results' as the first element
  output <- list(metrics = results)
  
  # Conditionally add stacks if they were computed
  if ("linear" %in% methods && exists("stack_pred_lin")) {output$stack_pred_linear <- stack_pred_lin}
  if ("spline" %in% methods && exists("stack_pred_spline")) {output$stack_pred_spline <- stack_pred_spline}
  if ("HANTS" %in% methods && exists("stack_pred_HANTS")) {output$stack_pred_HANTS <- stack_pred_HANTS}
  if ("ND" %in% methods && exists("stack_pred_ND")) {output$stack_pred_ND <- stack_pred_ND}
  if (exists("stack_pred_ensemble")) {output$stack_pred_ensemble <- stack_pred_ensemble}
  
  
  gc(verbose = F)
  
  return(output)
 
  
} 
