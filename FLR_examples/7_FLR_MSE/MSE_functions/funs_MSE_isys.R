### ------------------------------------------------------------------------ ###
### management implementation: short term forecast with SAM ####
### ------------------------------------------------------------------------ ###
### short term forecast with SAM
### including TAC constraint
isys_WKNSMSE <- function(stk, tracking, ctrl,
                         args, ### contains ay (assessment year)
                         TAC_constraint = FALSE,
                         upper = Inf, lower = -Inf, Btrigger_cond = FALSE,
                         ### short term forecast
                         fwd_trgt = c("fsq", "hcr"), ### target in forecast
                         fwd_yrs = 2, ### number of years to add
                         fwd_yrs_average = -3:0, ### years used for averages
                         fwd_yrs_rec_start = NULL, ### recruitment 
                         fwd_yrs_sel = -3:-1, ### selectivity
                         fwd_yrs_lf_remove = -2:-1,
                         fwd_splitLD = TRUE, 
                         ### reference points
                         hcrpars = list(),
                         ...) {
  
  ### get current (assessment) year
  ay <- args$ay
  ### number of iterations
  it <- dim(stk)[6]
  
  ### retrieve SAM model fit (list)
  fit <- attr(stk, "fit")
  
  ### check class of model fit(s)
  if (!class(fit) %in% c("sam", "sam_list")) 
    stop("attr(stk0, \"fit\") has to be class sam or sam_list")
  
  ### if single fit, turn into list
  if (is(fit, "sam")) fit <- list(fit)
  
  ### get recent TAC
  if (args$iy == ay) {
    ### in first year of simulation, use value from OM saved earlier in ay
    TAC_last <- tracking[[1]]["C.om", ac(ay)]
  } else {
    ### in following years, use TAC advised the year before
    TAC_last <- tracking[[1]]["isys", ac(ay - 1)]
  }
  
  ### go through all model fits
  fc <- foreach(fit_i = fit, iter_i = seq_along(fit), 
                .errorhandling = "pass") %do% {
                  
                  ### overwrite landing fraction with last year, if requested
                  if (!is.null(fwd_yrs_lf_remove)) {
                    ### index for years to remove/overwrite
                    idx_remove <- nrow(fit_i$data$landFrac[,, 1]) + fwd_yrs_lf_remove
                    ### overwrite
                    fit_i$data$landFrac[idx_remove,, 1] <- fit_i$data$landFrac[rep(nrow(fit_i$data$landFrac), length(idx_remove)),, 1]
                  }
                  
                  ### check how to do forecast
                  ### can handle F status quo, F target from ctrl object and TAC
                  ### scaled F
                  fscale <- ifelse(fwd_trgt == "fsq", 1, NA)
                  ### target F values
                  fval <- ifelse(fwd_trgt == "hcr", ctrl@iters[, "value", iter_i], NA)
                  ### target catch values
                  catchval <- ifelse(fwd_trgt == "TAC", c(TAC_last[,,,,, iter_i]), NA)
                  
                  ### years for average values
                  ave.years <- max(fit_i$data$years) + fwd_yrs_average
                  ### years for sampling of recruitment years
                  if (is.null(fwd_yrs_rec_start)) {
                    rec.years <- fit_i$data$years ### use all years, if not defined
                  } else {
                    rec.years <- seq(from = fwd_yrs_rec_start, max(fit_i$data$years))
                  }
                  
                  ### years where selectivity is not used for mean in forecast
		  overwriteSelYears <- NULL
	          if (!is.null(fwd_yrs_sel)) 
                    overwriteSelYears <- max(fit_i$data$years) + fwd_yrs_sel
                  
                  ### arguments for forecast
                  fc_args <- list(fit = fit_i, fscale = fscale, fval = fval, 
                                  catchval = catchval,
                                  ave.years = ave.years, rec.years = rec.years,
                                  overwriteSelYears = overwriteSelYears, 
                                  splitLD = fwd_splitLD)
                  ### for compatibility of stockassessment's commit a882a11 and later:
                  if ("savesim" %in% names(formals(base::args(stockassessment::forecast)))) {
                    fc_args$savesim <- TRUE
                  }
                  ### run forecast
                  fc_i <- do.call(stockassessment::forecast, fc_args)
                  
                  ### return forecast table
                  return(attr(fc_i, "tab"))
                  
                }
  ### if forecast fails, error message returned
  ### replace error message with NA
  ### extract catch target
  catch_target <- sapply(fc, function(x) {
    if (is(x, "error")) {
      return(NA)
    } else {
      return(x[ac(ay + 1), "catch:median"])
    }
  })
  
  ### get reference points
  hcrpars <- hcrpars[!sapply(hcrpars, is.null)]
  hcrpars <- do.call(FLPar, hcrpars)
  ### if more iterations provided than necessary, subset
  if (dims(hcrpars)$iter > dims(tracking[[1]])$iter) {
    hcrpars <- hcrpars[, dimnames(tracking[[1]])$iter]
  } else if (isTRUE(dim(hcrpars)[2] < it)) {
    hcrpars <- propagate(hcrpars, it)
  }
  
  ### ---------------------------------------------------------------------- ###
  ### TAC constraint ####
  if (isTRUE(TAC_constraint)) {
    
    ### target year
    yr_target <- ctrl@target$year
    
    ### get previous target from tracking
    if (args$iy == ay) {
      catch_prev <- TAC_last
    } else {
      catch_prev <- tracking[[1]]["isys", ac(yr_target - 1), drop = TRUE]
    }
    
    ### change in advice, % of last advice
    change <- (catch_target / catch_prev) * 100
    
    ### limit changes
    changes_new <- change
    ### upper limit
    changes_new <- ifelse(changes_new > upper, upper, changes_new) 
    ### lower limit
    changes_new <- ifelse(changes_new < lower, lower, changes_new) 
    
    ### find positions which exceed limits
    pos <- which(changes_new != change)
    
    ### conditional constraint based on SSB>=Btrigger?
    if (isTRUE(Btrigger_cond)) {
      
      ### get SSB in TAC year from forecast
      SSB_TACyr <- sapply(fc, function(x) {
        if (is(x, "error")) {
          return(NA)
        } else {
          return(x[ac(ay + 1), "ssb:median"])
        }
      })
      
      ### iterations where SSB is at or above Btrigger at start of TAC year
      pos_Btrigger <- which(SSB_TACyr >= c(hcrpars["Btrigger"]))
      ### only apply TAC constraint if both
      ### - TAC change exceeds limit
      ### - stock at or above Btrigger
      pos <- intersect(pos, pos_Btrigger)
      
    }
    
    ### modify advice
    catch_target[pos] <- catch_prev[pos] * changes_new[pos]/100
    
  }
  
  ### create ctrl object
  advice <- FLQuant(c(catch_target), 
                    dimnames = list(year = ctrl@target$year,
                                    iter = seq(it)))
  ctrl <- fwdControl(target = advice, quant = "catch")
  
  ### return catch target and tracking
  return(list(ctrl = ctrl, tracking = tracking))
  
}
