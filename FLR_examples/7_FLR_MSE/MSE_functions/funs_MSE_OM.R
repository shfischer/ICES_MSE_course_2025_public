### ------------------------------------------------------------------------ ###
### forward projection ####
### ------------------------------------------------------------------------ ###
### including process error on stock.n
### implemented by simply multiplying numbers at age from fwd with noise factor

fwd_WKNSMSE <- function(om, ### FLom object with stk, sr, ...
                        ctrl, ### forecast target
                        #sr.residuals.mult = TRUE, ### are res multiplicative?
                        maxF = 2, ### maximum allowed Fbar
                        proc_res = NULL, ### process error noise,
                        ...) {
  
  stk <- stock(om)
  sr <- sr(om)
  sr.residuals <- residuals(sr(om))

  ### project forward with FLasher::fwd
  stk[] <- fwd(object = stk, control = ctrl, sr = sr, 
               deviances = sr.residuals,
               maxF = maxF)
  
  ### add process error noise, if supplied
  if (!is.null(proc_res)) {
    
    ### projected years
    yrs_new <- seq(from = ctrl@target$year, to = range(stk)[["maxyear"]])
    
    if (!is(proc_res, "FLQuant")) 
      stop("Process error needs to be provided in an FLQuant object")
    yrs_available <- as.numeric(dimnames(proc_res)$year)
    if (!all(yrs_new %in% yrs_available))
      stop("Process error years missing")
    
    ### check iterations 
    ### may differ when parallelised -> subset
    if (isTRUE(dim(proc_res)[6] > dim(stk)[6])) {
      proc_res <- proc_res[,,,,, dimnames(stk)$iter]
    }
    
    ### implement process error
    stock.n(stk)[, ac(yrs_new)] <- stock.n(stk)[, ac(yrs_new)] *
      proc_res[, ac(yrs_new)]
    ### update stock biomass
    stock(stk) <- computeStock(stk)

  }
  
  ### return stock
  stock(om) <- stk
  return(list(om = om))
  
}
