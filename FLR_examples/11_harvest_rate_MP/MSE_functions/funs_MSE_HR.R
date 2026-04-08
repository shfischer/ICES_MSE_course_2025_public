### ------------------------------------------------------------------------ ###
### estimator ####
### ------------------------------------------------------------------------ ###

est_hr <- function(stk, idx, tracking, args,
                   ...) {
  ay <- args$ay
  ### get biomass index
  idxB <- quantSums(idx[[1]]@index * idx[[1]]@catch.wt)
  ind <- FLQuants(idxB = idxB)
  return(list(stk = stk, tracking = tracking, ind = ind))
}



### ------------------------------------------------------------------------ ###
### phcr ####
### ------------------------------------------------------------------------ ###
### parameterisation of HCR

phcr_hr <- function(tracking, stk, args, Htarget, Itrigger, m,
                    ...){
  
  ### subset Htarget - required for parallel processing
  if (isTRUE(dims(stk)$iter < length(Htarget)))
    Htarget <- Htarget[an(dimnames(stk)$iter)]
  
  ### parameters needed in the HCR
  hcrpars <- FLPar(Htarget = Htarget, # target harvest rate
                   Itrigger = Itrigger, # index trigger value
                   m = m # multiplier
                   )
  
  ### return results
  return(list(tracking = tracking, hcrpars = hcrpars))
  
}

### ------------------------------------------------------------------------ ###
### hcr ####
### ------------------------------------------------------------------------ ###

hcr_hr <- function(hcrpars, args, tracking, ind, interval,
                   ...) {
  
  ay <- args$ay ### current year
  iy <- args$iy ### first simulation year
  
  ### check if new advice requested
  if ((ay - iy) %% interval == 0) {
    
    ### apply harvest rate rule
    
    ### last biomass index value
    I <- tail(ind$idxB, 1)
    
    ### biomass safeguard
    idx_ratio <- I/hcrpars["Itrigger"]
    b <- ifelse(idx_ratio < 1, idx_ratio, 1)
    
    ### calculate advice
    advice <- I * hcrpars["Htarget"] * b * hcrpars["m"]
    
  } else {
    
    ### use last year's advice
    advice <- tracking[[1]]["hcr", ac(ay - 1)]
    
  }
  
  advice <- FLQuant(c(advice), 
                    dimnames = list(year = ay + 1,
                                    iter = seq(dim(advice)[6])))
  ctrl <- fwdControl(target = advice, quant = "catch")
  
  return(list(ctrl = ctrl, tracking = tracking))
  
}
