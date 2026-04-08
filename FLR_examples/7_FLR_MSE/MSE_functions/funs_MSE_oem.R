### ------------------------------------------------------------------------ ###
### observations wrapper ####
### ------------------------------------------------------------------------ ###
oem_WKNSMSE <- function(stk, 
                        deviances, 
                        observations, 
                        args, 
                        tracking, 
                        catch_timing = -1, ### catch timing relative to ay
                        idx_timing = -1, ### index timing relative to ay
                        use_catch_residuals = FALSE, ### use residuals for
                        use_idx_residuals = FALSE,   ### observations
                        ...) {
  
  ### current (assessment) year
  ay <- args$ay
  
  ### use observed stock provided in observations object
  ### this can include different biological data, e.g. weights at age
  stk0 <- observations$stk
  ### update fishery data
  catch.n(stk0) <- catch.n(stk)
  catch(stk0) <- catch(stk)
  discards.n(stk0) <- discards.n(stk)
  discards(stk0) <- discards(stk)
  landings.n(stk0) <- landings.n(stk)
  landings(stk0) <- landings(stk)
  
  ### add uncertainty to catch
  if (isTRUE(use_catch_residuals)) {
    
    ### implement for catch at age
    catch.n(stk0) <- catch.n(stk) * deviances$stk$catch.dev
    
    ### split catch into discards and landings, based on landing fraction
    landings.n(stk0) <- catch.n(stk0) * (landings.n(stk) / catch.n(stk))
    discards.n(stk0) <- catch.n(stk0) * (1 - landings.n(stk) / catch.n(stk))
    
    ### update total catch/discards/landings
    catch(stk0) <- computeCatch(stk0)
    landings(stk0) <- computeLandings(stk0)
    discards(stk0) <- computeDiscards(stk0)
    
  }
  
  ### cut off years
  ### workaround for NS cod: survey until intermediate year, but catch stops
  ### 1 year earlier
  ### slots such as natural mortality, maturity need to be kept, otherwise
  ### SAM will fall over
  if (any(idx_timing > catch_timing)) {
    
    ### keep stock until last survey data year
    stk0 <- window(stk0, end = ay + max(idx_timing))
    ### find years to remove
    yrs_remove <- (ay + catch_timing + 1):ay
    ### remove catch data
    catch(stk0)[, ac(yrs_remove)] <- NA
    catch.n(stk0)[, ac(yrs_remove)] <- NA
    catch.wt(stk0)[, ac(yrs_remove)] <- NA
    landings(stk0)[, ac(yrs_remove)] <- NA
    landings.n(stk0)[, ac(yrs_remove)] <- NA
    landings.wt(stk0)[, ac(yrs_remove)] <- NA
    discards(stk0)[, ac(yrs_remove)] <- NA
    discards.n(stk0)[, ac(yrs_remove)] <- NA
    discards.wt(stk0)[, ac(yrs_remove)] <- NA
    
  } else {
    
    stk0 <- window(stk0, end = ay + catch_timing)
    
  }
  
  ### calculate index values
  ### code copied from calc_survey()
  #observations$idx <- calc_survey(stk = stk, idx = observations$idx)
  idx <- lapply(observations$idx, function(idx_i) {
    
    ### find ranges for years, ages & iters
    ages <- intersect(dimnames(index(idx_i))$age, dimnames(stock.n(stk))$age)
    years <- intersect(dimnames(index(idx_i))$year, dimnames(stock.n(stk))$year)
    iter <- intersect(dimnames(index(idx_i))$iter, dimnames(stock.n(stk))$iter)
    
    ### timing of survey
    time <- mean(range(idx_i)[c("startf", "endf")])
    
    ### extract stock numbers for requested/available dimensions
    index.n <- stock.n(stk)[ac(ages), ac(years),,,, ac(iter)]
    ### get Z = M & F
    Z <- m(stk)[ac(ages), ac(years),,,, ac(iter)] +
      harvest(stk)[ac(ages), ac(years),,,, ac(iter)]
    
    ### estimate stock numbers at time of survey
    index.n <- index.n * exp(-time * Z)
    catch.n(idx_i)[ac(ages), ac(years),,,, ac(iter)] <- index.n
    
    ### add catchability
    index.n <- index.n * index.q(idx_i)[ac(ages), ac(years),,,, ac(iter)]
    
    ### insert values into index
    index(idx_i)[ac(ages), ac(years),,,, ac(iter)] <- index.n
    
    return(idx_i)
    
  })
  
  ### observed survey
  idx0 <- idx 
  
  ### add uncertainty to observed indices
  if (isTRUE(use_idx_residuals)) {
    
    idx0 <- lapply(seq_along(idx0), function(idx_i) {
      idx_tmp <- idx0[[idx_i]]
      index(idx_tmp) <- index(idx_tmp) * deviances$idx[[idx_i]]
      return(idx_tmp)
    })
    
  }
  
  ### timing of survey
  ### 0: intermediate/assessment year
  ### <0: fewer years available & vice versa
  if (length(idx_timing) < length(idx0)) { 
    idx_timing <- rep(idx_timing, length(idx0))
  }
  ### restrict years for indices based on timing
  idx0 <- lapply(seq_along(idx0), function(x) {
    window(idx0[[x]], end = ay + idx_timing[x])
  })
  idx0 <- FLIndices(idx0) ### restore class
  names(idx0) <- names(observations$idx)
  
  ### return observations
  return(list(stk = stk0, idx = idx0, observations = observations, 
              tracking = tracking))
  
}
