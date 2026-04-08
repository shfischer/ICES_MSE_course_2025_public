### ------------------------------------------------------------------------ ###
### hcr: ICES advice rule and modificatinons ####
### ------------------------------------------------------------------------ ###

### target Ftrgt
### if SSB < Btrigger, target reduced: Ftrgt * SSB/Btrigger
hcr_WKNSMSE <- function(stk, args, hcrpars, tracking,
                        ...) {
  
  ### target F
  ### reduce F if SSB below Btrigger
  
  ### get current (assessment) year
  ay <- args$ay
  ### number of iterations
  it <- dim(stk)[6]
  
  ### get reference values and extend iteration dimension
  Ftrgt <- propagate(FLPar(hcrpars["Ftrgt"]), it)
  Btrigger <- propagate(FLPar(hcrpars["Btrigger"]), it)
  
  ### SSB status (last year only) relative to Btrigger
  status_Btrigger <- tail(ssb(stk), 1) / Btrigger 

  ### positions (iterations) where SSB is below Btrigger
  pos_Btrigger <- which(status_Btrigger < 1)

  ### default ICES HCR:
  ### if SSB<Btrigger => F = Ftrgt * SSB/Btrigger
  mult <- ifelse(status_Btrigger < 1, status_Btrigger, 1)
  
  ### new target
  Ftrgt <- Ftrgt * mult
  
  ### create ctrl object
  advice <- FLQuant(c(Ftrgt), 
                    dimnames = list(year = ay + 1,
                                    iter = seq(it)))
  ctrl <- fwdControl(target = advice, quant = "f")
  
  ### save in tracking
  ### done later
  # tracking["advice", ac(ay)] <- ctrl@trgtArray[ac(ay + 1), "val", ]
  
  return(list(ctrl = ctrl, tracking = tracking))
  
}
