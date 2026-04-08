#' ---
#' title: "A ~~wrong~~ simplified MSE"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#' 
## ----setup, include=FALSE------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' This tutorial presents are very simplified MSE (in the sense of a closed-loop simulation) and how this differs from a non-feedback forecast.
#' 
#' This examples is a deterministic MSE, which ignores all MSE best practices and common sense. Nevertheless, it is useful for illustrating the feedback in an MSE.
#' 
#' We will use two different management procedures (MPs):
#' 
#' 1.  A constant harvest rate approach (the chr rule, an ICES data-limited category 3 approach)
#' 2.  The ICES MSY rule (the standard harvest control rule for ICES category 1 data-rich stocks)
#' 
#' ## Preparation
#' 
#' We will use the same objects from the previous tutorial:
#' 
## ----results = "hide", message = FALSE-----------------------------------------------------------------
library(FLCore) # core functionality
library(FLasher) # for projections
library(ggplotFL) # for plotting
stk <- readRDS("cod4.rds")

#' 
#' ### Prepare operating model (OM)
#' 
#' `stk` is the basis for the operating model. Extend the stock for 10 years (without uncertainty):
#' 
## ------------------------------------------------------------------------------------------------------
stk_fwd <- window(stk, end = 2017) 
stk_fwd <- stf(stk_fwd, nyears = 10) # add 10 years

#' 
#' And create a recruitment model (without any error)
#' 
## ----results = "hide", warning = FALSE-----------------------------------------------------------------
sr <- as.FLSR(window(stk, start = 1998, end = 2017), 
              model = "segreg") # create FLSR
sr <- fmle(sr, control = list(trace = 0)) # fit model
# trace = 0 turns off console output of model fitting

#' 
#' Some recruitment and SSB values from the beginning/end of the time series are cut off in `sr` to account for the recruitment age (might be different from 0) and the time lag between SSB the recruitment the next year.
#' 
#' ### Management procedure (MP) - chr rule
#' 
#' First, we use a constant harvest rate approach. A harvest rate is the catch divided by the stock size. We will use a harvest control rule (HCR) similar to ICES' chr rule, one of the approaches for category 3 data-limited stocks.
#' 
#' This HCR sets the catch $C$ by multiplying a stock size indicator $I$ with a target harvest rate $H$:
#' 
#' $$
#' C = H \times I \times b
#' $$
#' 
#' where $b$ is a biomass safeguard, that reduces the catch when the stock size $B$ falls below a trigger level $I_{\text{trigger}}$:
#' 
#' $$
#' b = \text{min}\left(1, I/I_\text{trigger} \right)
#' $$
#' 
#' We define some (arbitrary) control paramters for this HCR:
## ------------------------------------------------------------------------------------------------------
Htrgt <- 0.2
Itrigger <- 150000

#' 
#' ## MSE loop
#' 
#' Then we can set up an MSE loop. This follows the typical ICES assessment schedule, where the assessment is conducted in an intermediate year (`ay`), data is available up to the year before the intermediate year (`ay-1`), and catch advice is provided for the year following the intermediate year (`ay+1`). Consequently, we start the MSE loop in year 2017 (the intermediate year), to set the first catch advice for 2018.
#' 
## ----warning = FALSE, message = FALSE------------------------------------------------------------------
### loop through years
for (ay in 2017:2026) {
  
  ### OM
    ### OM - observations: assume perfect observations
    ### data available up to year ay-1
    stk0 <-  window(stk_fwd, end = ay - 1) ### observed stock
  
  ### MP
    ### MP - estimator (stock assessment): none - assume perfect knowledge
    stk0 <- stk0 ### modelled stock
    I <- tail(ssb(stk0)) ### stock size indicator
  
    ### MP - decision model
    ### hockey-stick constant harvest rate (chr rule)
    
    ### biomass safeguard: SSB status relative to trigger
    b <- ifelse(I >= Itrigger, 1, I/Itrigger)
    
    ### calculate catch advice
    advice <- c(Htrgt * I * b)
  
  ### OM
    ### OM - Implementation model: assume perfect implementation
    catch <- advice
  
    ### OM - fishery & stock dynamics
    ### set catch target
    ctrl <- fwdControl(data.frame(year = ay + 1,
                                  quant = "catch",
                                  value = catch))
    ### projection (update OM by one year)
    stk_fwd <- fwd(stk_fwd, control = ctrl, sr = sr)
    
  ### status message
  cat(paste0("finished year ", ay, ", MP target C=", round(catch), "\n"))
    
}


#' 
#' Then, we can plot the operating model results.
#' 
## ----dpi=300-------------------------------------------------------------------------------------------
plot(stk_fwd)

#' 
#' Metrics such as mean fishing mortality can be seen with the usual functions.
#' 
## ------------------------------------------------------------------------------------------------------
fbar(stk_fwd)
ssb(stk_fwd)

#' 
#' ### Management procedure (MP) - ICES MSY rule
#' 
#' Second, we will use the ICES MSY rule. This HCR is the standard approach for ICES data-rich category 1 stocks and works very similar to the chr rule above, but targets a fishing mortality $F$:
#' 
#' $$
#' F = F_\text{target} \times \text{min}\left(1, B/B_\text{trigger} \right)
#' $$
#' 
#' We can define the control parameters of the MSY rule:
#' 
## ------------------------------------------------------------------------------------------------------
Ftrgt <- 0.31
Btrigger <- 150000

#' 
#' The output of the ICES MSY rule is a fishing mortality. However, this needs to be converted to catch value with a short-term forecast.
#' 
#' The ICES MSY rule is typically applied based on the results from a stock assessment, and a short-term forecast. In this example, we bypass the stock assessment and pass the stock size directly to the MP. It is therefore a shortcut MSE.
#' 
## ----warning = FALSE, message = FALSE, dpi=300---------------------------------------------------------
### loop through years
for (ay in 2017:2026) {
  
  ### OM
    ### OM - observations: assume perfect observations
    stk0 <-  window(stk_fwd, end = ay - 1) ### observed stock
  
  ### MP
    ### MP - estimator (stock assessment): none - assume perfect knowledge
    stk0 <- stk0 ### modelled stock
  
    ### MP - decision model
    ### hockey-stick advice rule
    ### SSB status relative to Btrigger (control parameter)
    mult <- ifelse(tail(ssb(stk0)) >= Btrigger, 1, tail(ssb(stk0))/Btrigger)
    ### set F target
    target <- Ftrgt * mult
  
    ### convert F target into catch advice with short-term forecast
    ### current estimated F
    fsq <- c(tail(fbar(stk0))) 
    ### recruitment assumption (in decision model): average of last 10 years
    ### format as FLPar object to tell FLR this is a parameter value
    rec_average <- FLPar(mean(tail(rec(stk0), 10)))
    ### create recruitment model
    sr0 <- FLSR(model = "geomean", 
                residuals = FLQuant(1), 
                params = rec_average)
    ### extend stock used in short-term forecast 
    stk0_stf <- stf(stk0, nyears = 2)
    ### set short-term forecast target
    ### (assume status quo F for intermediate year, then F target)
    ctrl0 <- fwdControl(data.frame(year  = c(ay, ay + 1),
                                   quant = c("f", "f"),
                                   value = c(c(fsq), c(target))))
    ### run short-term forecast
    stk0_stf <- fwd(stk0_stf, control = ctrl0, sr = sr0)
    ### extract catch advice
    advice <- c(tail(catch(stk0_stf)))
  
  ### OM
    ### OM - Implementation model: assume perfect implementation
    catch <- advice
  
    ### OM - fishery & stock dynamics
    ### set catch target
    ctrl <- fwdControl(data.frame(year = ay + 1,
                                  quant = "catch",
                                  value = catch))
    ### projection (update OM by one year)
    stk_fwd <- fwd(stk_fwd, control = ctrl, sr = sr)
    
  ### status message
  cat(paste0("finished year ", ay, ", MP target F=", 
             round(ctrl0$value[2], 2), "\n"))
    
}
plot(stk_fwd)

