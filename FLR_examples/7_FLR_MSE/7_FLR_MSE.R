#' ---
#' title: "Using FLR's mse structure"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#'   
## ----setup, include=FALSE---------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Introduction
#' 
#' In previous tutorials you have learned how to create an [operating model](../4_cod_OM/4_cod_OM.md) and how to build a [management procedure](../6_OM_and_MP/6_OM_and_MP.md).
#' 
#' In this tutorial we will
#' 
#' * format the operating model in a way so that it can be used by FLR's mse package, and
#' 
#' * adapt the previous code so that it can run within an MSE loop.
#' 
#' ## Preparation
#' 
#' Preparing the R session:
## ----results = "hide", message = FALSE, warning = FALSE---------------------------
library(FLCore) ### core functionality
library(FLasher) ### for projections
library(ggplotFL) ### for plotting
library(stockassessment) ### for replicating the SAM stock assessment
library(FLfse) ### for running SAM in FLR
library(mse) ### for FLR's mse objects
library(dplyr)
library(tidyr)

#' 
#' We will use the objects created during a [previous session](../4_cod_OM/4_cod_OM.md). These objects are provided again in the [`OM_files`](OM_files/) directory.
#' 
#' ## FLR's mse
#' 
#' With the `mse` package, a management procedure (MP) is run with the `mp()` function. `mp()` takes the following arguments:
#' 
#' * **`om`** The operating model (OM), an object of class `FLom`.
#' 
#' * **`oem`** The observation error model (OEM), an object of class `FLoem`.
#' 
#' * **`iem`** The implementation error model (IEM), an object of class `FLiem`.
#' 
#' * **`ctrl`** A control structure for the MP run, an object of class `mpCtrl`.
#' 
#' * **`args`** MSE arguments, `list`.
#' 
#' * **`scenario`** Name of the scenario tested in this run, `character`.
#' 
#' * **`tracking`** Extra elements to add to the standard tracking `FLQuant`.
#' 
#' * **`verbose`** Should output be verbose or not, `logical`.
#' 
#' See the documentation `?mp` for more details.
#' 
#' ### Preparing the OM
#' 
#' The OM is stored in an object of class `FLom` and includes the stock (biological and fishery data), the stock-recruitment model and a method defining how to project the OM forward.
#' 
#' #### OM - Fishery & population dynamics
#' 
#' [`MSE_functions/funs_MSE_OM.R`](MSE_functions/funs_MSE_OM.R) contains the code for the projection. This code is very similar to what we have previously used in [`6_OM_and_MP.md#om---fishery--population-dynamics`](../6_OM_and_MP/6_OM_and_MP.md#om---fishery--population-dynamics).
#' 
## ---------------------------------------------------------------------------------
### load OM data
stk_fwd <- readRDS("OM_files/stk.rds")
proc_res <- readRDS("OM_files/proc_res.rds")
sr <- readRDS("OM_files/sr.rds")

### load projection method
source("MSE_functions/funs_MSE_OM.R")

### create the FLom
om <- FLom(stock = stk_fwd, ### stock 
           sr = sr, ### stock recruitment and pre-compiled residuals
           projection = mseCtrl(method = fwd_WKNSMSE, 
                                args = list(maxF = 2, ### max allowed Fbar
                                            ### process error
                                            proc_res = proc_res
                                )))

class(om)
slotNames(om)

#' 
#' #### OM - observations
#' 
#' The observations module is stored in an object of class `FLoem` and includes the observations (stock and indices), their residuals and a method defining how to generate observations.
#' 
#' [`MSE_functions/funs_MSE_oem.R`](MSE_functions/funs_MSE_oem.R) contains the code for the projection. This code is very similar to what we have previously used in [`6_OM_and_MP.md#om---observations`](../6_OM_and_MP/6_OM_and_MP.md#om---observations).
#' 
## ---------------------------------------------------------------------------------
### load data
stk0 <- readRDS("OM_files/stk0.rds") ### observed stock
idx <- readRDS("OM_files/idx.rds") ### indices
catch_res <- readRDS("OM_files/catch_res.rds") ### catch residuals
idx_dev <- readRDS("OM_files/idx_dev.rds") ### catch residuals
### load projection method
source("MSE_functions/funs_MSE_oem.R")

### create the FLoem
oem <- FLoem(observations = list(stk = stk0, idx = idx),
             deviances = list(stk = FLQuants(catch.dev = catch_res),
                              idx = idx_dev),
             method = oem_WKNSMSE,
             ### additional arguments, passed to method
             args = list(idx_timing = c(0, -1), ### index timing rel. to ay
                         catch_timing = -1, ### catch timing rel to ay
                         use_catch_residuals = TRUE, ### add catch noise? 
                         use_idx_residuals = TRUE ### add idx noise?
                         ))

class(oem)
slotNames(oem)

#' 
#' ### Management procedure (MP)
#' 
#' The management procedure is stored in an object of class `mpCtrl` and includes several elements of class `mseCtrl`. These comprise `est`, `phcr`, `hcr`, and `isys`. Each of these `mseCtrl` objects contains a method and arguments slots.
#' 
#' #### MP - Estimator (SAM stock assessment)
#' 
#' `est` is the estimator that estimates the stock status, i.e. the stock assessment.
#' 
#' [`MSE_functions/funs_MSE_est.R`](MSE_functions/funs_MSE_est.R) contains the code for the projection, see also  [`6_OM_and_MP.md#mp---estimator-sam-stock-assessment`](../6_OM_and_MP/6_OM_and_MP.md#mp---estimator-sam-stock-assessment).
#' 
## ---------------------------------------------------------------------------------
### load data
sam_initial <- readRDS("OM_files/sam_initial.rds") ### initial parameters
### SAM configuration
cod4_conf_sam_no_mult <- readRDS("OM_files/cod4_conf.rds")
source("MSE_functions/funs_MSE_est.R")
### define some specifications for short term forecast with SAM
cod4_stf_def <- list(fwd_yrs_average = -3:0,
                     fwd_yrs_rec_start = 1998,
                     fwd_yrs_sel = -3:-1,
                     fwd_yrs_lf_remove = -2:-1,
                     fwd_splitLD = TRUE)

ctrl_est <- mseCtrl(method = SAM_wrapper,
  args = c(### short term forecast specifications
           forecast = TRUE, ### do a forecast
           fwd_trgt = "fsq", ### target F status quo
           fwd_yrs = 1, ### 1-year forecast
           cod4_stf_def, ### more short-term forecast arguments
           ### speeding SAM up
           newtonsteps = 0, rel.tol = 0.001,
           par_ini = list(sam_initial), ### initial parameters
           track_ini = TRUE, ### store ini for next year
           ### SAM model specifications
           conf = list(cod4_conf_sam_no_mult), ### SAM configuration
           parallel = FALSE ### TESTING ONLY
           ))

#' 
#' #### MP - HCR parameterisation
#' 
#' `phcr` parameterises the HCR, i.e. defines targets and triggers.
#' 
#' [`MSE_functions/funs_MSE_phcr.R`](MSE_functions/funs_MSE_phcr.R) contains the code for the projection, see also  [`6_OM_and_MP.md#mp---hcr-parameterisation`](../6_OM_and_MP/6_OM_and_MP.md#mp---hcr-parameterisation).
#' 
## ---------------------------------------------------------------------------------
source("MSE_functions/funs_MSE_phcr.R")

ctrl_phcr <- mseCtrl(method = phcr_WKNSMSE,
                     args = list(Btrigger = 150000,
                                 Ftrgt = 0.31))

#' 
#' #### MP - HCR
#' 
#' `hcr` corresponds to the HCR (standard ICES MSY advice rule).
#' 
#' [`MSE_functions/funs_MSE_hcr.R`](MSE_functions/funs_MSE_hcr.R) contains the code for the projection, see also  [`6_OM_and_MP.md#mp---hcr`](../6_OM_and_MP/6_OM_and_MP.md#mp---hcr).
#' 
## ---------------------------------------------------------------------------------
source("MSE_functions/funs_MSE_hcr.R")

ctrl_hcr <- mseCtrl(method = hcr_WKNSMSE)

#' 
#' #### MP - catch advice
#' 
#' `isys` is the system which performs a short-term forecast to convert the Ftrgt into a catch value.
#' 
#' [`MSE_functions/funs_MSE_isys.R`](MSE_functions/funs_MSE_isys.R) contains the code for the projection, see also  [`6_OM_and_MP.md#mp---catch-advice`](../6_OM_and_MP/6_OM_and_MP.md#mp---catch-advice).
#' 
## ---------------------------------------------------------------------------------
source("MSE_functions/funs_MSE_isys.R")

ctrl_isys <- mseCtrl(method = isys_WKNSMSE,
                     args = c(hcrpars = list(Btrigger = 150000,
                                             Ftrgt = 0.31),
                              ### for short term forecast
                              ### target first F status quo, then Ftrgt
                              fwd_trgt = list(c("fsq", "hcr")), 
                              fwd_yrs = 2,
                              cod4_stf_def))

#' 
#' #### MP - combine elements
#' 
#' Now we can combine the MP elements into a `mpCtrl`.
#' 
## ---------------------------------------------------------------------------------
ctrl_mp <- mpCtrl(list(est = ctrl_est,
                       phcr = ctrl_phcr,
                       hcr = ctrl_hcr,
                       isys = ctrl_isys))

class(ctrl_mp)
names(ctrl_mp)

#' 
#' ### Generic arguments
#' 
#' The only thing missing are some generic arguments.
## ---------------------------------------------------------------------------------
### some arguments passed to mp()
args <- list(fy = dims(stk_fwd)$maxyear, ### final simulation year
             y0 = dims(stk_fwd)$minyear, ### first data year
             iy = 2018, ### first simulation (intermediate) year
             nsqy = 3, ### not used, but has to provided
             seed = 1 ### random number seed before starting MSE
)

#' 
#' Lets save all the objects so that we can use them later again.
## ---------------------------------------------------------------------------------
### create list with all input objects
input <- list(om = om, oem = oem, ctrl = ctrl_mp, args = args,
              scenario = "simple_MSE")
### save
saveRDS(input, "OM_files/input.rds")

#' 
#' 
#' 
#' 
#' ### Running the MSE
#' 
#' Now we can run the projection. This might take a while (~5 minutes) because we have 10 replicates and run this for 10 years.
#' 
## ---------------------------------------------------------------------------------
set.seed(1) ### reproducibility!
system.time(
  res <- mp(om = om, oem = oem, ctrl = ctrl_mp, args = args,
            scenario = "simple_MSE")
)

### we could also use the input object from above and get the same
# set.seed(1)
# res <- do.call(mp, input)

#' 
#' Let's save the output so that we can use it later again
## ---------------------------------------------------------------------------------
dir.create("output")
saveRDS(res, file = "output/res.rds")

#' 
## ----echo = FALSE-----------------------------------------------------------------
res <- readRDS("output/res.rds")

#' 
#' We can then plot the output
## ----dpi = 300--------------------------------------------------------------------
plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)

#' 
#' 
#' 
#' ## Debugging
#' 
#' R has powerful debugging capabilities and they are even better in combination with RStudio. We can now look at what is going on inside `mp()`.
#' 
#' We can tell R to go into the debugging mode for `mp()` the next time we run it.
#' 
## ----eval = FALSE-----------------------------------------------------------------
# debugonce(mp) ### set debugging flag
# set.seed(1)
# res <- do.call(mp, input)

#' 
#' Navigating in debug mode:
#' 
#' * Execute next line: press <Enter> in console, in RStudio press <F10> or click on "Next"
#' * Continue with execution: type "c", in RStudio press <Shift> + <F5> or click on "Continue"
#' * Exit debug mode: press <Esc> twice, type "Q", or click "Stop" in RStudio
#' 
#' ### goFish
#' 
#' `mp` is the main function, but then calls `goFish()` to loop through the years.
#' 
## ----eval = FALSE-----------------------------------------------------------------
# debugonce(goFish, signature = "FLom") ### set debugging flag
# set.seed(1)
# res <- do.call(mp, input)

#' 
#' ### MSE modules
#' 
#' We can debug any module of the MSE individually, e.g. the observations module:
## ----eval = FALSE-----------------------------------------------------------------
# debugonce(input$oem@method) ### set debugging flag
# set.seed(1)
# res <- do.call(mp, input)

#' 
#' This should open the script where the function is defined. We have set `input$oem@method` to `oem_WKNSMSE`, which is defined in [`MSE_functions/funs_MSE_oem.R`](MSE_functions/funs_MSE_oem.R).
