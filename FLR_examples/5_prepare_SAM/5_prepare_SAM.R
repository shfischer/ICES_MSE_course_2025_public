#' ---
#' title: "Prepare the SAM assessment"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#'   
## ----setup, include=FALSE------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Introduction
#' 
#' Running a SAM stock assessment takes a while. In a full MSE, SAM needs to be run many (thousands) times. Therefore, it is worth trying to speed up SAM a bit.
#' 
#' ## Standard SAM assessment
#' 
#' Lets see how long a standard SAM assessment takes for North Sea cod.
## ----results = "hide", message = FALSE, warning = FALSE------------------------------------------------
library(FLCore) ### core functionality
library(ggplotFL) ### for plotting
library(stockassessment) ### for replicating the SAM stock assessment
library(FLfse) ### for running SAM in FLR

#' 
#' Load the assessment input data
#' 
## ------------------------------------------------------------------------------------------------------
cod4_stk <- readRDS("input_cod4/cod4_stk.rds") ### stock
cod4_idx <- readRDS("input_cod4/cod4_idx.rds") ### indices
cod4_conf_sam <- readRDS("input_cod4/cod4_conf.rds") ### SAM configuration

#' 
#' Run SAM
#' 
## ------------------------------------------------------------------------------------------------------
### run SAM 
system.time(fit <- FLR_SAM(stk = cod4_stk, idx = cod4_idx, conf = cod4_conf_sam))

#' 
#' 
#' ## Simplifications
#' 
#' A step to speed up SAM is to relax the convergence tolerance, from `1e-10` to `1e-3`. Also, SAM runs extra Newton steps to improve to solution, but we do not need this accuracy for the MSE and can turn it off.
#' 
## ------------------------------------------------------------------------------------------------------
### fit SAM as it is done during the MSE simulation
system.time(fit_est <- FLR_SAM(stk = cod4_stk, idx = cod4_idx,
                               conf = cod4_conf_sam,
                               newtonsteps = 0, rel.tol = 1e-3))

#' 
#' Finally, we can save the estimated parameters and provide them to SAM the next time it is run.
#' 
## ------------------------------------------------------------------------------------------------------
### extract model parameters and use them in the simulation as starting values
sam_initial <- getpars(fit_est)
### check
system.time(fit_est <- FLR_SAM(stk = cod4_stk, idx = cod4_idx,
                               conf = cod4_conf_sam,
                               newtonsteps = 0, rel.tol = 1e-3, 
                               par_ini = sam_initial))

#' 
#' ## Save
#' 
#' Lets save the results so that we can use them later.
#' 
## ----warning = FALSE-----------------------------------------------------------------------------------
### save in OM folder
path <- "OM_files/"
dir.create(path)
### SAM initial parameters
saveRDS(sam_initial, file = paste0(path, "sam_initial.rds"))
### SAM configuration
saveRDS(cod4_conf_sam, file = paste0(path, "cod4_conf.rds"))

#' 
#' 
