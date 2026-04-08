### ------------------------------------------------------------------------ ###
### preparatory code - FOR INSTRUCTORS ONLY ####
### ------------------------------------------------------------------------ ###

if (FALSE) {
  library(FLfse)
  fit <- FLR_SAM(stk = cod4_stk, idx = cod4_idx, conf = cod4_conf_sam)
  stk <- SAM2FLStock(fit, cod4_stk)
  units(stk)[1:12] <- c(rep(c("t", "1000", "kg"), 4))
  units(stk)[15] <- "f"
  units(stk)[13:14] <- ""
  units(stk)[16:17] <- ""
  saveRDS(stk, file = "cod4.rds")
}

### ------------------------------------------------------------------------ ###
### prepare NS cod: remove catch multiplier for simplicity ####
### ------------------------------------------------------------------------ ###
if (FALSE) {
  library(FLCore)
  library(ggplotFL)
  library(stockassessment)
  library(FLfse) 
  library(foreach)
  fit <- FLR_SAM(stk = cod4_stk, idx = cod4_idx, conf = cod4_conf_sam)
  ### get catch multiplier
  ages <- fit$conf$minAge:fit$conf$maxAge
  yrs <- fit$conf$keyScaledYears
  catch_mult <- FLQuant(
          matrix(data = fit$pl$logScale[(fit$conf$keyParScaledYA + 1)],
                 ncol = fit$conf$noScaledYears,
                 nrow = length(fit$conf$minAge:fit$conf$maxAge),
                 byrow = TRUE),
          dimnames = list(year = fit$conf$keyScaledYears,
                          age = fit$conf$minAge:fit$conf$maxAge))
  catch_mult <- exp(catch_mult)
  
  ### create new stock with "corrected" catch
  cod4_stk2 <- cod4_stk
  ### correct catch.n
  catch.n(cod4_stk2)[ac(ages), ac(yrs)] <- catch.n(cod4_stk2)[ac(ages), ac(yrs)] *
          catch_mult
  ### split into landings and discards, based on landing fraction
  landings.n(cod4_stk2)[ac(ages), ac(yrs)] <- 
          catch.n(cod4_stk2)[ac(ages), ac(yrs)] *
          (landings.n(cod4_stk)[ac(ages), ac(yrs)] / 
                   catch.n(cod4_stk)[ac(ages), ac(yrs)])
  discards.n(cod4_stk2)[ac(ages), ac(yrs)] <- 
          catch.n(cod4_stk2)[ac(ages), ac(yrs)] *
          (1 - landings.n(cod4_stk)[ac(ages), ac(yrs)] /
                   catch.n(cod4_stk)[ac(ages), ac(yrs)])
  ### update stock
  catch(cod4_stk2)[, ac(yrs)] <- computeCatch(cod4_stk2)[, ac(yrs)]
  landings(cod4_stk2)[, ac(yrs)] <- computeLandings(cod4_stk2)[, ac(yrs)]
  discards(cod4_stk2)[, ac(yrs)] <- computeDiscards(cod4_stk2)[, ac(yrs)]
  
  cod4_conf_sam_no_mult <- cod4_conf_sam[!names(cod4_conf_sam) %in%
                                                 c("noScaledYears", "keyScaledYears",
                                                   "keyParScaledYA")]
  ### fit SAM to "corrected" catches
  fit2 <- FLR_SAM(stk = cod4_stk2, idx = cod4_idx, conf = cod4_conf_sam_no_mult)
  
  ### save "corrected" stock
  units(cod4_stk2)[1:17] <- as.list(c(rep(c("t", "1000", "kg"), 4),
                                "", "", "f", "", ""))
  saveRDS(cod4_stk2, file = "input_cod4/cod4_stk.rds")
  saveRDS(cod4_idx, file = "input_cod4/cod4_idx.rds")
  saveRDS(cod4_conf_sam_no_mult, file = "input_cod4/cod4_conf.rds")
}

### ------------------------------------------------------------------------ ###
### Rmd -> R ####
### ------------------------------------------------------------------------ ###
if (FALSE) {
  library(knitr)
  purl(input = "1_Intro_to_FLR/1_Intro_to_FLR.Rmd", 
       output = "1_Intro_to_FLR/1_Intro_to_FLR.R", 
       documentation = 2)
  purl(input = "2_FLR_projections/2_FLR_projections.Rmd", 
       output = "2_FLR_projections/2_FLR_projections.R", 
       documentation = 2)
  purl(input = "3_simplified_MSE/3_simplified_MSE.Rmd", 
       output = "3_simplified_MSE/3_simplified_MSE.R", 
       documentation = 2)
  purl(input = "4_cod_OM/4_cod_OM.Rmd", 
       output = "4_cod_OM/4_cod_OM.R", 
       documentation = 2)
  purl(input = "5_prepare_SAM/5_prepare_SAM.Rmd", 
       output = "5_prepare_SAM/5_prepare_SAM.R", 
       documentation = 2)
  purl(input = "6_OM_and_MP/6_OM_and_MP.Rmd", 
       output = "6_OM_and_MP/6_OM_and_MP.R", 
       documentation = 2)
  purl(input = "7_FLR_MSE/7_FLR_MSE.Rmd", 
       output = "7_FLR_MSE/7_FLR_MSE.R", 
       documentation = 2)
  purl(input = "8_parallelisation/8_parallelisation.Rmd", 
       output = "8_parallelisation/8_parallelisation.R", 
       documentation = 2)
  purl(input = "9_HCR_tuning/9_HCR_tuning.Rmd", 
       output = "9_HCR_tuning/9_HCR_tuning.R", 
       documentation = 2)
  purl(input = "10_statistics/10_statistics.Rmd", 
       output = "10_statistics/10_statistics.R", 
       documentation = 2)

  
  
  ### cod result from WKNSMSE
  res <- readRDS("../../../WKNSMSE/WK_WKNSMSE_cod.27.47d20/cod4_HCR-A_Ftrgt-0.31_Btrigger-150000_TACconstr-FALSE_BB-FALSE.rds")
  
  res@tracking[, ac(2020)]

}