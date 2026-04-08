#' ---
#' title: "Operating model conditioning: North Sea cod with SAM"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' chunk_output_type: console
#' ---
#'   
## ----setup, include=FALSE------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Background
#' 
#' This document describes the conditioning of an operating model (OM) for North Sea cod. This process includes 
#' 
#' * the generation of the biological stock & fishery
#' 
#' * defining a recruitment model
#' 
#' * making assumptions for the projected period (e.g. biological data such as weights at age)
#' 
#' * creating an observation error model which will later be used to generate data for the management procedure
#' 
#' The OM is based on the [ICES WGNSSK 2018](https://www.ices.dk/sites/pub/Publication%20Reports/Expert%20Group%20Report/acom/2018/WGNSSK/01-WGNSSK%20Report%202018.pdf) stock assessment (SAM). This OM was developed as the baseline operating model at the ICES Workshop on North Sea Stocks Management Strategy Evaluation ([WKNSMSE](http://doi.org/10.17895/ices.pub.5090)) in 2019.
#' 
#' ## Preparation
#' 
#' We will use the following R packages:
## ----results = "hide", message = FALSE, warning = FALSE------------------------------------------------
library(FLCore) ### core functionality
library(FLasher) ### for projections
library(ggplotFL) ### for plotting
library(stockassessment) ### for replicating the SAM stock assessment
library(FLfse) ### for running SAM in FLR
library(mse) ### for FLR's mse objects
library(tidyr)
library(dplyr)

#' and need to load some additional functions from `funs.R`:
## ------------------------------------------------------------------------------------------------------
source("funs_MSE.R") ### functions used in MSE

#' 
#' ## Simulation (projection) specification
#' 
#' First we define the dimensions for the MSE projection, i.e. the number of simulation replicates (called iterations in FLR) and the number of projected years. To speed up the runtime, we will use only 10 replicates (WKNSMSE used 1000 replicates) and 10 years (WKNSMSE used 20 years) in this document.
## ------------------------------------------------------------------------------------------------------
### number of simulation iterations/replicates
n <- 10
### number of years for projection
n_years <- 10
### last data year
yr_data <- 2018

#' 
#' ## Recreating the WGNSSK 2018 stock assessment
#' 
#' We recreate the SAM stock assessment from 2018 so that we can base the OM on that. The input data for North Sea cod is provided in the [`input_cod4`](input_cod4/) directory:
#' 
#' * [`cod4_stk.rds`](input_cod4/cod4_stk.rds): An `FLStock` object, with biological and fishery data
#' * [`cod4_idx.rds`](input_cod4/cod4_idx.rds): An `FLIndices` object with the two survey indices (IBTS Q1 and Q3)
#' * [`cod4_conf_sam.rds`](input_cod4/cod4_conf_sam.rds): The SAM model configuration
#' 
## ------------------------------------------------------------------------------------------------------
cod4_stk <- readRDS("input_cod4/cod4_stk.rds") ### stock
cod4_idx <- readRDS("input_cod4/cod4_idx.rds") ### indices
cod4_conf_sam <- readRDS("input_cod4/cod4_conf.rds") ### SAM configuration

#' 
#' We can now fit SAM:
## ----dpi=300-------------------------------------------------------------------------------------------
### fit SAM to cod
fit <- FLR_SAM(stk = cod4_stk, idx = cod4_idx, conf = cod4_conf_sam)
### the output is a normal SAM object
fit
tail(summary(fit))
plot(fit)

#' 
#' This assessment is not entirely identical with the ICES WGNSSK 2018 assessment because the ICES assessment did include a catch multiplier for certain years. For simplicity, this has been removed for this tutorial and the catch values were corrected before loading them.
#' 
#' Now we need to convert the results into an FLR object. The main data for the OM will be stored in an `FLStock`:
#' 
## ----dpi=300-------------------------------------------------------------------------------------------
### convert SAM model fit into FLStock
stk <- SAM2FLStock(object = fit, stk = cod4_stk)
plot(stk)
### save for later comparison
stk_orig <- stk

#' 
#' ## Add uncertainty
#' 
#' So far, the FLStock `stk` contains only one replicate - the point estimate (median) from SAM. However, we want to include the uncertainty estimated by SAM and will use SAM's variance-covariance matrix to quantify uncertainty.
#' 
## ------------------------------------------------------------------------------------------------------
### add iteration dimension
stk <- FLCore::propagate(stk, n)
dim(stk)

#' 
#' The `FLfse` package contains the function `SAM_uncertainty()` which returns uncertainty estimates from SAM that can be used in a Monte-Carlo simulation such as an MSE. The source code for this functions is available on [GitHub](https://github.com/flr/FLfse/blob/master/FLfse/R/sam.R#L1395-L1738). See also the help file `?SAM_uncertainty` for details. Essentially, `SAM_uncertainty()` takes the variance-covariance matrix from the SAM model fit (for all model parameters), and samples from this matrix. This creates internally-consistent simulation replicates.
#' 
## ------------------------------------------------------------------------------------------------------
### set random number seed to ensure reproducibility
set.seed(1)
### estimate uncertainty
### SAM_uncertainty() is defined
uncertainty <- SAM_uncertainty(fit = fit, n = n, print_screen = FALSE, 
                               idx_cov = TRUE, catch_est = TRUE)

#' 
#' Now we can add the noise to the stock
## ----warning = FALSE, dpi=300--------------------------------------------------------------------------
### add noise to stock numbers
stock.n(stk)[] <- uncertainty$stock.n
stock(stk)[] <- computeStock(stk) ### update total stock
### add noise to F
harvest(stk)[] <- uncertainty$harvest

### add noise to catch numbers
catch.n(stk)[, dimnames(stk)$year[-dims(stk)$year]] <- uncertainty$catch.n
catch(stk) <- computeCatch(stk)

### propagate catch noise into landings and discards
### not needed here but done completeness
### approach: split catch numbers into landings & discards based on observed
### ratio
landings.n(stk) <-  catch.n(stk) * 
  landings.n(stk_orig)/(landings.n(stk_orig) + discards.n(stk_orig))
landings(stk) <- computeLandings(stk)
discards.n(stk) <-  catch.n(stk) * 
  discards.n(stk_orig)/(landings.n(stk_orig) + discards.n(stk_orig))
discards(stk) <- computeDiscards(stk)

### plot stock and confidence intervals
plot(stk, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))

#' 
#' ## Extend stock for projection
#' 
#' Now it is time to extend our `FLStock` for the projection:
## ------------------------------------------------------------------------------------------------------
stk_stf <- stf(stk, nyears = n_years)

#' 
#' ### Introduce variability
#' 
#' `FLasher`'s `stf()` uses a three-year average for unknown metrics, such as weights at age or maturity and this is kept constant for all projection years. However, we want to introduce variability.
#' 
#' In the absence of known functional relationships for biological data, we will simply resample from historical data. This creates some variability but without any trends. We will use the last five data years (2013-2017). 
#' 
#' Because we used the ICES WGNSSK 2018 stock assessment, 2018 is an intermediate year and there are no data (such as catch) available for this year. The 2018 values in `stk` are simply averages of previous years. Consequently, we will overwrite these values for the MSE.
#' 
## ------------------------------------------------------------------------------------------------------
### use last five data years (2013-2017) to sample biological parameters
sample_yrs <- 2013:2017
### get year position of sample years
sample_yrs_pos <- which(dimnames(stk_stf)$year %in% sample_yrs)
sample_yrs_pos

#' 
## ------------------------------------------------------------------------------------------------------
set.seed(2) ### set random number seed
### resample historical years
### n_years + 1: projection years plus 2018
### * n: independently for each replicate
bio_samples <- sample(x = sample_yrs_pos, 
                      size = (n_years + 1) * n, replace = TRUE)
table(bio_samples)

#' 
#' Then, we can insert the data from the selected years. 
## ----warning = FALSE, dpi=300--------------------------------------------------------------------------
### years to be populated
bio_yrs <- which(dimnames(stk_stf)$year %in% 2018:dims(stk_stf)$maxyear)
### insert values
### the historical biological parameters are identical for all replicates
### and consequently do not need to be treated individually
### (but keep age structure), so we can use replicate 1 to get the data
catch.wt(stk_stf)[, bio_yrs] <- c(catch.wt(stk)[, bio_samples,,,, 1])
stock.wt(stk_stf)[, bio_yrs] <- c(stock.wt(stk)[, bio_samples,,,, 1])
landings.wt(stk_stf)[, bio_yrs] <- c(landings.wt(stk)[, bio_samples,,,, 1])
discards.wt(stk_stf)[, bio_yrs] <- c(discards.wt(stk)[, bio_samples,,,, 1])
m(stk_stf)[, bio_yrs] <- c(m(stk)[, bio_samples,,,, 1])
mat(stk_stf)[, bio_yrs] <- c(mat(stk)[, bio_samples,,,, 1])
### maturity data for 2018 exist, re-insert real data
mat(stk_stf)[, ac(2018)] <- mat(stk_orig)[, ac(2018)]

plot(window(mat(stk_stf), start = 2000))

#' 
#' Now we can do the same for the fishery selectivity:
## ----dpi=300-------------------------------------------------------------------------------------------
### do the same for selectivity - separate for each replicate
sel_samples <- sample(x = sample_yrs_pos, 
                          size = (n_years + 1) * n, replace = TRUE)
### selectivity differs by replicate -> keep replicate specific values
sel_samples_iter <- split(sel_samples, 
                          f = rep(seq(n), each = (n_years + 1)))
head(sel_samples_iter)
sel_vals <- as.numeric(sapply(seq(n), function(x) {
  c(harvest(stk)[, sel_samples_iter[[x]],,,, x])
}))
### insert
harvest(stk_stf)[, bio_yrs] <- sel_vals
plot(harvest(stk_stf)[, bio_yrs]) + ylim(c(0, NA))

#' 
#' In this MSE, we only consider the total catch and do not distinguish between landings and discards. However, the total catch is automatically split into discards and landings based on an historical average. Catch data for 2018 are missing but we can make the same assumption as in the following projection years.
## ------------------------------------------------------------------------------------------------------
landings.n(stk_stf)[, ac(2018)] <- landings.n(stk_stf)[, ac(2019)]
discards.n(stk_stf)[, ac(2018)] <- discards.n(stk_stf)[, ac(2019)]

#' 
#' 
#' ## Recruitment
#' 
#' If we want to project into the future, we will need to define a stock-recruitment function. There is no clear relationship visible between SSB and recruitment for cod. Also, absolute levels have changed over time (gadoid outburst in the past, currently low SSB and recruitment):
## ----dpi=300-------------------------------------------------------------------------------------------
srplot(fit)

#' 
#' ### Recruitment model
#' 
#' Consequently, we use the simplest recruitment model which includes density dependence: a segmented regression (or hockey stick model). Also, we restrict the model to the recent past to account for recent low values.
#' 
## ----warning = FALSE, message = FALSE, dpi=300---------------------------------------------------------
### create FLSR to store recruitment model
sr <- as.FLSR(window(stk_stf, start = 1997), model = "segreg")
### fit model individually to each replicate
sr <- fmle(sr, control = list(trace = 0)) # trace = 0 turns off console output
### plot models for all replicates
plot_sr_iter(sr)

#' 
#' ### Recruitment residuals
#' 
#' For the projection period, we need to define recruitment residuals, i.e. the deviation of the realised recruitment from the deterministic model.
#' 
#' Because the model is only fitting to 1997-2017, we only have 21 residuals from which we could resample. One way to increase this, is to fit a kernel density smoother to these residuals and then sample from this "smooth" distribution.
#' 
#' We can visualise this process with one example replicate:
## ----dpi=300-------------------------------------------------------------------------------------------
### find years where residuals are required
yrs_res <- colnames(rec(sr))[which(is.na(iterMeans(rec(sr))))]
iter_i <- 1 ### example replicate
set.seed(iter_i)

### get residuals
res_i <- c(FLCore::iter(residuals(sr), iter_i))
res_i <- res_i[!is.na(res_i)]
res_i
hist(res_i, xlim = c(-1.5, 1.5), ylim = c(0, 2),
     xlab = "residuals", main = "", freq = FALSE,
     breaks = 10)

### calculate kernel density of residuals
density <- density(x = res_i)
### add to plot
lines(density, col = "red")

### sample residuals
mu <- sample(x = res_i, size = length(yrs_res), replace = TRUE)
### "smooth", i.e. sample from density distribution
res_new <- rnorm(n = length(yrs_res), mean = mu, sd = density$bw)
hist(res_new, col = NULL, border = "blue", add = TRUE, freq = FALSE)

#' 
#' Do this for all replicates:
## ----dpi=300-------------------------------------------------------------------------------------------
yrs_res <- colnames(rec(sr))[which(is.na(iterMeans(rec(sr))))]
### use foreach to loop through replicates
sr_res <- foreach(iter_i = seq(dim(sr)[6])) %do% {
  set.seed(iter_i)
  ### get residuals for current iteration
  res_i <- c(FLCore::iter(residuals(sr), iter_i))
  res_i <- res_i[!is.na(res_i)]
  ### calculate kernel density of residuals
  density <- density(x = res_i)
  ### sample residuals
  mu <- sample(x = res_i, size = length(yrs_res), replace = TRUE)
  ### "smooth", i.e. sample from density distribution
  res_new <- rnorm(n = length(yrs_res), mean = mu, sd = density$bw)
  return(res_new)
}
### insert into model
residuals(sr)[, yrs_res] <- unlist(sr_res)
### residuals are on log-scale
### exponentiate to get multiplicative factor
residuals(sr) <- exp(residuals(sr))
sr_res <- residuals(sr)
plot(sr_res)

#' 
#' Ideally, before generating recruitment residuals, we should check if the residuals are autocorrelated. If they are, the residuals generated for the projection should also include this autocorrelation.
#' 
#' ## Process error
#' 
#' SAM is a state-space model, which models processes and observations, and uncertainty for both. SAM assumes a (survival) process error, i.e. the estimated stock numbers at age do not follow the catch equation exactly but include some error. For the MSE, we want to mimic this behaviour.
#' 
#' SAM quantifies this process error as a standard deviation. This standard deviation is age-dependent but assumed constant over time. In SAM, many quantities, including uncertainty, are on a log-scale, so we need to make sure to get them back to a normal scale. We will save this process error as an multiplicative factor in an `FLQuant`.
#' 
## ----dpi=300-------------------------------------------------------------------------------------------
### create noise for process error
proc_res <- stock.n(stk_stf) %=% 0 ### template FLQuant
set.seed(3) ### set random number seed
### create noise by using the SDs
proc_res[] <- stats::rnorm(n = length(proc_res), mean = 0, 
                           sd = uncertainty$proc_error)
### the proc_res values are for log numbers -> exponentiate
proc_res <- exp(proc_res)
### proc_res is a factor by which the numbers at age are multiplied

### for historical period, numbers already include process error from SAM
### -> remove
proc_res[, dimnames(proc_res)$year <= 2017] <- 1

### remove deviation for first age class (recruits)
### the recruitment uncertainty is defined with the recruitment model
proc_res[1, ] <- 1

plot(window(proc_res, start = 2010))

#' 
#' ## Intermediate year in operating model
#' 
#' As mentioned above, data for cod exist up to 2017. However, a catch advice for 2018 already exists. Therefore, we project the OM to 2018 and assume the catch advice is taken.
#' 
## ----dpi=300-------------------------------------------------------------------------------------------
### set target
### the target is set twice (2018 and 2019)
### the second target is arbitrary and only included so that we can get 
### the SSB after fishing in 2018 (SSB at the start of 2019)
ctrl <- fwdControl(data.frame(year = 2018:2019, 
                              quant = "catch", 
                              value = 53058))
### project forward for intermediate year (2018)
stk_int <- stk_stf
stk_int[] <- fwd(stk_stf, control = ctrl, sr = sr, deviances = sr_res,
                 maxF = 5)[]

### add (survival) process noise
stock.n(stk_int) <- stock.n(stk_int) * proc_res
stock(stk_int)[] <- computeStock(stk_int)

### create stock for MSE simulation
stk_fwd <- stk_stf
### insert values for 2018
stk_fwd[, ac(2018)] <- stk_int[, ac(2018)]
### insert stock numbers for 2019 in order to calculate SSB at beginning of 
### 2019
stock.n(stk_fwd)[, ac(2019)] <- stock.n(stk_int)[, ac(2019)]
stock(stk_fwd)[, ac(2019)] <- computeStock(stk_fwd[, ac(2019)])

plot(stk_fwd[, ac(2010:2019)], probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = c(2017.5, 2018.5), linetype = "dashed")

#' 
#' ## Observations
#' 
#' In the MSE, the observation are generated from the OM. These observations are then passed to the stock assessment in the MSE loop to get the perceived status of the stock. We need to prepare an `FLStock` which will contain these observations. 
#' 
#' ### Biological data
#' 
#' The real values from the OM are unknown. For biological data, the observed stock will simply use the average from the historical period that has been used to generate the OM values.
#' 
## ----warning = FALSE, message = FALSE, dpi=300---------------------------------------------------------
### base on OM stock
stk0 <- stk_fwd

### projection years
proj_yrs <- 2018:range(stk0)[["maxyear"]]

### use means of sampled values for projection period
catch.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(catch.wt(stk0)[, ac(sample_yrs)])
landings.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(landings.wt(stk0)[, ac(sample_yrs)])
discards.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(discards.wt(stk0)[, ac(sample_yrs)])
stock.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(stock.wt(stk0)[, ac(sample_yrs)])
m(stk0)[, ac(proj_yrs)] <- yearMeans(m(stk0)[, ac(sample_yrs)])
### maturity starts one year later because there are data for 2018
mat(stk0)[, ac(proj_yrs[-1])] <- yearMeans(mat(stk0)[, ac(sample_yrs)])

### remove stock assessment results
stock.n(stk0)[] <- stock(stk0)[] <- harvest(stk0)[] <- NA

#' 
#' ### Catch
#' 
#' The stock assessment will require catch observations. The observed catches are unlikely to be exactly the ones from the OM, so we can add some noise. SAM provides an estimates of this.
## ----dpi=300-------------------------------------------------------------------------------------------
### take estimates from SAM
### assume catch observed by SAM in projection is log-normally distributed
### around operating model catch

### create noise for catch
set.seed(5)
catch_res <- catch.n(stk_fwd) %=% 0 ### template FLQuant
catch_res[] <- stats::rnorm(n = length(catch_res), mean = 0, 
                            sd = uncertainty$catch_sd)
### exponentiate
catch_res <- exp(catch_res)
### catch_res is a factor by which the numbers at age are multiplied

### for historical period, pass on the catch observed in reality
### -> remove deviation
catch_res[, dimnames(catch_res)$year <= 2017] <- 
  window(catch.n(stk_orig), end = 2017) / window(catch.n(stk_fwd), end = 2017)

plot(catch_res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))

#' 
#' 
#' ## Survey indices
#' 
#' Two survey indices are used for cod; IBTS Q1 and IBTS Q3. We will be modelling both for the MSE.
#' 
#' Surveys are simulated from the stock numbers of the OM. SAM estimates the catchability of the two surveys, and we can use them to model the surveys.
#' 
## ------------------------------------------------------------------------------------------------------
### use real FLIndices object as template
idx <- cod4_idx
### extend for simulation period
idx <- window(idx, end = dims(stk_fwd)$maxyear)
### add replicates
idx <- lapply(idx, propagate, n)

### insert catchability
for (idx_i in seq_along(idx)) {
  index.q(idx[[idx_i]])[] <- uncertainty$survey_catchability[[idx_i]]
}
### index weights
for (idx_i in seq_along(idx)) {
  ### use weights from index - resample
  ### (same approach as for catch and stock weights)
  ### observations: average weight
  catch.wt(idx[[idx_i]])[, ac(proj_yrs)] <- 
    yearMeans(catch.wt(idx[[idx_i]])[, ac(sample_yrs)])
}
### create copy of index with original values
idx_raw <- lapply(idx ,index)

#' 
#' `calc_survey` is defined in `funs_MSE.R` and calculates the survey indices from the OM:
#' 
## ------------------------------------------------------------------------------------------------------
### calculate index values
### use_q = TRUE means the survey index values I(a,y) are calculated from the 
### OM numbers at age N(a,y) multiplied by the catchability q(a,y)
### use_time = TRUE means the survey index values are calculated at the time
### of the survey in the year, i.e. reduced by F and M until then
idx <- calc_survey(stk = stk_fwd, idx = idx, use_q = TRUE, use_time = TRUE, 
                   use_wt = FALSE)

#' 
#' `idx` is a perfect representation of the indices derived from the OM without observation uncertainty. When running the MSE, we need to include observation uncertainty. Fortunately, SAM also provides estimates of this uncertainty.
#' 
## ------------------------------------------------------------------------------------------------------
### create template
idx_dev <- lapply(idx, index)
### create random noise based on sd
set.seed(4)
for (idx_i in seq_along(idx_dev)) {
  ### insert sd
  idx_dev[[idx_i]][] <- uncertainty$survey_sd[[idx_i]]
  ### noise
  idx_dev[[idx_i]][] <- stats::rnorm(n = length(idx_dev[[idx_i]]),
                                     mean = 0, sd = idx_dev[[idx_i]])
  ### exponentiate
  idx_dev[[idx_i]] <- exp(idx_dev[[idx_i]])
}

#' 
#' For the historical period, we want to get the index values observed in reality. So we need to modify the residuals.
## ------------------------------------------------------------------------------------------------------
### modify residuals for historical period so that index values passed to 
### stock assessment are the ones observed in reality
### IBTS Q1, values up to 2018
idx_dev$IBTS_Q1_gam[, dimnames(idx_dev$IBTS_Q1_gam)$year <= 2018] <- 
  idx_raw$IBTS_Q1_gam[, dimnames(idx_raw$IBTS_Q1_gam)$year <= 2018] /
  index(idx$IBTS_Q1_gam)[, dimnames(idx$IBTS_Q1_gam@index)$year <= 2018]
### IBTS Q3, values up to 2017
idx_dev$IBTS_Q3_gam[, dimnames(idx_dev$IBTS_Q3_gam)$year <= 2017] <- 
  idx_raw$IBTS_Q3_gam[, dimnames(idx_raw$IBTS_Q3_gam)$year <= 2017] /
  index(idx$IBTS_Q3_gam)[, dimnames(idx$IBTS_Q3_gam@index)$year <= 2017]

#' 
#' Lets visualise this:
## ----dpi=300-------------------------------------------------------------------------------------------
as.data.frame(FLQuants(cod4_q1 = index(cod4_idx$IBTS_Q1_gam), 
                       cod4_q3 = index(cod4_idx$IBTS_Q3_gam),
                       sim_q1 = (index(idx$IBTS_Q1_gam)),
                       sim_q3 = (index(idx$IBTS_Q3_gam)))) %>%
  mutate(survey = ifelse(grepl(x = qname, pattern = "*_q1$"), "Q1", "Q3"),
         source = ifelse(grepl(x = qname, pattern = "^sim*"), "sim", "data")) %>%
  filter(year <= 2019) %>%
  ggplot(aes(x = year, y = data, colour = source)) +
  facet_grid(paste("age", age) ~ paste("IBTS", survey), scales = "free_y") +
  stat_summary(fun = quantile, fun.args = 0.25, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = quantile, fun.args = 0.75, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = median, geom = "line") +
  labs(y = "index")

#' 
#' 
#' ## Save
#' 
#' This concludes the conditioning of the OM. Lets save the results so that we can use them later.
#' 
## ------------------------------------------------------------------------------------------------------
### save in OM folder
path <- "OM_files/"
dir.create(path)

### stock
saveRDS(stk_fwd, file = paste0(path, "stk.rds"))
### stock recruitment
saveRDS(sr, file = paste0(path, "sr.rds"))
### recruitment residuals
saveRDS(sr_res, file = paste0(path, "sr_res.rds"))
### process error residuals
saveRDS(proc_res, file = paste0(path, "proc_res.rds"))
### surveys
saveRDS(idx, file = paste0(path, "idx.rds"))
saveRDS(idx_dev, file = paste0(path, "idx_dev.rds"))
### catch noise
saveRDS(catch_res, file = paste0(path, "catch_res.rds"))
### process error
saveRDS(proc_res, file = paste0(path, "proc_res.rds"))
### observed stock
saveRDS(stk0, file = paste0(path, "stk0.rds"))

### save image with all objects
save.image(file = paste0(path, "image.RData"))

