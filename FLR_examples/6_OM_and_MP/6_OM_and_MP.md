One year in an MSE: OM & MP
================

## Introduction

This document shows what is happening in one year of an MSE loop. This
includes the processes of the operating model (fishery, stock dynamics,
data generation) and the management procedure (estimation model and
harvest control rule). This tutorial illustrates the principle outside
an MSE loop but we will adapt the code later so that it can be used
within an MSE loop.

This procedure is based on the MSE developed for North Sea cod at ([ICES
WKNSMSE 2019](http://doi.org/10.17895/ices.pub.5090)).

## Preparation

Preparing the R session:

``` r
library(FLCore) ### core functionality
library(FLasher) ### for projections
library(ggplotFL) ### for plotting
library(stockassessment) ### for replicating the SAM stock assessment
library(FLfse) ### for running SAM in FLR
library(mse) ### for FLR's mse objects
library(dplyr)
library(tidyr)
source("funs_MSE.R") ### functions used in MSE

### for reproducibility set a random number seed
set.seed(1)
```

We will use the objects created during the previous session (operating
model conditioning). These objects are provided again in the `OM_files`
directory.

``` r
### the OM stock
stk <- readRDS("OM_files/stk.rds")
### the observed stock
stk0 <- readRDS("OM_files/stk0.rds")
### the stock-recruitment model
sr <- readRDS("OM_files/sr.rds")
### catch residuals
catch_res <- readRDS("OM_files/catch_res.rds")
### process error
proc_res <- readRDS("OM_files/proc_res.rds")
### surveys
idx <- readRDS("OM_files/idx.rds")
### survey uncertainty
idx_dev <- readRDS("OM_files/idx_dev.rds")
### SAM initial parameters
par_ini <- readRDS("OM_files/sam_initial.rds")
### SAM model configuration
conf <- readRDS("OM_files/cod4_conf.rds")

### convert input objects to follow FLR's mse logic
### observations
observations <- list(stk = stk0, idx = idx)
### deviances
deviances <- list(stk = list(catch.dev = catch_res),
                  idx = idx_dev)
```

## Start the year

We assume the usual ICES advice cycle. That means the stock assessment
is run in an intermediate year and advice is provided for the following
year. Catch data is available up to the year before the intermediate
year. Survey data is generally available until the year before the
intermediate year but for quarter 1 surveys, also for the intermediate
year.

``` r
### set current (intermediate) year
ay <- 2018
### catch timing relative to ay
catch_timing <- -1 ### catch available to ay-1
### index timing relative to ay
idx_timing <- c(0, -1) ### IBTS Q1 available to ay, IBTS Q3 to ay-1
```

## Operating model

### OM - Observations

#### OM - Observations - fishery data

First, lets set up the observed stock. We can use `stk0` but need to
update catches.

``` r
### get template for observed stock
stk0 <- observations$stk
### update fishery data
catch.n(stk0) <- catch.n(stk)
catch(stk0) <- catch(stk)
discards.n(stk0) <- discards.n(stk)
discards(stk0) <- discards(stk)
landings.n(stk0) <- landings.n(stk)
landings(stk0) <- landings(stk)
```

`stk0` contains now perfect catch observations and we need to add
uncertainty (observation error), stored in `deviances$stk$catch.dev`.

``` r
### add uncertainty to catch
### implement for catch at age
catch.n(stk0) <- catch.n(stk) * deviances$stk$catch.dev
### split catch into discards and landings, based on landing fraction
landings.n(stk0) <- catch.n(stk0) * (landings.n(stk) / catch.n(stk))
discards.n(stk0) <- catch.n(stk0) * (1 - landings.n(stk) / catch.n(stk))
### update total catch/discards/landings
catch(stk0) <- computeCatch(stk0)
landings(stk0) <- computeLandings(stk0)
discards(stk0) <- computeDiscards(stk0)
```

Only keep catch data which is available to the assessment in `ay`

``` r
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

### compare OM and MP catch
plot(window(FLQuants("catch_reality" = catch(stk), 
                     "observed_catch" = catch(stk0)), start = 2000), 
     probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

    ## Warning: Removed 110 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 110 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 110 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 110 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

#### OM - Observations - surveys

Now we need to update the survey indices with data from the OM. The
function `calc_survey()` is defined in [`funs_MSE.R`](%60funs_MSE.R%60)
and the same we used in the previous session for creating the OMs.

``` r
### update index
observations$idx <- calc_survey(stk = stk, idx = observations$idx)
### prepare the observed index
idx0 <- observations$idx
### add observation uncertainty to both indices
idx0 <- lapply(seq_along(idx0), function(idx_i) {
  idx_tmp <- idx0[[idx_i]]
  index(idx_tmp) <- index(idx_tmp) * deviances$idx[[idx_i]]
  return(idx_tmp)
})
### restrict years for indices based on timing
idx0 <- lapply(seq_along(idx0), function(x) {
  window(idx0[[x]], end = ay + idx_timing[x])
})
idx0 <- FLIndices(idx0) ### restore class
names(idx0) <- names(observations$idx) ### and names

### plot indices
as.data.frame(FLQuants(cod4_q1 = index(observations$idx$IBTS_Q1_gam), 
                       cod4_q3 = index(observations$idx$IBTS_Q3_gam),
                       sim_q1 = (index(idx0$IBTS_Q1_gam)),
                       sim_q3 = (index(idx0$IBTS_Q3_gam)))) %>%
  mutate(survey = ifelse(grepl(x = qname, pattern = "*_q1$"), "Q1", "Q3"),
         source = ifelse(grepl(x = qname, pattern = "^sim*"), 
                         "observed", "reality")) %>%
  #filter(year <= 2019) %>%
  ggplot(aes(x = year, y = data, colour = source)) +
  facet_grid(paste("age", age) ~ paste("IBTS", survey), scales = "free_y") +
  stat_summary(fun = quantile, fun.args = 0.25, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = quantile, fun.args = 0.75, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = median, geom = "line") +
  labs(y = "index")
```

    ## Warning: Removed 810 rows containing non-finite outside the scale range
    ## (`stat_summary()`).
    ## Removed 810 rows containing non-finite outside the scale range
    ## (`stat_summary()`).
    ## Removed 810 rows containing non-finite outside the scale range
    ## (`stat_summary()`).

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

Now we have all the observations required for the management procedure.

------------------------------------------------------------------------

## Management procedure (MP)

### MP - Estimator (SAM stock assessment)

We can run SAM with `FLfse`’s `FLR_SAM`. This will run SAM independently
for each replicate of the OM. To speed up SAM, we also provide
additional arguments and initial parameter estimates.

``` r
### fit SAM to provided data
fit <- FLR_SAM(stk = stk0, idx = idx0, conf = conf, par_ini = par_ini,
               newtonsteps = 0, rel.tol = 1e-3)
length(fit) ### fit is a list of the 10 model fits
```

    ## [1] 10

``` r
### convert into FLStock
stk0 <- SAM2FLStock(object = fit, stk = stk0)

plot(stk0, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

We now have estimates up to 2018. However, when we apply the HCR later,
we need to know if the SSB is below MSY Btrigger in 2019. So, we need to
do a first short-term forecast to get the stock numbers in 2019. We can
use SAM’s `forecast` function for that, but need to do this for each
replicate.

``` r
### extend stk0
lst_yr <- range(stk0)[["maxyear"]]
stk0 <- window(stk0, end = 2019)
### define some forecast parameters
yrs <- 2018:2019
fscale <- c(1, 1)
ave.years <- 2015:2018
rec.years <- 1998:2017
overwriteSelYears <- 2015:2017
### do forecast for all replicates
fc <- foreach(fit_i = fit, iter_i = seq_along(fit),
              .errorhandling = "pass") %do% { 
  fc_i <- stockassessment::forecast(fit = fit_i, fscale = fscale, 
                                    ave.years = ave.years, 
                                    rec.years = rec.years, 
                                    overwriteSelYears = overwriteSelYears,
                                    splitLD = TRUE, savesim = TRUE)
  ### get numbers at age for all forecast years
  numbers <- lapply(seq(2), function(x) {
    ### index for numbers at age
    idx <- seq(length(fit_i$conf$keyLogFsta[1, ]))
    ### get simulated numbers
    n <- exp(fc_i[[x]]$sim[, idx])
    ### median
    apply(n, 2, median)
  })
  numbers <- do.call(cbind, numbers)
  return(list(stock.n = numbers))
}
### get numbers
fc_stock.n <- lapply(fc, "[[", "stock.n")
### insert stock numbers
for (iter_i in seq(dim(stk0)[6])) {
  stock.n(stk0)[, ac(yrs),,,, iter_i] <- fc_stock.n[[iter_i]]
}
### extend stock characteristics required for calculation of SSB, weights, etc.
### find years to fill
yrs_fill <- setdiff(yrs, lst_yr)
stock.wt(stk0)[, ac(yrs_fill)] <- yearMeans(stock.wt(stk0)[, ac(ave.years)])
m(stk0)[, ac(yrs_fill)] <- yearMeans(m(stk0)[, ac(ave.years)])
mat(stk0)[, ac(yrs_fill)] <- yearMeans(mat(stk0)[, ac(ave.years)])
harvest.spwn(stk0)[, ac(yrs_fill)] <- 
  yearMeans(harvest.spwn(stk0)[, ac(ave.years)])
m.spwn(stk0)[, ac(yrs_fill)] <- yearMeans(m.spwn(stk0)[, ac(ave.years)])
harvest(stk0)[, ac(yrs_fill)] <- yearMeans(harvest(stk0)[, ac(ave.years)])

plot(stk0, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

The stock assessment is now complete.

### MP - decision rule (HCR)

#### MP - HCR parameterisation

Before we can apply the HCR, we need to define its parameters. Ftrgt is
target for F. MSY Btrigger is the SSB threshold value where F is reduced
when SSB falls below it.

``` r
### define HCR parameters
hcrpars <- FLPar(Btrigger = 150000, ### 
                 Ftrgt = 0.31,
                 iter = 10)
```

#### MP - HCR

The HCR defines the fisheries target. Here, we use the normal ICES MSY
rule.

First, we need to check the terminal SSB relative to Btrigger.

``` r
### SSB status (last year only) relative to Btrigger
Btrigger <- hcrpars["Btrigger"]
status_Btrigger <- tail(ssb(stk0), 1) / Btrigger 

summary(status_Btrigger)
```

    ## An object of class "FLQuant" with:
    ## 
    ## dim:    age year unit season area iter 
    ##         1   1    1    1      1    10 
    ## units:  NA 
    ## 
    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    %NAs 
    ##    0.76    0.76    0.76    0.76    0.76    0.76    0.00

If SSB \< Btrigger, the target F needs to be reduced, but it can never
be increased.

``` r
mult <- ifelse(status_Btrigger < 1, status_Btrigger, 1)
```

We can define the new Ftrgt (by replicate)

``` r
### new target
Ftrgt <- hcrpars["Ftrgt"]
Ftrgt <- c(Ftrgt) * mult
```

and create a target for a forecast

``` r
### create ctrl object
ctrl <- fwdControl(Ftrgt, quant = "f")
ctrl
```

    ## An object of class "fwdControl"
    ##  (step) year quant biol min        value max
    ##       1 2019     f    1  NA 0.235(0.000)  NA
    ##    iters:  10

#### MP - catch advice

The previous section gave us the fishing target in terms of F. Now we
need to perform another short-term forecast with SAM to convert this
into a catch advice value. The forecast is based again on the SAM model
`fit`.

``` r
### use the same settings as for previous forecast:
ave.years <- 2015:2018
rec.years <- 1998:2017
overwriteSelYears <- 2015:2017
### do forecast for all replicates
fc <- foreach(fit_i = fit, iter_i = seq_along(fit),
              .errorhandling = "pass") %do% { 
  fscale <- c(1, NA) ### F status quo for first year
  fval <- c(NA, ctrl$value[iter_i]) ### Ftrgt in second year
  fc_i <- stockassessment::forecast(fit = fit_i, 
                                    fscale = fscale, fval = fval,
                                    ave.years = ave.years, 
                                    rec.years = rec.years, 
                                    overwriteSelYears = overwriteSelYears,
                                    splitLD = TRUE, savesim = TRUE)
  ### return forecast summary table
  return(attr(fc_i, "tab"))
}

### extract catch target
catch_target <- sapply(fc, function(x) {
    return(x[ac(ay + 1), "catch:median"])
})
### update ctrl object
ctrl <- fwdControl(FLQuant(catch_target, 
                           dimnames = list(year = ctrl$year, 
                                           iter = seq_along(catch_target))),
                   quant = "catch")
ctrl
```

    ## An object of class "fwdControl"
    ##  (step) year quant biol min              value max
    ##       1 2019 catch    1  NA 27783.000(228.320)  NA
    ##    iters:  10

This is the end of the MP and the outcome is a catch advice.

------------------------------------------------------------------------

## OM

The catch advice from the MP can be returned to the OM.

### OM - Implementation error

We could add some error to the catch target, such as random noise or
some kind of bias (e.g. to simulate the fishery exceeds quotas or that
the quotas do not follow the scientific recommendations). For
simplicity, we do not include this here, i.e. the realised catch
corresponds to the catch advice defined above (and stored in `ctrl`).

### OM - Fishery & population dynamics

The realised catch (stored in `ctrl`) can now be implemented into the
OM.

``` r
### project forward with FLasher::fwd
stk[] <- fwd(object = stk, control = ctrl, 
             sr = sr, 
             deviances = residuals(sr),
             maxF = 5)

plot(window(stk, end = 2020), probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)
```

    ## Warning: Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

This was a deterministic projection. In order to mimic the dynamics of
SAM, we need to include the (survival) process error.

``` r
### projected years
yrs_new <- seq(from = ctrl$year, to = range(stk)[["maxyear"]])
### implement process error
stock.n(stk)[, ac(yrs_new)] <- 
  stock.n(stk)[, ac(yrs_new)] * proc_res[, ac(yrs_new)]
### update stock biomass
stock(stk) <- computeStock(stk)

plot(window(stk, end = 2020), probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)
```

    ## Warning: Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 30 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).

![](6_OM_and_MP_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

This concludes the tutorial. In a real MSE set-up, we would move the
code into several functions, representing the modules of an MSE. We will
do this in the next tutorial.
