One year in an MSE: OM & MP - solution
================

1.  Go through [6_OM_and_MP.md](6_OM_and_MP.md) and run the code.

See [`6_OM_and_MP.md`](6_OM_and_MP.md).

2.  Replace the ICES MSY rule with the chr rule

Tutorial 6 used the ICES MSY rule as the MP. This is a model-based MP
and applicable to ICES category 1 data-rich stocks.

For ICES category 3 data-limited stocks, ICES uses empirical
(model-free) harvest control rules. One of these is the chr rule. The
chr rule is a harvest rate-based HCR and uses the relative harvest rate
(catch divided by a biomass index). It is defined as:

$$A_{y+1} = I \times HR \times b$$

where $A_{y+1}$ is the new catch advice, $I$ the most recent biomass
index value, $HR$ the harvest rate target, and $b$ a biomass safeguard.
The biomass safeguard reduces the catch advice when the biomass index
falls below a trigger value $I_\text{trigger}$:

$$b = \text{min}\left(1, I/I_\text{trigger} \right)$$

To implement the chr rule, use the code from tutorial 6 and change it
where needed (change/remove/add). Here are some hints for the different
parts:

*Observations*

Use the Q1 survey (`IBTS_Q1_gam`) to derive the biomass index.

So far, the two indices are numbers at age. However, the index objects
also contains the weights at age in the `catch.wt` slot. A biomass index
can be created my multiplying the numbers at age with the weights at age
(`index(some_index) * catch.wt(some_index)`) and summing up the values
over all ages (`quantSums()`).

*Estimator*

The chr rule is an empirical harvest control rule and does not need a
stock assessment, i.e. SAM can be removed.

*HCR parameters*

For $I_\text{trigger}$, use the lowest observed (i.e. `idx0`) biomass
index value and multiply it with 1.4.

For the target harvest rate, calculate the historical harvest rates
(observed catch, i.e. from `stk0` and divide it by the observed biomass
index values). Then, use the last harvest rate value as a target.

*HCR*

The chr rule has the same hockey-stick shape as the ICES MSY rule, but
uses the biomass index directly and the output is a catch value.

The chr rule includes a stability clause, which restricts changes in the
catch advice to +20% and -30%, relative to the previous catch advice.
However, it is only applied if the biomass index is at or above the
trigger value.

*Background reading (optional)*

For more details on the chr rule, see

> ICES. 2024. ICES Guidelines - Advice rules for stocks in category 2
> and 3. Version 2. ICES Guidelines and Policies - Advice Technical
> Guidelines. 30 pp. <https://doi.org/10.17895/ices.pub.26056306>

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2022. Exploring a relative harvest rate strategy for moderately
> data-limited fisheries management. *ICES Journal of Marine Science*,
> 79: 1730–1741. <https://doi.org/10.1093/icesjms/fsac103>.

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2023. Risk equivalence in data‐limited and data‐rich fisheries
> management: An example based on the ICES advice framework. *Fish and
> Fisheries*, 24: 231–247. <https://doi.org/10.1111/faf.12722>.

## Preparation - *unchanged*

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

## Start the year - *unchanged*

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

#### OM - Observations - fishery data - *unchanged*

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

![](6_OM_and_MP_solution_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

#### OM - Observations - surveys - *change: add biomass index*

The chr rule uses a biomass index. We can get this by multiplying the
stock numbers at age with the weight at age, and summing this up over
all ages.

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

### NEW - add another slot for biomass index
### use the Q1 survey as the biomass index
idxB <- FLIndex(index = quantSums(index(idx0$IBTS_Q1_gam) *
                            catch.wt(idx0$IBTS_Q1_gam)),
                name = "idxB", desc = "Biomass index derived from IBTS_Q1_gam")
idx0 <- FLIndices(IBTS_Q1_gam = idx0$IBTS_Q1_gam,
                  IBTS_Q3_gam = idx0$IBTS_Q3_gam,
                  idxB = idxB)




### plot biomass index
plot(idxB) + ylim(c(0, NA))
```

![](6_OM_and_MP_solution_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

Now we have all the observations required for the management procedure.

------------------------------------------------------------------------

## Management procedure (MP)

### MP - Estimator (SAM stock assessment) - *removed*

The chr rule is an empirical MP and does not need a stock assessment.

### MP - decision rule (HCR)

#### MP - HCR parameterisation - *changed*

The chr rule has two control parameters, the target harvest rate and a
biomass index trigger value.

We will use an arbitrary harvest rate target here, based on the last
harvest rate from 2017:

``` r
### calculate historical harvest rates (catch divided by biomass index)
hr <- catch(stk0)[, ac(1983:2018)]/index(idx0$idxB)
plot(hr) + ylim(c(0, NA))
```

    ## Warning: Removed 10 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 10 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 10 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).
    ## Removed 10 rows containing non-finite outside the scale range
    ## (`stat_fl_quantiles()`).

![](6_OM_and_MP_solution_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
### define target
HRtrgt <- hr[, ac(2017)]
HRtrgt
```

    ## An object of class "FLQuant"
    ## iters:  10 
    ## 
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2017          
    ##   all 5.04(6.58e-16)
    ## 
    ## units:  NA

The standard definition of the biomass index trigger value is to use the
lowest observed index value and multiply it by 1.4.

``` r
### calculate historical harvest rates (catch divided by biomass index)
Itrigger <- min(index(idx0$idxB)) * 1.4
Itrigger
```

    ## [1] 3751.888

Now can define the HCR control parameters

``` r
### define HCR parameters
hcrpars <- FLPar(Itrigger = Itrigger, 
                 HRtrgt = HRtrgt,
                 iter = 10)
```

#### MP - HCR - *changed*

The HCR defines the fisheries target.

The chr rule is similar to the ICES MSY rule (hockey-stick shape) but
returns a catch value instead of a fishing mortality.

``` r
### biomass safeguard
### compare last biomass index to trigger value
b_status <- tail(index(idx0$idxB))/hcrpars["Itrigger"]
b <- ifelse(b_status < 1, b_status, 1)
c(b)
```

    ##  [1] 1 1 1 1 1 1 1 1 1 1

``` r
### calculate advice
advice <- tail(index(idx0$idxB)) * hcrpars["HRtrgt"] * b

### convert into FLQuant and set year
advice <- FLQuant(c(advice), 
                  dimnames = list(year = ay + 1, iter = seq(dim(hcrpars)[2])))
```

The chr rule includes a stability clause. This cap restricts changes in
the catch advice to +20% and -30%. However, the cap is only applied is
the biomass index is above the trigger value, i.e. when the biomass
safeguard (`b`) is 1.

In ICES, the new advice is compared to the previous advice. In this
simplified simulation, there is no implementation error, so we can use
the previous catch as a proxy for the previous advice.

``` r
### previous advice - use catch as proxy
advice_last <- catch(stk0)[, ac(2017)]
### compare new advice to previous advice
advice_ratio <- advice/advice_last

### check if stability clause needs to be applied
### we need to check this for every replicate
pos_check <- which(b == 1)
pos_check ### replicates that need to be checked
```

    ##  [1]  1  2  3  4  5  6  7  8  9 10

``` r
### find replicates where advice is too high
pos_upper <- which(advice_ratio > 1.2)
pos_upper <- intersect(pos_check, pos_upper)
pos_upper
```

    ## integer(0)

``` r
### and cap those
advice[,,,,, pos_upper] <- advice_last[,,,,, pos_upper] * 1.2

### find replicates where advice is too low
pos_lower <- which(advice_ratio < 0.7)
pos_lower <- intersect(pos_check, pos_lower)
pos_lower
```

    ##  [1]  1  2  3  4  5  6  7  8  9 10

``` r
### and cap those
advice[,,,,, pos_lower] <- advice_last[,,,,, pos_lower] * 0.7

advice
```

    ## An object of class "FLQuant"
    ## iters:  10 
    ## 
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## quant 2019          
    ##   all 32458(2.7e-12)
    ## 
    ## units:  NA

Now we can define the control object

``` r
ctrl <- fwdControl(advice, quant = "catch")
```

#### MP - catch advice - *removed*

The HCR already returned a catch value and there is nothing else to do.

------------------------------------------------------------------------

## OM

The catch advice from the MP can be returned to the OM.

### OM - Implementation error - *unchanged*

We could add some error to the catch target, such as random noise or
some kind of bias (e.g. to simulate the fishery exceeds quotas or that
the quotas do not follow the scientific recommendations). For
simplicity, we do not include this here, i.e. the realised catch
corresponds to the catch advice defined above (and stored in `ctrl`).

### OM - Fishery & population dynamics - *unchanged*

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

![](6_OM_and_MP_solution_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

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

![](6_OM_and_MP_solution_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->
