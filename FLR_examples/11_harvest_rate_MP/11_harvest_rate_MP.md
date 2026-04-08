Use a data-limited harvest rate MP
================

## Introduction

This tutorial will take the cod MSE and replace the management procedure
(the ICES MSY rule) with a data-limited method - a harvest rate rule.

## Preparation

Preparing the R session (as before):

``` r
library(FLCore) ### core functionality
library(FLasher) ### for projections
library(ggplotFL) ### for plotting
#library(stockassessment) ### for replicating the SAM stock assessment
#library(FLfse) ### for running SAM in FLR
library(mse) ### for FLR's mse objects
library(foreach)
library(dplyr)
library(tidyr)
source("MSE_functions/funs_MSE.R") ### functions used in MSE
```

We will use the input object created in tutorial
[7_FLR_MSE](../7_FLR_MSE/7_FLR_MSE.md). This object is provided again in
the [`OM_files`](OM_files/) directory.

``` r
### load input object
input <- readRDS("OM_files/input.rds")
```

## Operating model

### OM - Fishery & population dynamics

The operating model (`FLom`, includes the biological stock and fishery,
recruitment model, and the projection module, including survival process
error) can stay the same:

``` r
input$om
```

    ## An object of class "FLom"
    ## 
    ## name:  
    ## stock:
    ##   dims: age  year    unit    season  area    iter
    ##      6   66  1   1   1   10  
    ##   ages: 1 - 6+
    ##   years: 1963 - 2028
    ##   rec: NA - NA  (1000) 
    ##   ssb: NA - NA  (t) 
    ##   catch: NA - NA  (t) 
    ##   fbar: 0.42 - 1.08  (f) 
    ## sr: 
    ##   model:  segreg 
    ##   params: 
    ##      a   b   
    ##      3.876028    47871.47    
    ##   refpts: 
    ##          
    ##      NA  
    ## projection: 
    ##   method: NULL

### OM - observations

The observations module needs some minor tweaks:

``` r
input$oem
```

    ## Observation Error Model
    ## Observations of: stk idx 
    ## 
    ## Deviances for stk:
    ## An object of class "FLQuants"
    ## 
    ## Elements: catch.dev 
    ## 
    ## Name: catch.dev 
    ##  dim  :  6 66 1 1 1 10 
    ##  quant:  age 
    ##  units:   
    ## 
    ##  Min    :  0.1467763 
    ##  1st Qu.:  0.9697877 
    ##  Mean   :  1.029952 
    ##  Median :  0.9984678 
    ##  3rd Qu.:  1.023018 
    ##  Max    :  3.716034 
    ##  NAs    :  0 %
    ##  
    ## 
    ## Deviances for idx:
    ## An object of class "FLQuants"
    ## 
    ## Elements: IBTS_Q1_gam IBTS_Q3_gam 
    ## 
    ## Name: IBTS_Q1_gam 
    ##  dim  :  5 46 1 1 1 10 
    ##  quant:  age 
    ##  units:   
    ## 
    ##  Min    :  0.1424374 
    ##  1st Qu.:  0.8266344 
    ##  Mean   :  1.048198 
    ##  Median :  0.9973704 
    ##  3rd Qu.:  1.203335 
    ##  Max    :  3.66166 
    ##  NAs    :  0 %
    ## Name: IBTS_Q3_gam 
    ##  dim  :  4 37 1 1 1 10 
    ##  quant:  age 
    ##  units:   
    ## 
    ##  Min    :  0.3307665 
    ##  1st Qu.:  0.8227646 
    ##  Mean   :  1.040296 
    ##  Median :  0.9957482 
    ##  3rd Qu.:  1.20446 
    ##  Max    :  3.010686 
    ##  NAs    :  0 %
    ## 

The module contains two surveys (`IBTS_Q1_gam`, `IBTS_Q3_gam`) but we
only need one survey. Lets remove the Q1 survey:

``` r
input$oem@observations$idx <- input$oem@observations$idx[2]
input$oem@deviances$idx <- input$oem@deviances$idx[2]
input$oem@args$idx_timing <- input$oem@args$idx_timing[2]
input$oem
```

    ## Observation Error Model
    ## Observations of: stk idx 
    ## 
    ## Deviances for stk:
    ## An object of class "FLQuants"
    ## 
    ## Elements: catch.dev 
    ## 
    ## Name: catch.dev 
    ##  dim  :  6 66 1 1 1 10 
    ##  quant:  age 
    ##  units:   
    ## 
    ##  Min    :  0.1467763 
    ##  1st Qu.:  0.9697877 
    ##  Mean   :  1.029952 
    ##  Median :  0.9984678 
    ##  3rd Qu.:  1.023018 
    ##  Max    :  3.716034 
    ##  NAs    :  0 %
    ##  
    ## 
    ## Deviances for idx:
    ## An object of class "FLQuants"
    ## 
    ## Elements: IBTS_Q3_gam 
    ## 
    ## Name: IBTS_Q3_gam 
    ##  dim  :  4 37 1 1 1 10 
    ##  quant:  age 
    ##  units:   
    ## 
    ##  Min    :  0.3307665 
    ##  1st Qu.:  0.8227646 
    ##  Mean   :  1.040296 
    ##  Median :  0.9957482 
    ##  3rd Qu.:  1.20446 
    ##  Max    :  3.010686 
    ##  NAs    :  0 %
    ## 

To calculate a relative harvest rate, we need a biomass index. So far,
the index is only based on numbers at age. Therefore, we need weights at
age. Ideally, the weights should be modelled based on survey data. For
cod, the stock weights at age in the assessment are derived from survey
data, so we can simply copy the stock weights:

``` r
input$oem@observations$idx$IBTS_Q3_gam@catch.wt <- input$oem@observations$stk@stock.wt[ ac(1:4), ac(1992:2028)]
```

Now we can generate a biomass index:

``` r
idxB <- quantSums(input$oem@observations$idx$IBTS_Q3_gam@catch.wt * input$oem@observations$idx$IBTS_Q3_gam@index)
idxB0 <- quantSums(input$oem@observations$idx$IBTS_Q3_gam@catch.wt * input$oem@observations$idx$IBTS_Q3_gam@index * input$oem@deviances$idx$IBTS_Q3_gam)
plot(FLQuants(OM = idxB, observed = idxB0)) + ylim(c(0, NA))
```

    ## Warning: Removed 180 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 180 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 180 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 180 rows containing non-finite values (stat_fl_quantiles).

![](11_harvest_rate_MP_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

## Management procedure (MP)

We will use a data-limited (relative) harvest rate approach: “the
constant harvest rate (chr)” rule used by ICES for category 3
data-limited stocks. For details on the chr rule, see:

> ICES. 2022. ICES technical guidance for harvest control rules and
> stock assessments for stocks in categories 2 and 3. In *Report of ICES
> Advisory Committee, 2022. ICES Advice 2022, Section 16.4.11*, 20
> pp. International Council for the Exploration of the Sea (ICES).
> <https://doi.org/10.17895/ices.advice.19801564>.

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2022. Exploring a relative harvest rate strategy for moderately
> data-limited fisheries management. *ICES Journal of Marine Science*,
> 79: 1730–1741. <https://doi.org/10.1093/icesjms/fsac103>.

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2023. Risk equivalence in data‐limited and data‐rich fisheries
> management: An example based on the ICES advice framework. *Fish and
> Fisheries*, 24: 231–247. <https://doi.org/10.1111/faf.12722>.

The chr rule is defined as
$$A_{y+1} = I \times H_{\text{target}} \times b \times m$$

where $A_{y+1}$ is the new advice for year $y+1$, $I$ the most recent
value of a biomass index, $H_{\text{target}}$ a (relative) target
harvest rate, $b$ a biomass safeguard, $m$ a multiplier.

The harvest rate $H$ is calculated by dividing the catch $C$ by the
biomass index $I$:

``` r
### observed catch
C <- quantSums(input$oem@observations$stk@catch.n * input$oem@observations$stk@catch.wt * input$oem@deviances$stk$catch.dev)

### harvest rate: catch/biomass index
HR <- C[, ac(1992:2019)]/idxB[, ac(1992:2019)]

### plot
plot(FLQuants(catch = C, index = idxB0, `harvest rate` = HR)) + ylim(c(0, NA))
```

    ## Warning: Removed 200 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 200 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 200 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 200 rows containing non-finite values (stat_fl_quantiles).

![](11_harvest_rate_MP_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

The harvest rate $H$ is a *relative* harvest rate because the biomass of
the index does not correspond to the absolute biomass of the stock.
Multiplying $H$ with an index value $I$ leads to an absolute catch value
that can be used as a management measure.

In ICES, $H_{\text{target}}$ is defined by using catch length data to
find years where exploitation was likely not above $F_{\text{MSY}}$. For
the example in this tutorial, we (arbitrarily) use the last harvest rate
as a target (the value depends on the iteration/replicate):

``` r
Htarget <- c(HR[, ac(2018)])
plot(HR) + 
  ylim(c(0, NA)) + 
  geom_vline(xintercept = 2018) + 
  geom_hline(yintercept = c(Htarget), linetype = "dotted") +
  labs(y = "Harvest rate (catch/index)")
```

    ## Warning: Removed 10 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 10 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 10 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 10 rows containing non-finite values (stat_fl_quantiles).

![](11_harvest_rate_MP_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

The biomass safeguard $b$ reduces the catch advice when the index $I$
falls below the trigger value $I_\text{trigger}$. ICES defines
$I_\text{trigger}$ based on the lowest observed biomass index value
$I_{\text{loss}}$ as: $$I_\text{trigger} = 1.4 \times I_\text{loss}$$

``` r
### calculate Itrigger
Iloss <- min(idxB0, na.rm = TRUE)
Itrigger <-  Iloss * 1.4
plot(idxB0) + 
  ylim(c(0, NA)) + 
  geom_hline(yintercept = Iloss, linetype = "dotted") + 
  geom_hline(yintercept = Itrigger, linetype = "dashed") +
  labs(y = "Biomass index")
```

    ## Warning: Removed 90 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 90 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 90 rows containing non-finite values (stat_fl_quantiles).
    ## Removed 90 rows containing non-finite values (stat_fl_quantiles).

![](11_harvest_rate_MP_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

The multiplier $m$ is a tuning parameter and used to ensure that the chr
rule leads to long-term precautionary advice. By default, $m$ is set to
0.5.

``` r
### define multiplier
m <- 0.5
```

To implement this management procedure, we have to replace the ICES MSY
rule:

``` r
input$ctrl <- NULL
```

### MP - estimator

This MP is empirical, this means there is no stock assessment model. The
estimator only needs to return the age-agregated index value:

``` r
### estimator
est_hr <- function(stk, idx, tracking, args,
                   ...) {
  ay <- args$ay
  ### get biomass index
  idxB <- quantSums(idx[[1]]@index * idx[[1]]@catch.wt)
  ind <- FLQuants(idxB = idxB)
  return(list(stk = stk, tracking = tracking, ind = ind))
}
```

### MP - HCR parameterisation

The chr rule requires the target harvest rate, the index trigger value
and the multiplier:

``` r
phcr_hr <- function(tracking, args, Htarget, Itrigger, m,
                    ...){
  ### parameters needed in the HCR
  hcrpars <- FLPar(Htarget = Htarget, # target harvest rate
                   Itrigger = Itrigger, # index trigger value
                   m = m # multiplier
                   )
  ### return results
  return(list(tracking = tracking, hcrpars = hcrpars))
}
```

### MP - harvest control rule

The harvest control rule can be coded following the above equation as:

``` r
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
```

### MP - implementation

Unlike the ICES MSY rule, there is no need to conduct a short-term
forecast to convert the output of the harvest control rule into a catch
value. The output of the chr rule is already a catch value.

### MP - create object

Now we can create the MP object for use in the MSE:

``` r
### the functions are defined in a separate script
source("MSE_functions/funs_MSE_HR.R")

### create MP object
ctrl_mp <- mpCtrl(list(
  est = mseCtrl(method = est_hr),
  phcr = mseCtrl(method = phcr_hr,
                 args = list(Htarget = Htarget, 
                             m = 0.5, 
                             Itrigger = Itrigger)),
  hcr = mseCtrl(method = hcr_hr,
                args = list(interval = 1))
))

### insert into input object
input$ctrl <- ctrl_mp

### save input object
saveRDS(input, file = "OM_files/input_chr.rds")
```

That’s it!

## Run MSE

Now we can run the MSE:

``` r
# debugonce(input$ctrl$est@method)
# debugonce(input$ctrl$phcr@method)
# debugonce(input$ctrl$hcr@method)
# debugonce(goFish)
res <- do.call(mp, input)
```

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

``` r
plot(res)
```

![](11_harvest_rate_MP_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

This simulations runs very quickly because there is no assessment model
in the loop.
