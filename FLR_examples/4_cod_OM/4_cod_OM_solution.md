North Sea cod operating model based on SAM - solution
================

1.  Create the operating model (OM) from `4_cod_OM.md`

``` r
source("4_cod_OM.R")
```

2.  Use the OM from 1. and fish at Fmsy = 0.31 for the full projected
    period (without feedback).

``` r
library(FLCore)
library(FLasher)
library(ggplotFL)
### load objects
stk_fwd <- readRDS("OM_files/stk.rds")
sr <- readRDS("OM_files/sr.rds")
### create target
ctrl <- fwdControl(data.frame(year = 2019:2028, 
                              quant = "f", 
                              value = 0.31))
### fish
stk_fwd_short <- fwd(stk_fwd, control = ctrl, sr = sr, 
                     deviances = residuals(sr), maxF = 5)

plot(window(stk_fwd_short, start = 2010), 
     probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)
```

![](4_cod_OM_solution_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

3.  Create an alternative OM. Change the recruitment model and fit it to
    data starting in 1987 instead of 1998.

``` r
library(FLCore)
library(FLasher)
library(ggplotFL)
### load objects
stk_fwd <- readRDS("OM_files/stk.rds") ### stock
sr <- readRDS("OM_files/sr.rds") ### original recruitment model
sr_res <- readRDS("OM_files/sr_res.rds") ### original residuals

### use code from 1_cod_OM, only replace 1998 with 1987

### create FLSR to store recruitment model
sr_long <- as.FLSR(window(stk_fwd, start = 1987), model = "segreg")
### fit model individually to each replicate
sr_long <- fmle(sr_long, control = list(trace = 0)) ### trace = 0 turns off console output

### get residuals
yrs_res <- colnames(rec(sr_long))[which(is.na(iterMeans(rec(sr_long))))]
### use foreach to loop through replicates
sr_res_long <- foreach(iter_i = seq(dim(sr_long)[6])) %do% {
  set.seed(iter_i)
  ### get residuals for current iteration
  res_i <- c(FLCore::iter(residuals(sr_long), iter_i))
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
residuals(sr_long)[, yrs_res] <- unlist(sr_res_long)
### residuals are on log-scale
### exponentiate to get multiplicative factor
residuals(sr_long) <- exp(residuals(sr_long))
sr_res_long <- residuals(sr_long)

plot(FLQuants(short = sr_res, long = sr_res_long)) +
  ylim(0, NA)
```

![](4_cod_OM_solution_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

4.  Use the alternative OM from 3. and fish at Fmsy = 0.31. Compare the
    outcome with 2.

``` r
### create target
ctrl <- fwdControl(data.frame(year = 2019:2028, 
                              quant = "f", 
                              value = 0.31))
### fish
stk_fwd_long <- fwd(stk_fwd, control = ctrl, sr = sr_long, 
                    deviances = residuals(sr_long),
                    maxF = 5)

plot(window(FLStocks(default = stk_fwd_short, longer_rec = stk_fwd_long), 
            start = 2010), 
     probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)
```

![](4_cod_OM_solution_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->
