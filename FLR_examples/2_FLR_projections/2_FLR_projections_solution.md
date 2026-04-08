Forecasting with FLasher - exercises
================

## Preparation

Use the cod stock from `2_FLR_projections.Rmd` and the 10-year
projection as before:

``` r
library(FLCore) # core functionality
library(FLasher) # for projections
library(ggplotFL) # for plotting
stk <- readRDS("cod4.rds")
stk_stf <- window(stk, end = 2017) # cut off data after 2017
stk_stf <- stf(stk_stf, nyears = 10) # add 10 years
sr <- as.FLSR(stk, model = "segreg") # create FLSR
sr <- fmle(sr) 
```

## Exercises

1.  Fish F = 0.31 for 10 years (2018-2027).

``` r
ctrl <- data.frame(year = 2018:2027,
                   quant = "f",
                   value = 0.31)
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

2.  Fish a constant F for 10 years (2018-2027). Fish F = 0, 0.1, 0.2,
    … 1. Compare the outcomes. (tip: different stocks can be compared
    visually with `plot(FLStocks(stk1, stk2, ...))`).

``` r
f_trgts <- seq(from = 0, to = 1, by = 0.1)
stks <- lapply(f_trgts, function(x) {
  ctrl <- data.frame(year = 2018:2027,
                   quant = "f",
                   value = x)
  ctrl <- fwdControl(ctrl)
  stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
  return(stk_fwd)
})
stks <- FLStocks(stks)
names(stks) <- f_trgts
plot(stks)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

3.  Take the 2017 catch value (`catch(stk_stf)[, ac(2017)]`) and target
    the same catch in 2018-2027.

``` r
ctrl <- data.frame(year = 2018:2027,
                   quant = "catch",
                   value = 1,
                   relYear = 2017)
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

4.  Take the 2017 catch value (`catch(stk_stf)[, ac(2017)]`) and target
    the same catch in 2018-2027 - but assume discards are zero in
    2018-2027, i.e. the catch is only composed of landings (tip: the
    discard rate is stored in `discards.n`, and can be overwritten with
    0s in the forecast years).

``` r
# get total catch for 2017
tot_catch <- catch(stk)[, ac(2017)]
# we need to overwrite the discard rate for the projection period
# the discard rate is defined by the ratio between discard and landings numbers
# for the projection years
stk_stf_0_disc <- stk_stf
landings.n(stk_stf_0_disc)[, ac(2018:2027)] <- 1 # any value >0 is fine
discards.n(stk_stf_0_disc)[, ac(2018:2027)] <- 0 # needs to be 0

ctrl <- data.frame(year = 2018:2027,
                   quant = "catch",
                   value = c(tot_catch))
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf_0_disc, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
# plot landings and discards separately
catch_dis <- FLQuants(landings = landings(stk_fwd),
              discards = discards(stk_fwd),
              catch = catch(stk_fwd))
plot(window(catch_dis, start = 2015)) +
  geom_vline(xintercept = 2017.5) +
  ylim(0, NA)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-5-2.png)<!-- -->

5.  Try to target a linear catch increase for 10 years, starting from
    catch(2018)=1 and ending with catch(2027)=300000. Bonus question:
    Repeat the same projection, but instead of targeting catch directly,
    target F values which will lead to the same constant increase in
    catch.

``` r
# first, set catch target
ctrl <- data.frame(year = 2018:2027,
                   quant = "catch",
                   value = seq(from = 1, to = 300000, length.out = 10))
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
# second, target Fs from first step
ctrl2 <- data.frame(year = 2018:2027,
                   quant = "f",
                   value = c(fbar(stk_fwd)[, ac(2018:2027)]))
ctrl2 <- fwdControl(ctrl2)
stk_fwd2 <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd2) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

``` r
# compare the two projections
plot(window(FLStocks(catch = stk_fwd, fbar = stk_fwd2),
            start = 2015)) + 
  geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_solution_files/figure-gfm/unnamed-chunk-6-3.png)<!-- -->
