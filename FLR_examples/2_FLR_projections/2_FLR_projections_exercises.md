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

2.  Fish a constant F for 10 years (2018-2027). Fish F = 0, 0.1, 0.2,
    … 1. Compare the outcomes. (tip: different stocks can be compared
    visually with `plot(FLStocks(stk1, stk2, ...))`).

3.  Take the 2017 catch value (`catch(stk_stf)[, ac(2017)]`) and target
    the same catch in 2018-2027.

4.  Take the 2017 catch value (`catch(stk_stf)[, ac(2017)]`) and target
    the same catch in 2018-2027 - but assume discards are zero in
    2018-2027, i.e. the catch is only composed of landings (tip: the
    discard rate is stored in `discards.n`, and can be overwritten with
    0s in the forecast years).

5.  Try to target a linear catch increase for 10 years, starting from
    catch(2018)=1 and ending with catch(2027)=300000. Bonus question:
    Repeat the same projection, but instead of targeting catch directly,
    target F values which will lead to the same constant increase in
    catch.
