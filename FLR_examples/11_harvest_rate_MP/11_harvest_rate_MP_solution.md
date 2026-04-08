Use a data-limited harvest rate MP - exercises
================

The chr simulations runs very quickly. This allows to run many
simulations and makes optimising control parameters easier.

1.  Summarise the catch of the simulation (median over all replicates
    and years).

``` r
library(FLCore)
library(FLasher)
library(ggplotFL) 
library(mse) 
library(foreach)
library(dplyr)
library(tidyr)
source("MSE_functions/funs_MSE.R")
### load input
input <- readRDS("OM_files/input_chr.rds")
### run MSE
res <- do.call(mp, input)
```

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

``` r
### average catch
median(catch(res@om@stock), na.rm = TRUE)
```

    ## [1] 38200.72

2.  Optimise (maximise) the catch by tuning the multiplier `m` of the
    chr rule (`input$ctrl$phcr@args$m`). Try to change the tuning
    parameter manually (see tutorial
    [9_HCR_tuning](../9_HCR_tuning/9_HCR_tuning.md)) or use one of R’s
    optimisers (e.g. `optimise()`).

``` r
### create a function that changes m, runs the MSE, and returns the catch
chr_opt <- function(m) {
  input$ctrl$phcr@args$m <- m
  input$verbose <- FALSE # silence printing of yearly progress
  res <- do.call(mp, input)
  out <- median(catch(res@om@stock), na.rm = TRUE)
  print(paste0("m=", m, " - catch=", out))
  return(out)
}
### check if it works
chr_opt(0.5)
```

    ## [1] "m=0.5 - catch=38200.716953432"

    ## [1] 38200.72

``` r
chr_opt(1)
```

    ## [1] "m=1 - catch=53057.999999994"

    ## [1] 53058

``` r
### use optimise() to maximise catch
o <- optimise(f = chr_opt, lower = 0, upper = 10,
              tol = 0.1, maximum = TRUE)
```

    ## [1] "m=3.81966011250105 - catch=34255.07104502"
    ## [1] "m=6.18033988749895 - catch=32834.7632245647"
    ## [1] "m=2.3606797749979 - catch=38645.1609960411"
    ## [1] "m=1.45898033750315 - catch=53057.9999999856"
    ## [1] "m=0.901699437494743 - catch=51171.5101489308"
    ## [1] "m=1.30783305372703 - catch=53057.999999994"
    ## [1] "m=1.38340669561175 - catch=53057.9999565167"
    ## [1] "m=1.1527038163002 - catch=53057.9999999966"
    ## [1] "m=1.18603716681016 - catch=53057.9999999966"
    ## [1] "m=1.21937051781683 - catch=53057.9999999966"
    ## [1] "m=1.25316019980352 - catch=53057.9999999966"
    ## [1] "m=1.25316019980352 - catch=53057.9999999966"

``` r
### optimised multiplier
o
```

    ## $maximum
    ## [1] 1.25316
    ## 
    ## $objective
    ## [1] 53058

``` r
### run optimised chr
input$ctrl$phcr@args$m <- o$maximum
res_opt <- do.call(mp, input)
```

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

``` r
plot(res_opt)
```

![](11_harvest_rate_MP_solution_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

``` r
### compare to default chr rule
plot(FLStocks(`m=0.5` = res@om@stock,
              `m=1.25` = res_opt@om@stock))
```

![](11_harvest_rate_MP_solution_files/figure-gfm/unnamed-chunk-2-2.png)<!-- -->
