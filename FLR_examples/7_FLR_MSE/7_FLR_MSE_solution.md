Using FLR’s mse structure - solution
================

1.  Create the MSE input object by going through the code of
    [`7_FLR_MSE.md`](7_FLR_MSE.md).

``` r
source("7_FLR_MSE.R")
```

2.  Try to run the example MSE from [`7_FLR_MSE.md`](7_FLR_MSE.md).

``` r
library(mse)
library(stockassessment) 
library(FLfse)

### load input
input <- readRDS("OM_files/input.rds")

### set random number seed for reproducibility
set.seed(1)

### run
res <- do.call(mp, input)
saveRDS(res, "output/res.rds")
```

3.  Go through the source code of the MSE modules by using the debugging
    mode.

``` r
library(mse)
library(stockassessment) 
library(FLfse)
library(foreach)

### load input
input <- readRDS("OM_files/input.rds")

### set random number seed for reproducibility
set.seed(1)

### set debug flag for all modules
debugonce(input$oem@method)
debugonce(input$ctrl$est@method)
debugonce(input$ctrl$phcr@method)
debugonce(input$ctrl$hcr@method)
debugonce(input$ctrl$isys@method)
debugonce(input$om@projection@method)

### run
res <- do.call(mp, input)
```
