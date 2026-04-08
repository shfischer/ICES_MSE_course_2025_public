A ~~wrong~~ simplified MSE
================

This tutorial presents are very simplified MSE (in the sense of a
closed-loop simulation) and how this differs from a non-feedback
forecast.

This examples is a deterministic MSE, which ignores all MSE best
practices and common sense. Nevertheless, it is useful for illustrating
the feedback in an MSE.

We will use two different management procedures (MPs):

1.  A constant harvest rate approach (the chr rule, an ICES data-limited
    category 3 approach)
2.  The ICES MSY rule (the standard harvest control rule for ICES
    category 1 data-rich stocks)

## Preparation

We will use the same objects from the previous tutorial:

``` r
library(FLCore) # core functionality
library(FLasher) # for projections
library(ggplotFL) # for plotting
stk <- readRDS("cod4.rds")
```

### Prepare operating model (OM)

`stk` is the basis for the operating model. Extend the stock for 10
years (without uncertainty):

``` r
stk_fwd <- window(stk, end = 2017) 
stk_fwd <- stf(stk_fwd, nyears = 10) # add 10 years
```

And create a recruitment model (without any error)

``` r
sr <- as.FLSR(window(stk, start = 1998, end = 2017), 
              model = "segreg") # create FLSR
sr <- fmle(sr, control = list(trace = 0)) # fit model
# trace = 0 turns off console output of model fitting
```

Some recruitment and SSB values from the beginning/end of the time
series are cut off in `sr` to account for the recruitment age (might be
different from 0) and the time lag between SSB the recruitment the next
year.

### Management procedure (MP) - chr rule

First, we use a constant harvest rate approach. A harvest rate is the
catch divided by the stock size. We will use a harvest control rule
(HCR) similar to ICES’ chr rule, one of the approaches for category 3
data-limited stocks.

This HCR sets the catch $C$ by multiplying a stock size indicator $I$
with a target harvest rate $H$:

$$
C = H \times I \times b
$$

where $b$ is a biomass safeguard, that reduces the catch when the stock
size $B$ falls below a trigger level $I_{\text{trigger}}$:

$$
b = \text{min}\left(1, I/I_\text{trigger} \right)
$$

We define some (arbitrary) control paramters for this HCR:

``` r
Htrgt <- 0.2
Itrigger <- 150000
```

## MSE loop

Then we can set up an MSE loop. This follows the typical ICES assessment
schedule, where the assessment is conducted in an intermediate year
(`ay`), data is available up to the year before the intermediate year
(`ay-1`), and catch advice is provided for the year following the
intermediate year (`ay+1`). Consequently, we start the MSE loop in year
2017 (the intermediate year), to set the first catch advice for 2018.

``` r
### loop through years
for (ay in 2017:2026) {
  
  ### OM
    ### OM - observations: assume perfect observations
    ### data available up to year ay-1
    stk0 <-  window(stk_fwd, end = ay - 1) ### observed stock
  
  ### MP
    ### MP - estimator (stock assessment): none - assume perfect knowledge
    stk0 <- stk0 ### modelled stock
    I <- tail(ssb(stk0)) ### stock size indicator
  
    ### MP - decision model
    ### hockey-stick constant harvest rate (chr rule)
    
    ### biomass safeguard: SSB status relative to trigger
    b <- ifelse(I >= Itrigger, 1, I/Itrigger)
    
    ### calculate catch advice
    advice <- c(Htrgt * I * b)
  
  ### OM
    ### OM - Implementation model: assume perfect implementation
    catch <- advice
  
    ### OM - fishery & stock dynamics
    ### set catch target
    ctrl <- fwdControl(data.frame(year = ay + 1,
                                  quant = "catch",
                                  value = catch))
    ### projection (update OM by one year)
    stk_fwd <- fwd(stk_fwd, control = ctrl, sr = sr)
    
  ### status message
  cat(paste0("finished year ", ay, ", MP target C=", round(catch), "\n"))
    
}
```

    ## finished year 2017, MP target C=19104
    ## finished year 2018, MP target C=17177
    ## finished year 2019, MP target C=22307
    ## finished year 2020, MP target C=32377
    ## finished year 2021, MP target C=42514
    ## finished year 2022, MP target C=51646
    ## finished year 2023, MP target C=58726
    ## finished year 2024, MP target C=59502
    ## finished year 2025, MP target C=57513
    ## finished year 2026, MP target C=53562

Then, we can plot the operating model results.

``` r
plot(stk_fwd)
```

![](3_simplified_MSE_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

Metrics such as mean fishing mortality can be seen with the usual
functions.

``` r
fbar(stk_fwd)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   1963   1964   1965   1966   1967   1968   1969   1970   1971   1972  
    ##   all 0.4898 0.5284 0.5792 0.5865 0.6202 0.6557 0.6267 0.6654 0.7468 0.8030
    ##      year
    ## age   1973   1974   1975   1976   1977   1978   1979   1980   1981   1982  
    ##   all 0.7940 0.7633 0.8154 0.8666 0.8293 0.9075 0.8604 0.9296 0.9477 1.0474
    ##      year
    ## age   1983   1984   1985   1986   1987   1988   1989   1990   1991   1992  
    ##   all 1.0463 0.9878 0.9547 1.0014 0.9839 1.0047 1.0188 0.9551 0.9424 0.9361
    ##      year
    ## age   1993   1994   1995   1996   1997   1998   1999   2000   2001   2002  
    ##   all 0.9442 0.9579 0.9923 0.9906 0.9745 1.0014 1.0441 1.0398 0.9756 0.9243
    ##      year
    ## age   2003   2004   2005   2006   2007   2008   2009   2010   2011   2012  
    ##   all 0.9046 0.8591 0.7987 0.7351 0.6887 0.6578 0.6502 0.5779 0.4848 0.4501
    ##      year
    ## age   2013   2014   2015   2016   2017   2018   2019   2020   2021   2022  
    ##   all 0.4419 0.4447 0.4334 0.4229 0.4436 0.1440 0.0983 0.1029 0.1297 0.1729
    ##      year
    ## age   2023   2024   2025   2026   2027  
    ##   all 0.2156 0.2605 0.2852 0.2971 0.2933
    ## 
    ## units:  f

``` r
ssb(stk_fwd)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   1963   1964   1965   1966   1967   1968   1969   1970   1971   1972  
    ##   all 145056 157003 192537 213818 242898 255832 251522 261751 266191 237657
    ##      year
    ## age   1973   1974   1975   1976   1977   1978   1979   1980   1981   1982  
    ##   all 210703 225799 203488 173152 146146 145892 145125 158705 167149 167389
    ##      year
    ## age   1983   1984   1985   1986   1987   1988   1989   1990   1991   1992  
    ##   all 136979 119012 117385 108388 110237 110178 101541  89913  88668  85350
    ##      year
    ## age   1993   1994   1995   1996   1997   1998   1999   2000   2001   2002  
    ##   all  88375  95545 110842 110348  99750  96772  82354  64321  61256  55558
    ##      year
    ## age   2003   2004   2005   2006   2007   2008   2009   2010   2011   2012  
    ##   all  56871  45670  48389  44507  76643  83653  89933  88828  96198  93960
    ##      year
    ## age   2013   2014   2015   2016   2017   2018   2019   2020   2021   2022  
    ##   all  99494 105714 119893 119699 113502 129344 161887 212571 258232 293629
    ##      year
    ## age   2023   2024   2025   2026   2027  
    ##   all 297509 287567 267809 246532 228037
    ## 
    ## units:  t

### Management procedure (MP) - ICES MSY rule

Second, we will use the ICES MSY rule. This HCR is the standard approach
for ICES data-rich category 1 stocks and works very similar to the chr
rule above, but targets a fishing mortality $F$:

$$
F = F_\text{target} \times \text{min}\left(1, B/B_\text{trigger} \right)
$$

We can define the control parameters of the MSY rule:

``` r
Ftrgt <- 0.31
Btrigger <- 150000
```

The output of the ICES MSY rule is a fishing mortality. However, this
needs to be converted to catch value with a short-term forecast.

The ICES MSY rule is typically applied based on the results from a stock
assessment, and a short-term forecast. In this example, we bypass the
stock assessment and pass the stock size directly to the MP. It is
therefore a shortcut MSE.

``` r
### loop through years
for (ay in 2017:2026) {
  
  ### OM
    ### OM - observations: assume perfect observations
    stk0 <-  window(stk_fwd, end = ay - 1) ### observed stock
  
  ### MP
    ### MP - estimator (stock assessment): none - assume perfect knowledge
    stk0 <- stk0 ### modelled stock
  
    ### MP - decision model
    ### hockey-stick advice rule
    ### SSB status relative to Btrigger (control parameter)
    mult <- ifelse(tail(ssb(stk0)) >= Btrigger, 1, tail(ssb(stk0))/Btrigger)
    ### set F target
    target <- Ftrgt * mult
  
    ### convert F target into catch advice with short-term forecast
    ### current estimated F
    fsq <- c(tail(fbar(stk0))) 
    ### recruitment assumption (in decision model): average of last 10 years
    ### format as FLPar object to tell FLR this is a parameter value
    rec_average <- FLPar(mean(tail(rec(stk0), 10)))
    ### create recruitment model
    sr0 <- FLSR(model = "geomean", 
                residuals = FLQuant(1), 
                params = rec_average)
    ### extend stock used in short-term forecast 
    stk0_stf <- stf(stk0, nyears = 2)
    ### set short-term forecast target
    ### (assume status quo F for intermediate year, then F target)
    ctrl0 <- fwdControl(data.frame(year  = c(ay, ay + 1),
                                   quant = c("f", "f"),
                                   value = c(c(fsq), c(target))))
    ### run short-term forecast
    stk0_stf <- fwd(stk0_stf, control = ctrl0, sr = sr0)
    ### extract catch advice
    advice <- c(tail(catch(stk0_stf)))
  
  ### OM
    ### OM - Implementation model: assume perfect implementation
    catch <- advice
  
    ### OM - fishery & stock dynamics
    ### set catch target
    ctrl <- fwdControl(data.frame(year = ay + 1,
                                  quant = "catch",
                                  value = catch))
    ### projection (update OM by one year)
    stk_fwd <- fwd(stk_fwd, control = ctrl, sr = sr)
    
  ### status message
  cat(paste0("finished year ", ay, ", MP target F=", 
             round(ctrl0$value[2], 2), "\n"))
    
}
```

    ## finished year 2017, MP target F=0.25
    ## finished year 2018, MP target F=0.23
    ## finished year 2019, MP target F=0.27
    ## finished year 2020, MP target F=0.31
    ## finished year 2021, MP target F=0.31
    ## finished year 2022, MP target F=0.31
    ## finished year 2023, MP target F=0.31
    ## finished year 2024, MP target F=0.31
    ## finished year 2025, MP target F=0.31
    ## finished year 2026, MP target F=0.31

``` r
plot(stk_fwd)
```

![](3_simplified_MSE_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->
