Summary statistics
================

## Introduction

We will now look at a real output from WKNSMSE, the agreed HCR
parameterisation for North Sea cod for the ICES MSY rule with

$F = F_{\text{MSY}} = 0.31$

and

$B_{\text{trigger}} = \text{MSY} B_{\text{trigger}} = 150 000 \text{t}$.

This is the output from running the MSE with the default North Sea cod
operating model, with 1000 simulation replicates and for 20 years.

``` r
library(mse)
library(tidyr)
library(dplyr)
library(tibble)
res <- readRDS("cod4.rds")

plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](10_statistics_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

We can add some curves for individual replicates

``` r
plot(stock(res), probs = c(0.05, 0.25, 0.5, 0.75, 0.95), iter = 1:5)
```

![](10_statistics_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

## Time periods

The 20-year projection was split into three periods:

- short-term: first five years (2019-2023)

- medium-term: second five years (2024-2028)

- long-term: last ten years (2029-2038)

``` r
plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5) + 
  geom_vline(xintercept = 2023.5) + 
  geom_vline(xintercept = 2028.5)
```

![](10_statistics_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

## Summary statistics

We only want to consider summary statistics for the projection period,
i.e. starting in 2019

``` r
stk <- window(stock(res), start = 2019)
```

### Risk

Risk in ICES is usually defined as the SSB proportion below
$B_\text{lim}$

``` r
### calculate risk per year

### define Blim
Blim <- 107000

### 1st: extract SSB
ssb <- ssb(stk)

### 2nd: find where SSB < Blim 
ssb_below_Blim <- (ssb < Blim)
ssb_below_Blim
```

    ## An object of class "FLQuant"
    ## iters:  1000 
    ## 
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032
    ##   all 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0) 0(0)
    ##      year
    ## age   2033 2034 2035 2036 2037 2038
    ##   all 0(0) 0(0) 0(0) 0(0) 0(0) 0(0)
    ## 
    ## units:  t

``` r
### 3rd: get proportion per year
risk <- apply(ssb_below_Blim, 2, mean)
risk
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2019  2020  2021  2022  2023  2024  2025  2026  2027  2028  2029  2030 
    ##   all 0.185 0.066 0.013 0.004 0.004 0.006 0.006 0.010 0.005 0.008 0.008 0.008
    ##      year
    ## age   2031  2032  2033  2034  2035  2036  2037  2038 
    ##   all 0.009 0.006 0.003 0.005 0.011 0.008 0.008 0.008
    ## 
    ## units:  t

``` r
plot(risk)
```

![](10_statistics_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
### shorter version of same calculation
apply(ssb(stk) < Blim, 2, mean)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2019  2020  2021  2022  2023  2024  2025  2026  2027  2028  2029  2030 
    ##   all 0.185 0.066 0.013 0.004 0.004 0.006 0.006 0.010 0.005 0.008 0.008 0.008
    ##      year
    ## age   2031  2032  2033  2034  2035  2036  2037  2038 
    ##   all 0.009 0.006 0.003 0.005 0.011 0.008 0.008 0.008
    ## 
    ## units:  t

#### Risk 1

Risk 1 is the average risk over a time period

``` r
risk1 <- mean(ssb(stk) < Blim)
risk1
```

    ## [1] 0.01905

#### Risk 3

Risk 3 is the maximum risk over a time period

``` r
risk3 <- max(apply(ssb(stk) < Blim, 2, mean))
risk3
```

    ## [1] 0.185

### Catch, SSB, F

For metrics such as catch, SSB, or F, we typically use the median.

``` r
catch <- median(catch(stk))
catch
```

    ## [1] 50478

``` r
SSB <- median(ssb(stk))
SSB
```

    ## [1] 190378.5

``` r
Fbar <- median(fbar(stk))
Fbar
```

    ## [1] 0.3008831

### Catch variability

The catch variability describes the absolute change of the catch from
year to year.

We will need to apply this metric several times, so can create a
function for that.

``` r
### function for calculating inter-annual catch variability
iav <- function(catch) {
  ### find years
  yrs <- dimnames(catch)$year
  yrs_ref <- yrs[-length(yrs)] ### reference catch years
  yrs_comp <- yrs[-1] ### years with catch 
  ### calculate absolute variation (ignore sign)
  res <- abs(catch[, yrs_comp] / catch[, yrs_ref] - 1)
  ### median over all values
  res <- median(res)
  return(res)
}
```

We need to compare the catch from the first year of the projection to
something, we need to add another year at the beginning of the time
series.

``` r
stk_full <- window(stock(res), start = 2018)
iav(catch(stk_full))
```

    ## [1] 0.1333377

### Summary statistics per time period

We can calculate the statistics for the short/medium/long term.

``` r
### first, define periods
short <- 2019:2023
medium <- 2024:2028
long <- 2029:2038

### calculate statistics
### use foreach loop to avoid code redundancy
stats <- foreach(period = c("short", "medium", "long"), 
                 .combine = bind_rows) %do% {
  
  yrs <- switch (period,
    "short" = 2019:2023,
    "medium" = 2024:2028,
    "long" = 2029:2038
  )
  ### calculate statistics
  df <- data.frame(
    ### catch
    catch = median(catch(stk)[, ac(yrs)]),
    ### SSB
    ssb = median(ssb(stk)[, ac(yrs)]),
    ### F
    fbar = median(fbar(stk)[, ac(yrs)]),
    ### Catch variability - use stk_full and add year at beginning
    iav = iav(catch(stk_full)[, ac(seq(from = min(yrs) - 1, to = max(yrs)))]),
    ### Risk 1
    risk1 = mean(ssb(stk)[, ac(yrs)] < Blim),
    ### Risk 3
    risk3 = max(apply((ssb(stk) < Blim)[, ac(yrs)], 2, mean))
  )
  df$period <- period
  
  return(df)
}
stats
```

    ##     catch      ssb      fbar       iav  risk1 risk3 period
    ## 1 39294.0 170543.8 0.2542139 0.3045766 0.0544 0.185  short
    ## 2 52778.0 196723.3 0.3120241 0.1134395 0.0070 0.010 medium
    ## 3 52609.5 195959.4 0.3107758 0.1126587 0.0074 0.011   long

``` r
### format for plotting
stats <- stats %>%
  pivot_longer(-period) %>%
  mutate(period = factor(period, levels = c("short", "medium", "long")),
         name = factor(name, 
                        levels = c("ssb", "catch", "fbar", "iav",
                                   "risk1", "risk3"),
                        labels = c("Median SSB (tonnes)",
                                   "Median catch (tonnes)",
                                   "Median mean F\n(ages 2-4)",
                                   "Median absolute\ncatch variability",
                                   "Risk 1", "Risk 3"))
         )

### plot stats
stats %>%
  ggplot(aes(x = period, y = value, fill = period)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ name, scales = "free_y", strip.position = "left", ncol = 2) +
  scale_fill_brewer("Period", palette = "Set1") + 
  labs(x = "Period") +
  theme_bw() +
  theme(strip.placement = "outside",
        strip.background = element_blank(),
        axis.title.y = element_blank())
```

![](10_statistics_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->
