Summary statistics - solution
================

1.  Run the tutorial

``` r
source("10_statistics.R")
```

2.  For some summary statistics (SSB, catch, F, catch variability), we
    reported their median. However, there is some uncertainty around the
    median value and MSE results are often presented with the
    distribution of the values. Plot the distribution of the values,
    e.g. by plotting SSB, catch, F and catch variability with violin
    plots (`geom_violin()`) instead of bar plots.

``` r
library(mse)
library(tidyr)
library(dplyr)

res <- readRDS("cod4.rds")
stk <- window(stock(res), start = 2019)
stk_full <- window(stock(res), start = 2018)
Blim <- 107000

### function for calculating inter-annual catch variability
iav <- function(catch) {
  ### find years
  yrs <- dimnames(catch)$year
  yrs_ref <- yrs[-length(yrs)] ### reference catch years
  yrs_comp <- yrs[-1] ### years with catch 
  ### calculate absolute variation (ignore sign)
  res <- abs(catch[, yrs_comp] / catch[, yrs_ref] - 1)
  ### median over all values - not used here - use individual values
  # res <- median(res)
  return(res)
}

### extract statistics (without summarising)
stats <- foreach(period = c("short", "medium", "long"), 
                 .combine = bind_rows) %do% {
  
  yrs <- switch (period,
    "short" = 2019:2023,
    "medium" = 2024:2028,
    "long" = 2029:2038
  )
  
  qnts <- FLQuants(
    ### catch
    catch = catch(stk)[, ac(yrs)],
    ### SSB
    ssb = ssb(stk)[, ac(yrs)],
    ### F
    fbar = fbar(stk)[, ac(yrs)],
    ### Catch variability - use stk_full and add year at beginning
    iav = iav(catch(stk_full)[, ac(seq(from = min(yrs) - 1, to = max(yrs)))]),
    ### Risk 1
    risk1 = apply(ssb(stk)[, ac(yrs)] < Blim, 2, mean)
  )
  df <- as.data.frame(qnts)
  df$period <- period
  
  return(df)
}
head(stats)
```

    ##   age year   unit season   area iter  data qname period
    ## 1 all 2019 unique    all unique    1 28017 catch  short
    ## 2 all 2020 unique    all unique    1 19960 catch  short
    ## 3 all 2021 unique    all unique    1 29761 catch  short
    ## 4 all 2022 unique    all unique    1 36131 catch  short
    ## 5 all 2023 unique    all unique    1 43424 catch  short
    ## 6 all 2019 unique    all unique    2 27720 catch  short

``` r
### format data
stats <- stats %>%
  mutate(period = factor(period, levels = c("short", "medium", "long")),
         qname = factor(qname, 
                        levels = c("ssb", "catch", "fbar", "iav", "risk1"),
                        labels = c("SSB (tonnes)",
                                   "Catch (tonnes)",
                                   "Mean F\n(ages 2-4)",
                                   "Catch\nvariability",
                                   "Blim risk")))

### plot
stats %>%
  filter(!qname %in% "Blim risk") %>%
  ggplot(aes(x = period, y = data, fill = period)) +
  geom_violin(show.legend = FALSE) +
  ### add boxplot inside violin plot to show median and quartiles
  geom_boxplot(fill = "white", width = 0.1, outlier.size = 0) +
  facet_wrap(~ qname, scales = "free_y", strip.position = "left", ncol = 2) +
  scale_fill_brewer("Period", palette = "Set1") + 
  ylim(c(0, NA)) +
  labs(x = "Period") +
  theme_bw() +
  theme(strip.placement = "outside",
        strip.background = element_blank(),
        axis.title.y = element_blank())
```

![](10_statistics_solution_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->
