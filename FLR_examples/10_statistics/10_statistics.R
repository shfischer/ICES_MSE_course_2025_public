#' ---
#' title: "Summary statistics"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#'   
## ----setup, include=FALSE---------------------------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Introduction
#' 
#' We will now look at a real output from WKNSMSE, the agreed HCR parameterisation for North Sea cod for the ICES MSY rule with
#' 
#' $F = F_{\text{MSY}} = 0.31$
#' 
#' and
#' 
#' $B_{\text{trigger}} = \text{MSY} B_{\text{trigger}} = 150 000 \text{t}$.
#' 
#' This is the output from running the MSE with the default North Sea cod operating model, with 1000 simulation replicates and for 20 years.
#' 
## ----message=FALSE, warning=FALSE, dpi = 300--------------------------------------------------------------------------------------------------
library(mse)
library(tidyr)
library(dplyr)
library(tibble)
res <- readRDS("cod4.rds")

plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))

#' 
#' We can add some curves for individual replicates
## ----dpi = 300--------------------------------------------------------------------------------------------------------------------------------
plot(stock(res), probs = c(0.05, 0.25, 0.5, 0.75, 0.95), iter = 1:5)

#' 
#' ## Time periods
#' 
#' The 20-year projection was split into three periods:
#' 
#' * short-term: first five years (2019-2023)
#' 
#' * medium-term: second five years (2024-2028)
#' 
#' * long-term: last ten years (2029-2038)
#' 
## ----dpi = 300--------------------------------------------------------------------------------------------------------------------------------
plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5) + 
  geom_vline(xintercept = 2023.5) + 
  geom_vline(xintercept = 2028.5)

#' 
#' ## Summary statistics
#' 
#' We only want to consider summary statistics for the projection period, i.e. starting in 2019
## ---------------------------------------------------------------------------------------------------------------------------------------------
stk <- window(stock(res), start = 2019)

#' 
#' 
#' ### Risk
#' 
#' Risk in ICES is usually defined as the SSB proportion below $B_\text{lim}$
#' 
## ----dpi = 300--------------------------------------------------------------------------------------------------------------------------------
### calculate risk per year

### define Blim
Blim <- 107000

### 1st: extract SSB
ssb <- ssb(stk)

### 2nd: find where SSB < Blim 
ssb_below_Blim <- (ssb < Blim)
ssb_below_Blim

### 3rd: get proportion per year
risk <- apply(ssb_below_Blim, 2, mean)
risk

plot(risk)

### shorter version of same calculation
apply(ssb(stk) < Blim, 2, mean)

#' 
#' #### Risk 1
#' 
#' Risk 1 is the average risk over a time period
## ---------------------------------------------------------------------------------------------------------------------------------------------
risk1 <- mean(ssb(stk) < Blim)
risk1

#' 
#' #### Risk 3
#' 
#' Risk 3 is the maximum risk over a time period
#' 
## ---------------------------------------------------------------------------------------------------------------------------------------------
risk3 <- max(apply(ssb(stk) < Blim, 2, mean))
risk3

#' 
#' ### Catch, SSB, F
#' 
#' For metrics such as catch, SSB, or F, we typically use the median.
#' 
## ---------------------------------------------------------------------------------------------------------------------------------------------
catch <- median(catch(stk))
catch

SSB <- median(ssb(stk))
SSB

Fbar <- median(fbar(stk))
Fbar

#' 
#' ### Catch variability
#' 
#' The catch variability describes the absolute change of the catch from year to year.
#' 
#' We will need to apply this metric several times, so can create a function for that.
#' 
## ---------------------------------------------------------------------------------------------------------------------------------------------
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

#' 
#' We need to compare the catch from the first year of the projection to something, we need to add another year at the beginning of the time series.
## ---------------------------------------------------------------------------------------------------------------------------------------------
stk_full <- window(stock(res), start = 2018)
iav(catch(stk_full))

#' 
#' ### Summary statistics per time period
#' 
#' We can calculate the statistics for the short/medium/long term.
#' 
## ----dpi = 300--------------------------------------------------------------------------------------------------------------------------------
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


#' 
#' 
#' 
#' 
#' 
#' 
#' 
#' 
#' 
