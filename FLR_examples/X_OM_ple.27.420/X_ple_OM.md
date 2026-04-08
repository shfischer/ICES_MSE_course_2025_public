Operating model conditioning: North Sea plaice with SAM
================

## Background

This document describes the conditioning of an operating model (OM) for
North Sea *cod* plaice. This process includes

- the generation of the biological stock & fishery

- defining a recruitment model

- making assumptions for the projected period (e.g. biological data such
  as weights at age)

- creating an observation error model which will later be used to
  generate data for the management procedure

*Use ple.27.420*

## Preparation

We will use the following R packages:

``` r
library(FLCore) ### core functionality
library(FLasher) ### for projections
library(ggplotFL) ### for plotting
library(stockassessment) ### for replicating the SAM stock assessment
library(FLfse) ### for running SAM in FLR
library(mse) ### for FLR's mse objects
library(tidyr)
library(dplyr)
```

and need to load some additional functions from `funs.R`:

``` r
source("funs_MSE.R") ### functions used in MSE
```

## Simulation (projection) specification

First we define the dimensions for the MSE projection, i.e. the number
of simulation replicates (called iterations in FLR) and the number of
projected years. To speed up the runtime, we will use only 10 replicates
(WKNSMSE used 1000 replicates) and 10 years (WKNSMSE used 20 years) in
this document.

``` r
### number of simulation iterations/replicates
n <- 100
### number of years for projection
n_years <- 10
### last data year
yr_data <- 2018
```

## Recreating the WGNSSK 2024 stock assessment

``` r
# (load("../../../../stocks/ple.27.420_assessment_WGNSSK2024/SAM_WGNSSK_model_output_2024.RData"))
# is(run333_P)
# plot(run333_P)
# fit <- run333_P
# dir.create("input_ple.27.420/")
# saveRDS(fit, "input_ple.27.420/fit_ple.27.420.rds")

# (load("../../../../stocks/ple.27.420_assessment_WGNSSK2024/data_processed_10plus_FLR/stock_input.RData"))
# idx <- ass.indices
# saveRDS(idx, "input_ple.27.420/idx_ple.27.420.rds")

fit <- readRDS("input_ple.27.420/fit_ple.27.420.rds")
conf <- fit$conf

### refit SAM locally
fit <- stockassessment:::refit(fit)
```

    ## Warning in sam.fit(fit2$data, fit2$conf, dp, ...): Initial values are not
    ## consistent, so running with default init values from defpar()

``` r
### load indices
idx <- readRDS("input_ple.27.420/idx_ple.27.420.rds")
idx_original <- idx
```

Now we need to convert the results into an FLR object. The main data for
the OM will be stored in an `FLStock`:

``` r
### convert SAM model fit into FLStock
stk <- SAM2FLStock(object = fit)
plot(stk)
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
### save for later comparison
stk_orig <- stk
```

## Add uncertainty

So far, the FLStock `stk` contains only one replicate - the point
estimate (median) from SAM. However, we want to include the uncertainty
estimated by SAM and will use SAM’s variance-covariance matrix to
quantify uncertainty.

``` r
### add iteration dimension
stk <- FLCore::propagate(stk, n)
dim(stk)
```

    ## [1]  10  67   1   1   1 100

The `FLfse` package contains the function `SAM_uncertainty()` which
returns uncertainty estimates from SAM that can be used in a Monte-Carlo
simulation such as an MSE. The source code for this functions is
available on
[GitHub](https://github.com/flr/FLfse/blob/master/FLfse/R/sam.R#L1395-L1738).
See also the help file `?SAM_uncertainty` for details. Essentially,
`SAM_uncertainty()` takes the variance-covariance matrix from the SAM
model fit (for all model parameters), and samples from this matrix. This
creates internally-consistent simulation replicates.

``` r
### set random number seed to ensure reproducibility
set.seed(1)
### estimate uncertainty
### SAM_uncertainty() is defined
uncertainty <- SAM_uncertainty(fit = fit, n = n, print_screen = FALSE, 
                               idx_cov = TRUE, catch_est = TRUE)
```

Now we can add the noise to the stock

``` r
### add noise to stock numbers
stock.n(stk)[] <- uncertainty$stock.n
stock(stk)[] <- computeStock(stk) ### update total stock
### add noise to F
harvest(stk)[] <- uncertainty$harvest

### add noise to catch numbers
catch.n(stk) <- uncertainty$catch.n
catch(stk) <- computeCatch(stk)

### propagate catch noise into landings and discards
### not needed here but done completeness
### approach: split catch numbers into landings & discards based on observed
### ratio
landings.n(stk) <-  catch.n(stk) * 
  landings.n(stk_orig)/(landings.n(stk_orig) + discards.n(stk_orig))
landings(stk) <- computeLandings(stk)
discards.n(stk) <-  catch.n(stk) * 
  discards.n(stk_orig)/(landings.n(stk_orig) + discards.n(stk_orig))
discards(stk) <- computeDiscards(stk)

### plot stock and confidence intervals
plot(stk, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

## Extend stock for projection

Now it is time to extend our `FLStock` for the projection:

``` r
stk_stf <- stf(stk, nyears = n_years)
```

### Introduce variability

`FLasher`’s `stf()` uses a three-year average for unknown metrics, such
as weights at age or maturity and this is kept constant for all
projection years. However, we want to introduce variability.

In the absence of known functional relationships for biological data, we
will simply resample from historical data. This creates some variability
but without any trends. We will use the last five data years
(*2019-2023*).

``` r
### use last five data years (2013-2017) to sample biological parameters
sample_yrs <- 2019:2023
### get year position of sample years
sample_yrs_pos <- which(dimnames(stk_stf)$year %in% sample_yrs)
sample_yrs_pos
```

    ## [1] 63 64 65 66 67

``` r
set.seed(2) ### set random number seed
### resample historical years
### n_years + 1: projection years plus 2018
### * n: independently for each replicate
bio_samples <- sample(x = sample_yrs_pos, 
                      #size = (n_years + 1) * n, replace = TRUE)
                      size = (n_years) * n, replace = TRUE)
table(bio_samples)
```

    ## bio_samples
    ##  63  64  65  66  67 
    ## 187 186 187 210 230

Then, we can insert the data from the selected years.

``` r
### years to be populated
bio_yrs <- which(dimnames(stk_stf)$year %in% 2024:dims(stk_stf)$maxyear)
### insert values
### the historical biological parameters are identical for all replicates
### and consequently do not need to be treated individually
### (but keep age structure), so we can use replicate 1 to get the data
catch.wt(stk_stf)[, bio_yrs] <- c(catch.wt(stk)[, bio_samples,,,, 1])
stock.wt(stk_stf)[, bio_yrs] <- c(stock.wt(stk)[, bio_samples,,,, 1])
landings.wt(stk_stf)[, bio_yrs] <- c(landings.wt(stk)[, bio_samples,,,, 1])
discards.wt(stk_stf)[, bio_yrs] <- c(discards.wt(stk)[, bio_samples,,,, 1])
m(stk_stf)[, bio_yrs] <- c(m(stk)[, bio_samples,,,, 1])
mat(stk_stf)[, bio_yrs] <- c(mat(stk)[, bio_samples,,,, 1])
### maturity data for 2018 exist, re-insert real data
#mat(stk_stf)[, ac(2018)] <- mat(stk_orig)[, ac(2018)]

plot(window(mat(stk_stf), start = 2000)) + ylim(c(0, NA))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

Now we can do the same for the fishery selectivity:

``` r
### do the same for selectivity - separate for each replicate
sel_samples <- sample(x = sample_yrs_pos, 
                      #size = (n_years + 1) * n, replace = TRUE)
                      size = (n_years) * n, replace = TRUE)
### selectivity differs by replicate -> keep replicate specific values
sel_samples_iter <- split(sel_samples, 
                          #f = rep(seq(n), each = (n_years + 1)))
                          f = rep(seq(n), each = (n_years)))
head(sel_samples_iter)
```

    ## $`1`
    ##  [1] 66 64 66 67 64 65 64 64 65 63
    ## 
    ## $`2`
    ##  [1] 66 66 67 66 65 63 63 64 66 67
    ## 
    ## $`3`
    ##  [1] 64 65 64 64 63 63 63 65 67 67
    ## 
    ## $`4`
    ##  [1] 64 64 66 67 65 63 64 67 64 65
    ## 
    ## $`5`
    ##  [1] 63 65 63 67 64 63 65 67 64 63
    ## 
    ## $`6`
    ##  [1] 66 64 67 64 66 65 63 67 66 66

``` r
sel_vals <- as.numeric(sapply(seq(n), function(x) {
  c(harvest(stk)[, sel_samples_iter[[x]],,,, x])
}))
### insert
harvest(stk_stf)[, bio_yrs] <- sel_vals
plot(harvest(stk_stf)[, bio_yrs]) + ylim(c(0, NA))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

In this MSE, we only consider the total catch and do not distinguish
between landings and discards. However, the total catch is automatically
split into discards and landings based on an historical average.

``` r
# landings.n(stk_stf)[, ac(2018)] <- landings.n(stk_stf)[, ac(2019)]
# discards.n(stk_stf)[, ac(2018)] <- discards.n(stk_stf)[, ac(2019)]
```

## Recruitment

If we want to project into the future, we will need to define a
stock-recruitment function. There is no clear relationship visible
between SSB and recruitment for cod. Also, absolute levels have changed
over time (gadoid outburst in the past, currently low SSB and
recruitment):

``` r
srplot(fit)
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

### Recruitment model

There is not obvious stock recruitment relationship evident, I would
suggest a Beverton-Holt model using the full time series.

``` r
### create FLSR to store recruitment model
sr <- as.FLSR(stk_stf, model = "bevholt")
### fit model individually to each replicate
sr <- fmle(sr, control = list(trace = 0)) # trace = 0 turns off console output
```

Plot recruitment model(s)

``` r
df_sr_median <- data.frame(year = as.numeric(dimnames(ssb(sr))$year),
                           ssb = c(iterMedians(ssb(sr))), 
                           rec = c(iterMedians(rec(sr)))) %>%
  mutate(type = "median")
df_sr_iter <- data.frame(year = as.numeric(dimnames(ssb(sr))$year),
                         ssb = c(ssb(sr)), 
                         rec = c(rec(sr)),
                         iter = c(as.numeric(dimnames(sr)$iter))) %>%
  mutate(type = "replicates")
df_sr <- bind_rows(df_sr_median, df_sr_iter) %>%
  mutate(type = factor(type, levels = c("median", "replicates"),
                       labels = c("median (stock-\nrecruit pairs)", 
                                  "replicates (stock-\nrecruit pairs)")))
sr_pars_med <- list(a = c(iterMedians(params(sr)$a)),
                    b = c(iterMedians(params(sr)$b)))
sr_model_bevholt <- function(ssb, a, b) {a*ssb/(b+ssb)}
ssbs <- seq(from = 0, to = max(ssb(sr), na.rm = TRUE), by = 10)
sr_df <- lapply(seq(dim(sr)[6]), function(x) {
  data.frame(ssb = ssbs,
             rec = sr_model_bevholt(ssb = ssbs, 
                                    a = c(params(sr)$a[, x]),
                                    b = c(params(sr)$b[, x])),
             iter = x)
})
sr_df <- bind_rows(sr_df)
sr_df <- bind_rows(data.frame(
  ssb = ssbs,
  rec = sr_model_bevholt(ssb = ssbs, 
                         a = c(iterMedians(params(sr)$a)),
                         b = c(iterMedians(params(sr)$b))),
  iter = 0) %>%
                     mutate(type = "median"),
                   sr_df %>%
                     mutate(type = "replicates")) %>%
  mutate(type = factor(type, levels = c("median", "replicates"),
                       labels = c("median (model)", 
                                  "replicates (model)")))

ggplot() +
  ## print points/lines separately so that median is on top
  geom_point(data = df_sr %>%
               filter(type == "replicates (stock-\nrecruit pairs)"),
             aes(x = ssb, y = rec,
                 colour = type),
             alpha = 0.2, size = 0.3) +
  geom_line(data = sr_df %>% filter(type == "replicates (model)"),
            aes(x = ssb, y = rec, group = iter,
                colour = type),
            linewidth = 0.1, alpha = 0.4) +
  geom_point(data = df_sr %>% filter(type == "median (stock-\nrecruit pairs)"),
             aes(x = ssb, y = rec,
                 colour = type),
             size = 0.4) +
  geom_line(data = sr_df %>% filter(type == "median (model)"),
            aes(x = ssb, y = rec, group = iter,
                colour = type),
            linewidth = 0.4, alpha = 1) +
  scale_colour_manual("", 
                      values = c("median (stock-\nrecruit pairs)" = "red", 
                                 "replicates (stock-\nrecruit pairs)" = "black",
                                 "median (model)" = "red", 
                                 "replicates (model)" = "black")) +
  guides(colour = guide_legend(override.aes = list(alpha = 1))) +
  scale_x_continuous("SSB", breaks = scales::pretty_breaks()) +
  scale_y_continuous("Recruitment") +
  coord_cartesian(xlim = c(0, NA), ylim = c(0, NA)) +
  theme_bw(base_size = 8) +
  theme(legend.key.height = unit(0.7, "lines"))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

The model looks somewhat okay (but keeps increasing at the highest
observed SSBs) … lets use it anyway in this example ..

### Recruitments residual auto-correlation

Its good practice to check residuals for auto-correlation. Lets do that
with the recruitment model fit to median output from SAM.

``` r
sr_median <- as.FLSR(stk_orig, model = "bevholt")
sr_median <- fmle(sr_median, control = list(trace = 0))
### check auto-correlation
sr_acf <- acf(residuals(sr_median))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

``` r
sr_rho <- sr_acf$acf[2]
sr_rho
```

    ## [1] 0.4560668

``` r
### only include auto-correlation if lag-1 auto-correlation is above threshold
ci <- qnorm((1 + 0.95)/2)/sqrt(sr_acf$n.used)
sr_rho >= ci
```

    ## [1] TRUE

### Recruitment residuals

For the projection period, we need to define recruitment residuals,
i.e. the deviation of the realised recruitment from the deterministic
model.

Lets fit a kernel density smoother to these residuals and then sample
from this “smooth” distribution.

We can visualise this process with one example replicate:

``` r
### find years where residuals are required
yrs_res <- colnames(rec(sr))[which(is.na(iterMeans(rec(sr))))]
iter_i <- 1 ### example replicate
set.seed(iter_i)

### get residuals
res_i <- c(FLCore::iter(residuals(sr), iter_i))
res_i <- res_i[!is.na(res_i)]
res_i
```

    ##  [1] -0.406505103 -0.041414616  0.046971071 -0.183311061 -0.124365429
    ##  [6] -0.079425095  0.761025362 -0.229318090 -0.670974848 -0.879184313
    ## [11] -1.159893458 -0.414121418 -0.549063713 -0.822131835 -1.196803408
    ## [16]  0.501357271 -0.002613128 -0.396733330 -0.500977204 -0.428046514
    ## [21] -0.295896996 -0.132093729  0.092808209 -0.236692544  0.640481277
    ## [26]  0.162087041 -0.065688969  0.176741620  1.239752355  0.381606226
    ## [31]  0.339303134  0.161206801  0.009164262 -0.095212479 -0.165617810
    ## [36] -0.846223195 -0.735777033  0.157508642  0.134459597  0.566303224
    ## [41] -0.198363760 -0.361096032 -0.101185919 -0.339654296  0.695894677
    ## [46] -0.492525037  0.217075244 -0.208135788  0.007498718  0.448168661
    ## [51]  0.442530763  0.276444679  0.374972199  0.640898108  0.248306790
    ## [56]  0.251304555  0.499893599 -0.238937525 -0.038755350  0.265583318
    ## [61] -0.075271794  0.725639556  0.231042046  0.162254152  1.082498078
    ## [66]  0.771770811

``` r
hist(res_i, xlim = c(-1.5, 1.5), ylim = c(0, 2),
     xlab = "residuals", main = "", freq = FALSE,
     breaks = 10)

### calculate kernel density of residuals
density <- density(x = res_i)
### add to plot
lines(density, col = "red")

### sample residuals
mu <- sample(x = res_i, size = length(yrs_res), replace = TRUE)
### "smooth", i.e. sample from density distribution
res_new <- rnorm(n = length(yrs_res), mean = mu, sd = density$bw)
hist(res_new, col = NULL, border = "blue", add = TRUE, freq = FALSE)
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

Do this for all replicates:

``` r
yrs_res <- colnames(rec(sr))[which(is.na(iterMeans(rec(sr))))]
### use foreach to loop through replicates
sr_res <- foreach(iter_i = seq(dim(sr)[6])) %do% {
  set.seed(iter_i)
  ### get residuals for current iteration
  res_i <- c(FLCore::iter(residuals(sr), iter_i))
  res_i <- res_i[!is.na(res_i)]
  ### calculate kernel density of residuals
  density <- density(x = res_i)
  ### sample residuals
  mu <- sample(x = res_i, size = length(yrs_res), replace = TRUE)
  ### "smooth", i.e. sample from density distribution
  res_new <- rnorm(n = length(yrs_res), mean = mu, sd = density$bw)
  ### add auto-correlation
    sr_acf_i <- acf(res_i, lag.max = 1, plot = FALSE)
    sr_rho_i <- sr_acf_i$acf[2]
    res_ac <- rep(0, length(yrs_res))
    res_ac[1] <- sr_rho * tail(res_i, 1) + sqrt(1 - sr_rho^2) * res_new[1]
    for (r in 2:length(res_ac)) {
      res_ac[r] <- sr_rho * res_ac[r - 1] + sqrt(1 - sr_rho^2) * res_new[r]
    }
    res_new <- res_ac
  return(res_new)
}
### insert into model
residuals(sr)[, yrs_res] <- unlist(sr_res)
### residuals are on log-scale
### exponentiate to get multiplicative factor
residuals(sr) <- exp(residuals(sr))
sr_res <- residuals(sr)
plot(sr_res)
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

## Process error

SAM is a state-space model, which models processes and observations, and
uncertainty for both. SAM assumes a (survival) process error, i.e. the
estimated stock numbers at age do not follow the catch equation exactly
but include some error. For the MSE, we want to mimic this behaviour.

SAM quantifies this process error as a standard deviation. This standard
deviation is age-dependent but assumed constant over time. In SAM, many
quantities, including uncertainty, are on a log-scale, so we need to
make sure to get them back to a normal scale. We will save this process
error as an multiplicative factor in an `FLQuant`.

``` r
### create noise for process error
proc_res <- stock.n(stk_stf) %=% 0 ### template FLQuant
set.seed(3) ### set random number seed
### create noise by using the SDs
proc_res[] <- stats::rnorm(n = length(proc_res), mean = 0, 
                           sd = uncertainty$proc_error)
### the proc_res values are for log numbers -> exponentiate
proc_res <- exp(proc_res)
### proc_res is a factor by which the numbers at age are multiplied

### for historical period, numbers already include process error from SAM
### -> remove
proc_res[, dimnames(proc_res)$year <= 2017] <- 1

### remove deviation for first age class (recruits)
### the recruitment uncertainty is defined with the recruitment model
proc_res[1, ] <- 1

plot(window(proc_res, start = 2010)) + ylim(c(0, NA))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

## Intermediate year in operating model - *not used*

``` r
stk_fwd <- stk_stf
```

## Observations

In the MSE, the observation are generated from the OM. These
observations are then passed to the stock assessment in the MSE loop to
get the perceived status of the stock. We need to prepare an `FLStock`
which will contain these observations.

### Biological data

The real values from the OM are unknown. For biological data, the
observed stock will simply use the average from the historical period
that has been used to generate the OM values.

``` r
### base on OM stock
stk0 <- stk_fwd

### projection years
proj_yrs <- 2023:range(stk0)[["maxyear"]]

### use means of sampled values for projection period
catch.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(catch.wt(stk0)[, ac(sample_yrs)])
landings.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(landings.wt(stk0)[, ac(sample_yrs)])
discards.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(discards.wt(stk0)[, ac(sample_yrs)])
stock.wt(stk0)[, ac(proj_yrs)] <- 
  yearMeans(stock.wt(stk0)[, ac(sample_yrs)])
m(stk0)[, ac(proj_yrs)] <- yearMeans(m(stk0)[, ac(sample_yrs)])
mat(stk0)[, ac(proj_yrs)] <- yearMeans(mat(stk0)[, ac(sample_yrs)])

### remove stock assessment results
stock.n(stk0)[] <- stock(stk0)[] <- harvest(stk0)[] <- NA
```

### Catch

The stock assessment will require catch observations. The observed
catches are unlikely to be exactly the ones from the OM, so we can add
some noise. SAM provides an estimates of this.

``` r
### take estimates from SAM
### assume catch observed by SAM in projection is log-normally distributed
### around operating model catch

### create noise for catch
set.seed(5)
catch_res <- catch.n(stk_fwd) %=% 0 ### template FLQuant
catch_res[] <- stats::rnorm(n = length(catch_res), mean = 0, 
                            sd = uncertainty$catch_sd)
### exponentiate
catch_res <- exp(catch_res)
### catch_res is a factor by which the numbers at age are multiplied

### for historical period, pass on the catch observed in reality
### -> remove deviation
catch_res[, dimnames(catch_res)$year <= 2023] <- 
  window(catch.n(stk_orig), end = 2023) / window(catch.n(stk_fwd), end = 2023)

plot(catch_res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) + ylim(c(0, NA))
```

![](X_ple_OM_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

## Survey indices

There are five indices

Surveys are simulated from the stock numbers of the OM. SAM estimates
the catchability of the two surveys, and we can use them to model the
surveys.

``` r
### use real FLIndices object as template
idx <- idx#cod4_idx
### extend for simulation period
idx <- window(idx, end = dims(stk_fwd)$maxyear)
### add replicates
idx <- lapply(idx, propagate, n)

### insert catchability
for (idx_i in seq_along(idx)) {
  index.q(idx[[idx_i]])[] <- uncertainty$survey_catchability[[idx_i]]
}
### index weights - not available here
# for (idx_i in seq_along(idx)) {
#   ### use weights from index - resample
#   ### (same approach as for catch and stock weights)
#   ### observations: average weight
#   catch.wt(idx[[idx_i]])[, ac(proj_yrs)] <-
#     yearMeans(catch.wt(idx[[idx_i]])[, ac(sample_yrs)])
# }

### some surveys are historical and do not get updated 
### do this by setting catchability to NA
index.q(idx$`BTS-Isis-early`)[, ac(1996:2033)] <- NA
index.q(idx$SNS1)[, ac(2000:2033)] <- NA

### create copy of index with original values
idx_raw <- lapply(idx ,index)
```

`calc_survey` is defined in `funs_MSE.R` and calculates the survey
indices from the OM:

``` r
### calculate index values
### use_q = TRUE means the survey index values I(a,y) are calculated from the 
### OM numbers at age N(a,y) multiplied by the catchability q(a,y)
### use_time = TRUE means the survey index values are calculated at the time
### of the survey in the year, i.e. reduced by F and M until then
idx <- calc_survey(stk = stk_fwd, idx = idx, use_q = TRUE, use_time = TRUE,
                   use_wt = FALSE)
```

`idx` is a perfect representation of the indices derived from the OM
without observation uncertainty. When running the MSE, we need to
include observation uncertainty. Fortunately, SAM also provides
estimates of this uncertainty.

``` r
### create template
idx_dev <- lapply(idx, index)


### create random noise based on sd
fit$conf$obsCorStruct
```

    ## [1] ID ID ID AR AR AR
    ## Levels: ID AR US

``` r
### first 2 surveys: ages not correlated
### last 3 surveys: ages correlated with AR1
set.seed(4)

### ID surveys
for (idx_i in 1:2) {
  ### insert sd
  idx_dev[[idx_i]][] <- uncertainty$survey_sd[[idx_i]]
  ### noise
  idx_dev[[idx_i]][] <- stats::rnorm(n = length(idx_dev[[idx_i]]),
                                     mean = 0, sd = idx_dev[[idx_i]])
  ### exponentiate
  idx_dev[[idx_i]] <- exp(idx_dev[[idx_i]])
}


### AR surveys
for (idx_i in 3:5) {
  ### noise
  idx_dev[[idx_i]][] <- unlist(lapply(lapply(uncertainty$survey_cov, "[[", idx_i),
                                      function(x){
    t(mvrnorm(n = dim(idx_dev[[idx_i]])[2], 
              mu = rep(0, dim(idx_dev[[idx_i]])[1]), 
              Sigma = x))
  }))
  ### exponentiate to get from normal to log-normal scale
  idx_dev[[idx_i]] <- exp(idx_dev[[idx_i]])
}
```

For the historical period, we want to get the index values observed in
reality. So we need to modify the residuals.

``` r
### modify residuals for historical period so that index values passed to
### stock assessment are the ones observed in reality
### go through all indices
idx_names <- names(idx_dev)
idx_dev <- lapply(names(idx_dev), function(idx_i) {
  idx_dev[[idx_i]][, dimnames(idx_dev[[idx_i]])$year <= 2023] <-
  idx_raw[[idx_i]][, dimnames(idx_raw[[idx_i]])$year <= 2023] /
  index(idx[[idx_i]])[, dimnames(idx[[idx_i]]@index)$year <= 2023]
})
idx_dev <- FLQuants(idx_dev)
names(idx_dev) <- idx_names
```

Lets visualise this:

``` r
as.data.frame(idx_raw) %>%
  mutate(source = "data") %>%
  bind_rows(as.data.frame(FLQuants(lapply(idx, index))) %>%
              mutate(source = "sim")) %>%
  rename(survey = qname) %>%
  filter(year <= 2023) %>%
  ggplot(aes(x = year, y = data, colour = source)) +
  #facet_grid(paste("age", age) ~ survey, scales = "free_y") +
  facet_wrap(~ paste0(survey, " age=", age), scales = "free") +
  stat_summary(fun = quantile, fun.args = 0.25, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = quantile, fun.args = 0.75, geom = "line",
               alpha = 0.5) +
  stat_summary(fun = median, geom = "line") +
  labs(y = "index") +
  ylim(c(0, NA)) +
  theme_bw(base_size = 8)
```

    ## Warning: Removed 74200 rows containing non-finite outside the scale range
    ## (`stat_summary()`).
    ## Removed 74200 rows containing non-finite outside the scale range
    ## (`stat_summary()`).
    ## Removed 74200 rows containing non-finite outside the scale range
    ## (`stat_summary()`).

![](X_ple_OM_files/figure-gfm/unnamed-chunk-29-1.png)<!-- -->

*TO DO: do not update historical surveys*

## Save

This concludes the conditioning of the OM. Lets save the results so that
we can use them later.

``` r
### save in OM folder
path <- "OM_files/"
dir.create(path)
```

    ## Warning in dir.create(path): 'OM_files' already exists

``` r
### stock
saveRDS(stk_fwd, file = paste0(path, "stk.rds"))
### stock recruitment
saveRDS(sr, file = paste0(path, "sr.rds"))
### recruitment residuals
saveRDS(sr_res, file = paste0(path, "sr_res.rds"))
### process error residuals
saveRDS(proc_res, file = paste0(path, "proc_res.rds"))
### surveys
saveRDS(idx, file = paste0(path, "idx.rds"))
saveRDS(idx_dev, file = paste0(path, "idx_dev.rds"))
### catch noise
saveRDS(catch_res, file = paste0(path, "catch_res.rds"))
### process error
saveRDS(proc_res, file = paste0(path, "proc_res.rds"))
### observed stock
saveRDS(stk0, file = paste0(path, "stk0.rds"))

### save image with all objects
# save.image(file = paste0(path, "image.RData"))
```

## Prepare SAM (from tutorial 5)

``` r
### run SAM 
system.time(fit <- FLR_SAM(stk = stk_orig, idx = idx_original, 
                           conf = fit$conf))
```

    ##    user  system elapsed 
    ##    6.91    0.66    7.53

``` r
### fit SAM as it is done during the MSE simulation
system.time(fit_est <- FLR_SAM(stk = stk_orig, idx = idx_original, 
                               conf = fit$conf,
                               newtonsteps = 0, rel.tol = 1e-3))
```

    ##    user  system elapsed 
    ##    3.42    0.18    3.60

``` r
### extract model parameters and use them in the simulation as starting values
sam_initial <- getpars(fit_est)
### check
system.time(fit_est <- FLR_SAM(stk = stk_orig, idx = idx_original, 
                               conf = fit$conf,
                               newtonsteps = 0, rel.tol = 1e-3, 
                               par_ini = sam_initial))
```

    ##    user  system elapsed 
    ##    2.29    0.22    2.53

``` r
### SAM initial parameters
saveRDS(sam_initial, file = paste0(path, "sam_initial.rds"))
### SAM configuration
saveRDS(fit$conf, file = paste0(path, "ple4_conf.rds"))
```
