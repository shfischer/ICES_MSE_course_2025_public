Generic operating models
================

## Introduction

This tutorial gives a brief overview of how generic operating models can
be created with FLR and the FLR package `FLife`. Parts of the
descriptions are copied from Fischer (2022).

*This tutorial will only work for you if you have installed the package
`FLife`. This package is not available as a binary package and needs to
be installed from source.*

In most MSEs, the OMs are conditioned on stock assessment models,
i.e. the OMs are stock-specific. However, this is not possible in all
situations, particularly in data-limited cases. The alternative is to
create OMs based on life-history considerations. Such OMs can be
described as generic.

Please note that such generic simulations make various (potentially
arbitrary!) assumptions. Therefore, when used in an MSE, this requires
careful considerations of assumptions and uncertainties. Ideally, a wide
range of alternative scenarios are included to ensure the outcomes are
robust.

This approach was used by the ICES data-limited methods workshop WKLIFE
to develop the advice methods for ICES category 3 data-limited stocks
(ICES, 2024), i.e. the rfb/rb/chr rules were developed with this
approach in FLR.

## Life-history data

Lets load some life-history parameters used by WKLIFE.

``` r
library(FLife) 
library(FLasher)
library(ggplot2)
library(tidyr)
library(dplyr)

### stocks and life-history parameters
stocks_lh <- read.csv("stocks.csv")
```

We will use a pollack-like stock.

``` r
### select pollack
lh <- stocks_lh[12, ]
```

## Growth

Growth can be modelled with the von Bertalanffy growth equation (von
Bertalanffy, 1938; Beverton, 1954):

$$L_t = L_\infty \left(1 - e^{-k\left(t - t_0 \right)} \right)$$ where
$L_t$ is the length $L$ at age $t$, $L_\infty$ the theoretical
asymptotic length, $k$ the individual growth rate, and $t_0$ the
hypothetical age at length zero.

``` r
### von Bertalanffy parameters
lh[c("linf", "k", "t0")]
```

    ##    linf    k t0
    ## 12 85.6 0.19 NA

``` r
### t0 is NA, let's define it (arbitrarily)
lh$t0 <- -0.1

### plot growth
df_length <- data.frame(age = seq(0, 20, 0.1))
df_length$length <- vonB(df_length$age, params = FLPar(lh))
```

    ## Warning in mde(x): NAs introduced by coercion
    ## Warning in mde(x): NAs introduced by coercion
    ## Warning in mde(x): NAs introduced by coercion
    ## Warning in mde(x): NAs introduced by coercion
    ## Warning in mde(x): NAs introduced by coercion

``` r
df_length %>%
  ggplot(aes(x = age, y = length)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_hline(yintercept = lh$linf, colour = "red") +
  labs(x = "Age (years)", y = "Length (cm)") +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

The lengths can be converted into weights $W_t$ with an allometric
length-weight relationship with parameters $a$ and $b$:

$$W_t = a L_t^b$$

``` r
### length-weight parameters
lh[c("a", "b")]
```

    ##         a     b
    ## 12 0.0076 3.069

``` r
### plot relationship
data.frame(length = seq(0, lh$linf),
           weight = c(lh$a * seq(0, lh$linf)^lh$b)) %>%
  ggplot(aes(x = length, y = weight)) +
  geom_line() +
  labs(x = "Length (cm)", y = "Weight (g)") +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
### plot weight at age
df_length$weight <- lh$a* df_length$length^lh$b
df_length %>%
  ggplot(aes(x = age, y = weight)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  labs(x = "Age (years)", y = "Weight (g)") +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-4-2.png)<!-- -->

## Natural mortality

There are various formulations of how natural mortality $M$ can
calculated from life-history paramters. One of them is the formulation
of Gislason et al. (2010, Equation 2) defining $M$ at length $L$:

$$\text{ln}(M_L) = 0.55 - 1.61\ \text{ln}(L) + 1.44\ \text{ln}(L_\infty) + \text{ln}\(k)   $$
and can then be converted into $M$ at age with the von Bertalanffy
growth equation.

``` r
### plot M
df_length$M <- exp(0.55 - 1.61*log(df_length$length) + 1.44*log(lh$linf) + log(lh$k))
df_length %>%
  ggplot(aes(x = age, y = M)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  labs(x = "Age (years)", y = "Natural mortality") +
  theme_bw() +
  coord_cartesian(ylim = c(0, 3))
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

## Other parameters

Other parameters can be modelled similary. By default, `FLife` uses a
logistic function for maturity, and a double normal function for
fisheries selectivity.

By default, recruitment $R$ is modelled with a Beverton-Holt stock
recruitment model (Beverton and Holt, 1957):

$$R = \frac{\alpha B}{\beta+B} $$ where $\alpha$ and $\beta$ are the
parameters of the recruitment model and $B$ the SSB. This equation can
be reformulated in terms of steepness ($h$, the recruitment at 20% of
unfished SSB $B_0$):

$$R = \frac{0.8\ R_0\ h\ B}{0.2\ B_0\ (1-h)+(h-0.2)\ B} $$

We can then use (arbitrary) definitions of unfished biomass $B_0$ and
steepness $h$ to get a recruitment curve:

``` r
### define unfished biomass and recruitment steepness
lh$v <- 1000 ### unfished SSB (arbitrary)
lh$s <- 0.75 ### recruitment steepness (arbitrary)

### plot stock-recruitment relationship 
### (relative to unfished recruitment, R0)
R0 <- 1 ### for plotting only
df_r <- data.frame(SSB = 0:1000)
df_r$R <- (0.8*R0*lh$s*df_r$SSB)/(0.2*lh$v*(1-lh$s)+(lh$s-0.2)*df_r$SSB)


df_r %>%
  ggplot(aes(x = SSB, y = R)) +
  geom_line() +
  geom_vline(xintercept = 0.2*lh$v, colour = "red", linetype = "dashed") +
  labs(x = "SSB", y = "Recruitment (R/R0)") +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

## FLife

`FLife` then performs a numerical optimisation to find the unfished
recruitment $R_0$ that leads to the unfished SSB $B_0$ under no fishing.
Furthermore, `FLife` then estimates other equilibrium references points,
such as $F_\text{MSY}$ (highest long-term catch) or $F_\text{crash}$
(lowest $F$ under which the stock crashes).

``` r
### generate missing life-history parameters
lh_pars <- lhPar(lh[c("linf", "k", "t0", "a", "b", "l50", "s", "v")])

### Max age: age at L = 0.95 * linf
max_age <- ceiling(log(0.05)/(-c(lh_pars["k"])) + c(lh_pars["t0"]))
  
### create FLBRP  with reference points
brp <- lhEql(lh_pars, range = c(min = 1, max = max_age, 
                                minfbar = 1, maxfbar = max_age,
                                plusgroup = max_age))

brp
```

    ## An object of class "FLBRP"
    ## 
    ## Name:  
    ## Description:  
    ## Quant: age 
    ## Dims:  age   year    unit    season  area    iter
    ##  16  101 1   1   1   1   
    ## 
    ## Range:  min  max minfbar maxfbar pgroup 
    ##  1   16  1   16  16  
    ## 
    ## 
    ## Model:   rec ~ a * ssb/(b + ssb)
    ##     params
    ## iter    a    b
    ##    1 4.55 90.9
    ## 
    ## refpts:  calculated

``` r
### show reference points
refpts(brp)
```

    ## An object of class "FLPar"
    ##         quant
    ## refpt    harvest   yield     rec       ssb       biomass   revenue   cost     
    ##   virgin  0.00e+00  0.00e+00  4.17e+00  1.00e+03  1.40e+03        NA        NA
    ##   msy     2.02e-01  6.53e+01  3.35e+00  2.54e+02  5.75e+02        NA        NA
    ##   crash   8.99e-01  3.96e-06  1.66e-07  3.33e-06  1.89e-05        NA        NA
    ##   f0.1    1.85e-01  6.52e+01  3.43e+00  2.77e+02  6.07e+02        NA        NA
    ##   fmax    4.38e+19 -2.34e+06 -2.19e+04 -9.09e+01 -8.50e+05        NA        NA
    ##         quant
    ## refpt    profit   
    ##   virgin        NA
    ##   msy           NA
    ##   crash         NA
    ##   f0.1          NA
    ##   fmax          NA
    ## units:  NA

``` r
### for plotting, remove Fmax
refpts(brp)["fmax", ] <- NA
### plot 
plot(brp)
```

    ## Warning: Removed 4 rows containing missing values or values outside the scale range
    ## (`geom_point()`).

    ## Warning: Removed 4 rows containing missing values or values outside the scale range
    ## (`geom_text()`).

    ## Warning: Removed 4 rows containing missing values or values outside the scale range
    ## (`geom_segment()`).

![](11_generic_OM_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

For metrics such as natural mortality, maturity, fisheries selectivity,
etc., the is a default in `lhPar()` and `lhEql()` but this can be
changed. It is also possible to provide any custom function or values.

``` r
### plot some more metrics

### maturity
as.data.frame(mat(brp)) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  labs(x = "Age (years)", y = "Maturity (proportion)") +
  xlim(c(0, NA)) +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
### fisheries selectivity
as.data.frame(landings.sel(brp)) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  labs(x = "Age (years)", y = "Fisheries selectivity") +
  xlim(c(0, NA)) +
  theme_bw()
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-8-2.png)<!-- -->

From the `FLBRP` object we can extract a stock object (`FLStock`) and
the recruitment model (`FLSR`).

``` r
### get stock
stk <- as(brp, "FLStock")

plot(stk)
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
### year 1 is an unfished stock

### get stock-recruitment model
sr <- FLSR(params = params(brp),
           model = model(brp))
model(sr)
```

    ## rec ~ a * ssb/(b + ssb)
    ## <environment: 0x0000020e85c6f048>

``` r
params(sr)
```

    ## An object of class "FLPar"
    ## params
    ##     a     b 
    ##  4.55 90.91 
    ## units:  NA

## Fishing history

We can now use these objects to generate any fishing history we want.
For example, we can create a “one-way” trip, where fishing mortality is
increased over time.

``` r
### one-way trip with increasing F
### 75 years (2-76): Fmsy/2
### 25 years (77-101): increase F exponentially to 80% of Fcrash
### 0.5Fmsy until year 75, then increase to 0.8Fcrash
f_start <- c(refpts(brp)["msy", "harvest"]) * 0.5
f_end <- c(refpts(brp)["crash", "harvest"]) * 0.8
### first 75 years
f1 <- rep(f_start, 75)
### last 25 years
rate <- exp((log(f_end) - log(f_start)) / (25))
f2 <- rate^(1:25) * f_start
### combine years
fs <- c(f1, f2)

### apply fishing history to stock
ctrl <- fwdControl(data.frame(year = 2:101, quant = "f", value = fs))
stk_hist <- fwd(stk, control = ctrl, sr = sr)
plot(stk_hist)
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

In practice, we should consider some uncertainty in the OM, e.g. for the
stock-recruitment model.

``` r
### create 100 iterations
its <- 100
stk100 <- propagate(stk, its)
sr100 <- sr

### create recruitment residuals
### use log-normal distribution with sd = 0.6 and correct for bias
set.seed(1)
residuals(sr100) <- rlnoise(n = its, 
                         len = rec(stk100) %=% (0 - (0.6^2)/2), ### mean
                         sd = 0.6, 
                         b = 0 ### no autocorrelation
                         )
### plot residuals
plot(residuals(sr100)) + ylim(c(0, NA))
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
as.data.frame(residuals(sr100)) %>%
  ggplot(aes(x = data)) +
  geom_histogram(bins = 100, alpha = 0.5, linewidth = 0.4, colour = "black") +
  geom_vline(xintercept = 1, colour = "red") +
  geom_vline(xintercept = exp(0 - (0.6^2)/2), colour = "blue") + ### mean
  labs(x = "Recruitment residuals (multiplicative)")
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-11-2.png)<!-- -->

``` r
### create fishing history
stk_hist100 <- fwd(stk100, control = ctrl, 
                   sr = sr100, residuals = residuals(sr100))
plot(stk_hist100, iter = 1:5)
```

![](11_generic_OM_files/figure-gfm/unnamed-chunk-11-3.png)<!-- -->

This stock could then be used in a generic MSE.

## References

- Beverton, R. J. H. (1954). Notes on the Use of Theoretical Models in
  the Study of the Dynamics of Exploited Fish Populations. From lectures
  by R. J. H. Beverton. U.S. Fishery Laboratory.

- Beverton, R. J. H. & Holt, S. J. (1957). On the Dynamics of Exploited
  Fish Populations. HMSO for Ministry of Agriculture, Fisheries and
  Food.

- Fischer, S. H. 2022. Developing empirical management procedures to
  meet management objectives for data-limited fisheries. PhD Thesis.
  Imperial College London. <https://doi.org/10.25560/101851>

- Gislason, H., Daan, N., Rice, J. C. & Pope, J. G. (2010). Size,
  growth, temperature and the natural mortality of marine fish. Fish and
  Fisheries, 11 (2), 149–158.
  <https://doi.org/10.1111/j.1467-2979.2009.00350.x>

- ICES. 2024. ICES Guidelines - Advice rules for stocks in category 2
  and 3. Version 2. ICES Guidelines and Policies - Advice Technical
  Guidelines. 30 pp. <https://doi.org/10.17895/ices.pub.26056306>

- von Bertalanffy, L. (1938). A quantitative theory of organic growth
  (Inquries on growth Laws. II). Human Biology, 10 (2), 181–213.
  <https://www.jstor.org/stable/41447359>
