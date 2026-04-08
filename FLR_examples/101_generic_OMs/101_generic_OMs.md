Generic operating models
================

## Introduction

This tutorial gives a brief overview of how generic operating models can
be created from life-history parameters with FLR and the FLR package
`FLife`. Parts of the descriptions are copied from Fischer (2022).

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
(ICES, 2025), i.e. the rfb/rb/chr rules were developed with this
approach in FLR.

## FLR packages

The tutorial relies on several FLR packages. These should be available
as pre-compiled binary packages from
[flr.r-universe.dev](flr.r-universe.dev) and can be installed with:

``` r
install.packages(c("tidyr", "dplyr", "ggplot2"))
install.packages(pkgs = c("FLCore", "FLasher", "FLife"), 
                 repos = c(FLR="https://flr.r-universe.dev",
                           CRAN = "https://cloud.r-project.org"))
```

``` r
### load packages
library(FLife) 
library(FLasher)
library(ggplot2)
library(tidyr)
library(dplyr)
```

## Life-history data

WKLIFE has been using a list of 29 stocks and their life-history
parameters:

``` r
### stocks and life-history parameters
stocks_lh <- read.csv("stocks.csv")

stocks_lh
```

The list of life-history parameters include:

- parameters for length-weight conversion: $a$ and $b$ (`a`, `b`)

- von Bertalanffy growth equation parameters: $L_\infty$ (`linf`), $k$
  (`k`), $t_0$ (`t0`)

- length at 50% maturity: $L_{50}$ (l50)

First, lets look at one example stock, a pollack-like stock:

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

The maximum age can be defined as the age where individuals reach 95% of
$L_\infty$. This can be derived by solving the von Bertalanffy equation
for $t$ and setting $L=0.95 L_\infty$:

$$t_\text{max} = t_0 - \text{ln}(0.05)/k$$

``` r
### von Bertalanffy parameters
lh[c("linf", "k", "t0")]
```

    ##    linf    k t0
    ## 12 85.6 0.19 NA

``` r
### t0 is NA, let's define it (arbitrarily)
lh$t0 <- -0.1

tmax <- lh$t0 - log(0.05)/lh$k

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
  geom_hline(yintercept = lh$linf, colour = "red", linetype = "dashed") +
  geom_vline(xintercept = tmax, colour = "red") +
  labs(x = "Age (years)", y = "Length (cm)") +
  theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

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

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
### plot weight at age
df_length$weight <- lh$a* df_length$length^lh$b
df_length %>%
  ggplot(aes(x = age, y = weight)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_vline(xintercept = tmax, colour = "red") +
  labs(x = "Age (years)", y = "Weight (g)") +
  theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

## Natural mortality

There are various formulations of how natural mortality $M$ can
calculated from life-history paramters. One of them is the formulation
of Gislason et al. (2010, Equation 2) defining $M$ at length $L$:

$$\text{ln}(M_L) = 0.55 - 1.61\ \text{ln}(L) + 1.44\ \text{ln}(L_\infty) + \text{ln}(k)   $$
and can then be converted into $M$ at age with the von Bertalanffy
growth equation.

``` r
### plot M
df_length$M <- exp(0.55 - 1.61*log(df_length$length) + 1.44*log(lh$linf) + log(lh$k))
df_length %>%
  ggplot(aes(x = age, y = M)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_vline(xintercept = tmax, colour = "red") +
  labs(x = "Age (years)", y = "Natural mortality") +
  theme_bw() +
  coord_cartesian(ylim = c(0, 3))
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

## Maturity

By default, `FLife` uses a logistic maturity based on the age at 50%
maturity $a_{50}$, which can be calculated from the length at 50%
maturity:

``` r
### calculate a50
a50 <- vonB(len = FLQuant(lh$l50), params = FLPar(lh))
```

The default logistic function in FLife looks like this:

``` r
FLife:::logisticFn
```

    ## function (age, params) 
    ## {
    ##     res = params["asym"]%/%(1 + pow(19, (params["a50"] %-% age)%/%params["ato95"]))
    ##     res[is.na(res)] = 0
    ##     asym = FLQuant(1, dimnames = dimnames(age)) %*% params["asym"]
    ##     grt = (params["a50"] %-% age)%/%params["ato95"] > 5
    ##     lss = (params["a50"] %-% age)%/%params["ato95"] < -5
    ##     res[grt] = 0
    ##     res@.Data[lss] = asym@.Data[lss]
    ##     dmns = dimnames(res)
    ##     names(dmns)[1] = "age"
    ##     dimnames(res) = dmns
    ##     return(res)
    ## }
    ## <bytecode: 0x00000136c3b6b4d8>
    ## <environment: namespace:FLife>

`a50` defines the inflection point of the curve, `ato95` the steepness
of the curve (the offset between `a50` and `a95`), which essentially
uses this functional form:

$$m_a = \frac{1}{1 + 19^{(a_{50} - a)/a_{to95}}}$$

The formulation has some more elements for additional flexibility,
e.g. the 1 in the numerator above can be the changed, and there are
additional constraints limiting minimum and maximum maturity ($m_a=0$ if
$(a_{50}-a)/a_{to95}>5$; $m_a=1$ if $(a_{50}-a)/a_{to95}<-5$). The
functional form of the maturity curve is the same as used e.g. in
integrated stock assessment models such as CASAL. The maturity curve for
the pollack-like stocks then looks like this:

``` r
### create template for ages
ages_tmp <- seq(0, 20, 0.1)
ages_tmp <- FLQuant(ages_tmp, dimnames = list(age = ages_tmp))
mat_tmp <- FLife:::logisticFn(age = ages_tmp, params = FLPar(a50 = a50, asym = 1, ato95 = 1))
as.data.frame(mat_tmp) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_vline(xintercept = a50, colour = "red", linetype = "1111") +
  labs(x = "Age (years)", y = "Maturity (proportion)") +
  theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

## Fisheries selectivity

By default, `FLife` uses a flexible double normal function for the
fisheries selectivity:

``` r
FLife:::dnormalFn
```

    ## function (age, params) 
    ## {
    ##     pNms = dimnames(params)$params
    ##     if ("sel1" %in% pNms) {
    ##         params = params[dimnames(params)$params != "a1"]
    ##         dimnames(params)$params["sel1" == pNms] = "a1"
    ##     }
    ##     if ("sel2" %in% pNms) {
    ##         params = params[dimnames(params)$params != "sl"]
    ##         dimnames(params)$params["sel2" == pNms] = "sl"
    ##     }
    ##     if ("sel3" %in% pNms) {
    ##         params = params[dimnames(params)$params != "sr"]
    ##         dimnames(params)$params["sel3" == pNms] = "sr"
    ##     }
    ##     a1 = FLQuant(1, dimnames = dimnames(age)) %*% params["a1"]
    ##     s = FLQuant(1, dimnames = dimnames(age)) %*% params["sl"]
    ##     sr = FLQuant(1, dimnames = dimnames(age)) %*% params["sr"]
    ##     if (dims(age)$iter == 1 & dims(a1)$iter > 1) 
    ##         age = propagate(age, dims(a1)$iter)
    ##     s@.Data[age >= a1] = sr@.Data[age >= a1]
    ##     res = 2^(-((age %-% a1)%/%s %*% (age %-% a1)%/%s))
    ## }
    ## <bytecode: 0x00000136c10afc08>
    ## <environment: namespace:FLife>

where `sel1`, `sel2`, and `sel3` define the curve and correspond to
$a_1$, $s_L$, and $s_R$ in the following equation:

$$s_t = 2^{-(a-a_1)/s_i} $$ with $s_i$ (for the left side) set to $s_L$
(default: `sL=1`) if $a<a_1$, $s_i$ set to $s_R$ (for the right side)
(default: `sR=5000`), and $a_1=a_{50}+1$. The functional form of the
selectivity curve is the same as used e.g. in integrated stock
assessment models such as CASAL or SS3. The selectivity curve for the
pollack-like stocks then looks like this:

``` r
### create template for ages
ages_tmp <- seq(0, 20, 0.1)
ages_tmp <- FLQuant(ages_tmp, dimnames = list(age = ages_tmp))
sel_tmp <- FLife:::dnormalFn(age = ages_tmp, 
                             params = FLPar(sel1 = a50 + 1, sel2 = 1, sel3 = 5000))
as.data.frame(sel_tmp) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_vline(xintercept = a50, colour = "red", linetype = "1111") +
  labs(x = "Age (years)", y = "Selectivity") +
  theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

## Recruitment

By default, recruitment $R$ is modelled with a Beverton-Holt stock
recruitment model (Beverton and Holt, 1957):

$$R = \frac{\alpha B}{\beta+B} $$ where $\alpha$ and $\beta$ are the
parameters of the recruitment model and $B$ the SSB. This equation can
be reformulated in terms of steepness ($h$, the recruitment at 20% of
unfished SSB $B_0$):

$$R = \frac{0.8\ R_0\ h\ B}{0.2\ B_0\ (1-h)+(h-0.2)\ B} $$

We can then use (arbitrary) definitions of unfished biomass $B_0$ and
steepness $h$ to get a recruitment curve.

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

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

## Other parameters

The proportion of natural mortality (`m.spwn`) and fishing mortality
(`harvest.spwn`) happening before spawning are typically set to 0.

## FLife

`FLife` then performs a numerical optimisation to find the unfished
recruitment $R_0$ that leads to the unfished SSB $B_0$ under no fishing.
Furthermore, `FLife` then estimates other equilibrium references points,
such as $F_\text{MSY}$ (highest long-term catch) or $F_\text{crash}$
(lowest $F$ under which the stock crashes).

``` r
### generate missing life-history parameters
lh_pars <- lhPar(lh[c("linf", "k", "t0", "a", "b", "l50", "s", "v")])
lh_pars
```

    ## An object of class "FLPar"
    ## params
    ##      linf         k        t0         a         b       l50       a50     ato95 
    ##   85.6000    0.1900   -0.1000    0.0076    3.0690   47.1000    4.1054    1.0000 
    ##      asym        bg        m1        m2        m3         s         v      sel1 
    ##    1.0000    3.0000    0.5500   -1.6100    1.4400    0.7500 1000.0000    5.1054 
    ##      sel2      sel3 
    ##    1.0000 5000.0000 
    ## units:  NA

``` r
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
plot(brp) + theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

For metrics such as natural mortality, maturity, fisheries selectivity,
etc., the is a default in `lhPar()` and `lhEql()` but this can be
changed. It is also possible to provide any custom function or values.

From the `FLBRP` object we can extract a stock object (`FLStock`) and
the recruitment model (`FLSR`).

``` r
### get stock
stk <- as(brp, "FLStock")

plot(stk) + theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
### year 1 is an unfished stock
### adapt year dimension so that years 1-100 can be used
### and year 0 is the unfished state
stk <- qapply(stk, function(x) {
        dimnames(x)$year <- as.numeric(dimnames(x)$year) - 1; return(x)
})

### get stock-recruitment model
sr <- FLSR(params = params(brp),
           model = model(brp))
model(sr)
```

    ## rec ~ a * ssb/(b + ssb)
    ## <environment: 0x00000136ca474e38>

``` r
params(sr)
```

    ## An object of class "FLPar"
    ## params
    ##     a     b 
    ##  4.55 90.91 
    ## units:  NA

## Fishing history

The operating models were created from life-history parameters and not
stock assessments. This means the actual fishing history, exploitation
status and stock status are unknown.

For the development of the ICES category 3 methods, 3 fishing histories
were used: `one-way` (increase F exponentially leading to a highly
depleted stock), `roller-coaster` (increasing and the decreasing F,
leading to a depleted stock that begins to recover), and `random`
(random linear F trajectories).

We can now use these objects to generate any fishing history we want.
For example, we can create a “one-way” trip, where fishing mortality is
increased over time.

### One-way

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
ctrl_ow <- fwdControl(data.frame(year = 1:100, quant = "f", value = fs))
stk_ow <- fwd(stk, control = ctrl_ow, sr = sr)
plot(stk_ow) +
  labs(x = "Year") + 
  theme_bw() 
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

### Roller-coaster

``` r
### 0.5Fmsy until year 75, 
### increase to 0.8Fcrash in 10 years
### keep at 0.8Fcrash for 5 years
### reduce to Fmsy in last 5 years
fs <- rep(c(refpts(brp)["msy", "harvest"]) * 0.5, 75)
f0_up <- c(refpts(brp)["msy", "harvest"]) * 0.5
fmax_up <- c(refpts(brp)["crash", "harvest"]) * 0.8
yrs_up <- 15 + 1 
rate_up <- exp((log(fmax_up) - log(f0_up)) / yrs_up)
yrs_down <- 5 + 1
f0_down <- c(refpts(brp)["msy", "harvest"])
rate_down <- exp((log(fmax_up) - log(f0_down)) / yrs_down)
fs <- c(fs, rate_up ^ seq(yrs_up) * f0_up, rep(fmax_up, 3),
        rev(rate_down ^ seq(yrs_down) * f0_down))

### apply fishing history to stock
ctrl_rc <- fwdControl(data.frame(year = 1:100, quant = "f", value = fs))
stk_rc <- fwd(stk, control = ctrl_rc, sr = sr)
plot(stk_rc) +
  labs(x = "Year") + 
  theme_bw() 
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
### compare one-way and roller-coaster fishing histories
plot(FLStocks("one-way" = stk_ow, "roller-coaster" = stk_rc)) + theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-17-2.png)<!-- -->

### Random

``` r
### random F trajectories defined by three points in time:
### start: F = 0
### middle: random F (0-1 Fcrash)
### end: random F (0-1 Fcrash)

set.seed(2) # ensure reproducibility
### create 500 iterations (simulation replicates)
n_iter <- 500
stk500 <- propagate(stk, n_iter)

### define values in range 0-1
start <- rep(0, n_iter)
middle <- runif(n = n_iter, min = 0, max = 1)
end <- runif(n = n_iter, min = 0, max = 1)
df <- t(sapply(seq(n_iter), 
  function(x) {
    c(approx(x = c(1, 50), 
             y = c(start[x], middle[x]), 
             n = 50)$y,
      approx(x = c(50, 100 + 1), 
             y = c(middle[x], end[x]), 
             n = (50) + 1)$y[-1])
  }))
### convert into FLQuant for FLasher
f_quant <- FLQuant(NA, dimnames = list(year = 1:100,
                                       iter = seq(n_iter)))
f_quant[] <- t(df)
  
### target * Fcrash
ctrl_rnd <- fwdControl(target = f_quant * c(refpts(brp)["crash", "harvest"]), quant = "f")

### apply fishing history to stock
stk_rnd <- fwd(stk500, control = ctrl_rnd, sr = sr)
plot(stk_rnd, iter = 1:5) +
  labs(x = "Year") + 
  theme_bw() 
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

## Uncertainty - recruitment variability

The operating model and fishing histories above are deterministic
without considering uncertainty. In practice, we should consider some
uncertainty in the OM, e.g. for the stock-recruitment model.

``` r
### create 500 iterations (simulation replicates)
n_iter <- 500
stk500 <- propagate(stk, n_iter)
sr500 <- sr

### create recruitment residuals
### use log-normal distribution with sd = 0.6 and correct for bias
set.seed(1)
residuals(sr500) <- rlnoise(n = n_iter, 
                            len = rec(stk500) %=% (0 - (0.6^2)/2), ### mean (bias corrected)
                            sd = 0.6, 
                            b = 0 ### no autocorrelation
                            )
### plot residuals
plot(residuals(sr500)) + ylim(c(0, NA)) + theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

``` r
summary(residuals(sr500))
```

    ## An object of class "FLQuant" with:
    ## 
    ## dim:    age year unit season area iter 
    ##         1   101  1    1      1    500 
    ## units:   
    ## 
    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    %NAs 
    ##   0.063   0.554   0.834   1.000   1.251   8.217   0.000

``` r
as.data.frame(residuals(sr500)) %>%
  ggplot(aes(x = data)) +
  geom_histogram(bins = 100, alpha = 0.5, linewidth = 0.4, 
                 colour = "black") +
  geom_vline(xintercept = 1, colour = "red") +
  geom_vline(xintercept = exp(0 - (0.6^2)/2), colour = "blue") + ### mean
  labs(x = "Recruitment residuals (multiplicative)") +
  theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-19-2.png)<!-- -->

``` r
### use one-way fishing history with recruitment variability
stk500_noise <- fwd(stk500, control = ctrl_ow, 
                    sr = sr500, residuals = residuals(sr500))
### plot and show first 5 iterations
plot(stk500_noise, iter = 1:5) + theme_bw()
```

![](101_generic_OMs_files/figure-gfm/unnamed-chunk-19-3.png)<!-- -->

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

- ICES. 2025. ICES Guidelines - Advice rules for stocks in category 2
  and 3. Version 3. ICES Guidelines and Policies - Advice Technical
  Guidelines. 31 pp. <https://doi.org/10.17895/ices.pub.28506179>

- von Bertalanffy, L. (1938). A quantitative theory of organic growth
  (Inquries on growth Laws. II). Human Biology, 10 (2), 181–213.
  <https://www.jstor.org/stable/41447359>
