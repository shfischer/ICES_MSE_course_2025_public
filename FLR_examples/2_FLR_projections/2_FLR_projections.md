Forecasting with FLasher
================

## Projections with FLasher

This document shows how to project a stock forward with the FLR package
`FLasher`.

First, we need to load the FLR packages:

``` r
library(FLCore) # core functionality
library(FLasher) # for projections
library(ggplotFL) # for plotting
```

### Prepare a stock for the projection

We will use North Sea cod.

``` r
stk <- readRDS("cod4.rds")
plot(stk)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

The stock needs to be extended for the period we want to model.

``` r
range(stk)
```

    ##       min       max plusgroup   minyear   maxyear   minfbar   maxfbar 
    ##         1         6         6      1963      2018         2         4

``` r
tail(catch(stk), 5)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2014  2015  2016  2017  2018 
    ##   all 45192 49900 50310 46369    NA
    ## 
    ## units:  t

Some data exists up to 2018 but catch data ends in 2017. For this simple
example, we cut off all data after 2017 (all available data should be
included in an OM, see next day’s tutorial). The function `stf` allows
to add more years to the end of the time series.

``` r
stk_stf <- window(stk, end = 2017) # cut off data after 2017
stk_stf <- stf(stk_stf, nyears = 10) # add 10 years
range(stk_stf)
```

    ##       min       max plusgroup   minyear   maxyear   minfbar   maxfbar 
    ##         1         6         6      1963      2027         2         4

Some data need to be defined for the projection period. This includes
biological data:

- `catch.wt`: Catch weights at age
- `discards.wt`: Discards weights at age
- `landings.wt`: Landings weights at age
- `stock.wt`: Stock weights at age
- `m`: Natural mortality
- `mat`: Maturity
- `harvest.spwn`: Proportion of F before spawning
- `m.spwn`: Proportion of M before spawning

By default, these slots are filled with the average of most recent 3
years, and this is kept constant for the entire projected period. This
can be changed with the `wts.nyears` argument of `stf()`. See the help
file `?stf` for details.

Also, some fishery data need to be filled.

`stf` also fills the `harvest` slot, containing the fishing mortality at
age. This slot is used to define the fisheries selectivity for the
projected years. By default, this is also a 3-year average but can be
adapted with the `fbar.nyears` argument of `stf`.

The discard rate for the projected years is stored in `discards.n` and
`landings.n`. E.g. discards for the projection can be set to zero by
filling `discards.n` with 0 for the projected years. By default, this is
also a 3-year average but can be adapted with the `disc.nyears` argument
of `stf`.

``` r
plot(stk_stf) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-5-1.png)<!-- --> In
the figure above, the vertical line indicates where the projection
period starts. Grey dots (for recruitment, SSB and fbar) indicate
missing (`NA`) values.

### Recruitment model

For ages above the recruitment age, the stock numbers can be calculated
from the values the year before, minus those lost due to natural and
fishing mortality. For the recruits, a recruitment model needs to be
defined.

In FLR, recruitment models are stored as `FLSR` objects. We can create a
recruitment model from the `FLStock` object. Several stock-recruitment
models are included, e.g. geometric mean, segment regression
(hockey-stick), Beverton-Holt, or Ricker. A list with available models
is available from `?SRModels`. It is also possible to define custom made
models.

We will start with a segmented regression:

``` r
sr <- as.FLSR(stk, model = "segreg") # create FLSR
sr <- fmle(sr) # fit model
plot(sr)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

### Projection target

`fwdControl()` defines the target for a projection with `FLasher`,
e.g. catch:

``` r
ctrl <- data.frame(year = 2018,
                   quant = "catch",
                   value = 100000)
ctrl <- fwdControl(ctrl)
```

Then, `fwd` does the actual projection, using the stock, the recruitment
model and the target:

``` r
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
fbar(stk_fwd)[, ac(2018)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2018 
    ##   all 0.956
    ## 
    ## units:  f

``` r
catch(stk_fwd)[, ac(2018)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   2018 
    ##   all 1e+05
    ## 
    ## units:  t

`fwd()` has now inserted the fishery data (catch, F) for the specified
year (2018). If there are already fishery data for this year, `fwd()`
will overwrite them.

The `harvest` slot (storing fishing mortality) for 2018 already
contained some values . These were not real fishing mortality values,
but the selectivity defined above with `stf()`. `fwd` works out the
desired catch (defined with `ctrl`) and uses the predefined selectivity
to estimate the catch at age.

``` r
harvest(stk_fwd)[, ac(2018)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2018 
    ##   1 0.118
    ##   2 0.699
    ##   3 1.113
    ##   4 1.057
    ##   5 1.004
    ##   6 0.588
    ## 
    ## units:  f

``` r
catch.n(stk_fwd)[, ac(2018)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2018 
    ##   1 29209
    ##   2 35409
    ##   3  4871
    ##   4  3323
    ##   5  3232
    ##   6  1864
    ## 
    ## units:  1000

Biological data (weights at age, etc) remain untouched, but need to be
defined before the projection.

It is also possible to target (mean) fishing mortality directly:

``` r
ctrl <- data.frame(year = 2018:2027,
                   quant = "f",
                   value = seq(from = 0.5, to = 0, length.out = 10))
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

Several other target (for `quant` above) are possible, and include:

- `catch`, `landings`, `discards`: catch
- `f`: mean fishing mortality
- `ssb_end`, `biomass_end`: SSB and biomass
- `ssb_spawn`, `biomass_spawn`: SSB and biomass at the time of spawning
- `ssb_flash`, `biomass_flash`: SSB and biomass similar to the older
  `FLash` R package

Relative targets are possible, e.g. reduce F by 10% per year:

``` r
ctrl <- data.frame(year = 2018:2027,
                   quant = "f",
                   value = 0.9,
                   relYear = 2017:2026)
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

Mininum and maximum target:

``` r
# target Fbar = 1, but catch must not exceed 100000
ctrl <- data.frame(year = rep(2018:2027, each = 2),
                   quant = c("f", "catch"),
                   value = c(1, NA),
                   min = NA,
                   max = c(NA, 100000))
ctrl <- fwdControl(ctrl)
stk_fwd <- fwd(stk_stf, control = ctrl, sr = sr)
plot(stk_fwd) + geom_vline(xintercept = 2017.5)
```

![](2_FLR_projections_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

More examples are available from
<https://flr-project.org/doc/Forecasting_on_the_Medium_Term_for_advice_using_FLasher.html>
