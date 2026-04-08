Tune the HCR
================

## Introduction

So far, we have always used the same HCR parameters. The purpose of an
MSE is often to check alternative HCRs or HCR parameterisations.

## Preparation

We can use the same example from a previous tutorial and also use
parallelisation to speed it up.

``` r
library(mse)
library(FLfse)
library(stockassessment)
library(tidyr)
library(dplyr)
library(tibble)
input <- readRDS("input.rds")

### set up parallel environment
n_workers <- 5
plan(multisession, workers = n_workers)
. <- foreach(i = seq(n_workers)) %dofuture% {
  suppressPackageStartupMessages(library(mse))
  suppressPackageStartupMessages(library(FLfse))
  suppressPackageStartupMessages(library(stockassessment))
}
input$parallel <- n_workers
```

## Run different HCR parameterisations

The HCR parameters are stored in the `phcr` module (parameterisation of
HCR).

``` r
input$ctrl$phcr@args
```

    ## $Btrigger
    ## [1] 150000
    ## 
    ## $Ftrgt
    ## [1] 0.31

Lets try three different Ftrgt values:

``` r
### Ftrgt = 0.2
input0.2 <- input ### copy input object
input0.2$ctrl$phcr@args$Ftrgt <- 0.2 ### adapt Ftrgt
### Ftrgt = 0.4
input0.4 <- input
input0.4$ctrl$phcr@args$Ftrgt <- 0.4
### Ftrgt = 0.5
input0.5 <- input
input0.5$ctrl$phcr@args$Ftrgt <- 0.5
```

And then run these. Remember to use the same random number seed so that
these runs can be compared.

``` r
### Ftrgt = 0.2
set.seed(1)
res0.2 <- do.call(mp, input0.2)
```

    ## Running on 5 nodes.

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -


``` r
### Ftrgt = 0.31 (default)
set.seed(1)
res0.31 <- do.call(mp, input)
```

    ## Running on 5 nodes.

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

``` r
### Ftrgt = 0.4
set.seed(1)
res0.4 <- do.call(mp, input0.4)
```

    ## Running on 5 nodes.

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

``` r
### Ftrgt = 0.5
set.seed(1)
res0.5 <- do.call(mp, input0.5)
```

    ## Running on 5 nodes.

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

Then we can compare the outcome

``` r
plot(FLStocks("Ftrgt = 0.2" =  stock(res0.2),
              "Ftrgt = 0.31" =  stock(res0.31),
              "Ftrgt = 0.4" =  stock(res0.4),
              "Ftrgt = 0.5" =  stock(res0.5)),
     probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](9_HCR_tuning_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

Assuming we want to maximise the catch over the entire simulation
period, we can compare the resulting catch:

``` r
stks <- FLStocks("0.2" =  stock(res0.2),
                 "0.31" =  stock(res0.31),
                 "0.4" =  stock(res0.4),
                 "0.5" =  stock(res0.5))
catch <- sapply(stks, function(x) median(catch(x)[, ac(2019:2028)]))
catch
```

    ##     0.2    0.31     0.4     0.5 
    ## 38820.5 45448.5 44420.0 43815.0

``` r
### plot catch vs. Ftrgt
as.data.frame(catch) %>%
  rownames_to_column("Ftrgt") %>%
  mutate(Ftrgt = as.numeric(Ftrgt)) %>%
  ggplot(aes(x = Ftrgt, y = catch)) +
  geom_point() +
  geom_line() +
  labs(x = "Ftrgt", y = "Median catch (tonnes)")
```

![](9_HCR_tuning_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->
