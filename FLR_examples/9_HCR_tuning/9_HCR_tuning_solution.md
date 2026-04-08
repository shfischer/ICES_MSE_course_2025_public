Tune the HCR - solution
================

1.  Keep Ftrgt = 0.31 and test three Btrigger values: 75000 (half),
    150000 (default) and 300000 (double).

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

``` r
input$ctrl$phcr@args
```

    ## $Btrigger
    ## [1] 150000
    ## 
    ## $Ftrgt
    ## [1] 0.31

``` r
### Btrigger = 75000
input75 <- input
input75$ctrl$phcr@args$Btrigger <- 75000
### Btrigger = 300000
input300 <- input
input300$ctrl$phcr@args$Btrigger <- 300000


set.seed(1)
res75 <- do.call(mp, input75)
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
res150 <- do.call(mp, input)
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
res300 <- do.call(mp, input300)
```

    ## Running on 5 nodes.

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -

    ## 2018  - 2019  - 2020  - 2021  - 2022  - 2023  - 2024  - 2025  - 2026  - 2027  -
  

Then we can compare the outcome

``` r
plot(FLStocks("Btrigger = 75 000" =  stock(res75),
              "Btrigger = 150 000" =  stock(res150),
              "Btrigger = 300 000" =  stock(res300)),
     probs = c(0.05, 0.25, 0.5, 0.75, 0.95))
```

![](9_HCR_tuning_solution_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
stks <- FLStocks("75000" =  stock(res75),
              "150000" =  stock(res150),
              "300000" =  stock(res300))
catch <- sapply(stks, function(x) median(catch(x)[, ac(2019:2028)]))
catch
```

    ##   75000  150000  300000 
    ## 43946.0 45076.0 40343.5

``` r
### plot catch vs. Btrigger
as.data.frame(catch) %>%
  rownames_to_column("Btrigger") %>%
  mutate(Btrigger = as.numeric(Btrigger)) %>%
  ggplot(aes(x = Btrigger, y = catch)) +
  geom_point() +
  geom_line() +
  labs(x = "Btrigger (tonnes)", y = "Median catch (tonnes)")
```

![](9_HCR_tuning_solution_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->
