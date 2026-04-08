Introduction to FLR
================

## Start using FLR

Lets start by loading some FLR R packages:

``` r
library(FLCore) # core functionality
```

    ## Loading required package: lattice

    ## Loading required package: iterators

    ## FLCore (Version 2.6.20.9324, packaged: 2025-02-03 14:23:23 UTC)

### `FLQuant`

Data are usually stored in `FLQuant` objects. Let’s create one:

``` r
flq <- FLQuant(1)
flq
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## quant 1
    ##   all 1
    ## 
    ## units:  NA

`FLQuant`s are six-dimensional objects

``` r
dimnames(flq)
```

    ## $quant
    ## [1] "all"
    ## 
    ## $year
    ## [1] "1"
    ## 
    ## $unit
    ## [1] "unique"
    ## 
    ## $season
    ## [1] "all"
    ## 
    ## $area
    ## [1] "unique"
    ## 
    ## $iter
    ## [1] "1"

``` r
str(flq)
```

    ## Formal class 'FLQuant' [package "FLCore"] with 2 slots
    ##   ..@ .Data: num [1, 1, 1, 1, 1, 1] 1
    ##   .. ..- attr(*, "dimnames")=List of 6
    ##   .. .. ..$ quant : chr "all"
    ##   .. .. ..$ year  : chr "1"
    ##   .. .. ..$ unit  : chr "unique"
    ##   .. .. ..$ season: chr "all"
    ##   .. .. ..$ area  : chr "unique"
    ##   .. .. ..$ iter  : chr "1"
    ##   ..@ units: chr "NA"
    ##   ..$ dim     : int [1:6] 1 1 1 1 1 1
    ##   ..$ dimnames:List of 6
    ##   .. ..$ quant : chr "all"
    ##   .. ..$ year  : chr "1"
    ##   .. ..$ unit  : chr "unique"
    ##   .. ..$ season: chr "all"
    ##   .. ..$ area  : chr "unique"
    ##   .. ..$ iter  : chr "1"

Create a more complex `FLQuant` with several ages and years: `FLQuant`s
are six-dimensional objects

``` r
flq <- FLQuant(1:10, dimnames = list(age = 2:3, year = 2001:2005))
flq
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2001 2002 2003 2004 2005
    ##   2  1    3    5    7    9  
    ##   3  2    4    6    8   10  
    ## 
    ## units:  NA

Age is the first dimension of an `FLQuant`. Lets look at the values for
age 2. When accessing a specific age, make sure to include `ac()` (short
for `as.character()`), because the index does not necessarily correspond
to the actual age.

``` r
dimnames(flq)$age
```

    ## [1] "2" "3"

``` r
# try to get values at age 2
flq[2, ] 
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2001 2002 2003 2004 2005
    ##   3  2    4    6    8   10  
    ## 
    ## units:  NA

``` r
# this was actually age 3, try with ac()
flq[ac(2), ]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2001 2002 2003 2004 2005
    ##   2 1    3    5    7    9   
    ## 
    ## units:  NA

``` r
# the same values can also be accessed with the index, but the index for age = 2 is 1
flq[1, ] # probably best avoided because indexing can be confusing
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2001 2002 2003 2004 2005
    ##   2 1    3    5    7    9   
    ## 
    ## units:  NA

The same principle applies for years:

``` r
dimnames(flq)$year
```

    ## [1] "2001" "2002" "2003" "2004" "2005"

``` r
# get year 2003
flq[, ac(2003)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2003
    ##   2 5   
    ##   3 6   
    ## 
    ## units:  NA

Add some iterations:

``` r
flq <- FLQuant(1:100, 
               dimnames = list(age = 2:3, 
                               year = 2001:2005,
                               iter = 1:10))
# the overview shows the median and the median absolute deviation from mad()
flq
```

    ## An object of class "FLQuant"
    ## iters:  10 
    ## 
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2001     2002     2003     2004     2005    
    ##   2 46(37.1) 48(37.1) 50(37.1) 52(37.1) 54(37.1)
    ##   3 47(37.1) 49(37.1) 51(37.1) 53(37.1) 55(37.1)
    ## 
    ## units:  NA

### `FLStock`

Let’s look at an `FLStock` object. North Sea cod from ICES WGNSSK 2018
is included in this repository as `cod4.rds` (see `?saveRDS` about
`*.rds` files).

For R to find the file `cod4.rds`, I recommend setting R’s working
directory to the directory of tutorial 1. To do this in RStudio, use the
“Files” tab in the bottom right panel of RStudio, navigate into
“FLR_examples/1_Intro_to_FLR/”, click the gear icon, and select “Set As
Working Directory”:

![](1_Intro_to_FLR_files/figure-gfm/setwd.png)

``` r
library(ggplotFL) # for plotting
```

    ## Loading required package: ggplot2

    ## 
    ## Attaching package: 'ggplot2'

    ## The following object is masked from 'package:FLCore':
    ## 
    ##     %+%

``` r
stk <- readRDS("cod4.rds")
```

``` r
stk
```

    ## An object of class "FLStock"
    ## 
    ## Name: cod.27.47d 
    ## Description: as used by WGNSSK 2018 
    ## Quant: age 
    ## Dims:  age   year    unit    season  area    iter
    ##  6   56  1   1   1   1   
    ## 
    ## Range:  min  max pgroup  minyear maxyear minfbar maxfbar 
    ##  1   6   6   1963    2018    2   4   
    ## 
    ## Metrics: 
    ##   rec: 97383 - 2261414  (1000) 
    ##   ssb: 44507 - 266191  (t) 
    ##   catch: NA - NA  (t) 
    ##   fbar: 0.42 - 1.05  (f)

A description of `FLStock` and all its slots is available in the help
file (accessed with `?FLStock`).

All slots can be accessed with their accessor functions, e.g. the total
catch

``` r
catch(stk)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   1963   1964   1965   1966   1967   1968   1969   1970   1971   1972  
    ##   all 128102 130035 209069 257988 274999 304445 204484 242643 410498 385791
    ##      year
    ## age   1973   1974   1975   1976   1977   1978   1979   1980   1981   1982  
    ##   all 267843 252714 241132 305329 347182 327061 428086 587443 390754 356376
    ##      year
    ## age   1983   1984   1985   1986   1987   1988   1989   1990   1991   1992  
    ##   all 279032 378275 245642 339692 243840 193767 201155 151592 119678 148985
    ##      year
    ## age   1993   1994   1995   1996   1997   1998   1999   2000   2001   2002  
    ##   all 141383 208173 168056 138777 155600 184807 107733  82922  61987  65036
    ##      year
    ## age   2003   2004   2005   2006   2007   2008   2009   2010   2011   2012  
    ##   all  34437  36471  38104  37577  54641  51795  54026  49106  40687  40764
    ##      year
    ## age   2013   2014   2015   2016   2017   2018  
    ##   all  40757  45192  49900  50310  46369     NA
    ## 
    ## units:  t

or the natural mortality

``` r
m(stk)[, ac(2000:2005)]
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 2000  2001  2002  2003  2004  2005 
    ##   1 1.033 1.038 1.047 1.061 1.077 1.094
    ##   2 0.790 0.811 0.834 0.857 0.880 0.899
    ##   3 0.322 0.335 0.348 0.359 0.366 0.369
    ##   4 0.200 0.200 0.200 0.200 0.200 0.200
    ##   5 0.200 0.200 0.200 0.200 0.200 0.200
    ##   6 0.200 0.200 0.200 0.200 0.200 0.200
    ## 
    ## units:

Additional metrics, such as the mean fishing mortality, can be
calculated from existing slots and functions already exist for these.

The function `fbar(stk)` returns the mean fishing mortality, and is
calculated from the F-at-age values in `harvest(stk)`. The ages included
in this calculation need to be defined for this calculation.

``` r
# mean fishing mortality of fbar ages
range(stk)[c("minfbar", "maxfbar")] # already defined
```

    ## minfbar maxfbar 
    ##       2       4

``` r
# calculate fbar
fbar(stk)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##      year
    ## age   1963  1964  1965  1966  1967  1968  1969  1970  1971  1972  1973  1974 
    ##   all 0.490 0.528 0.579 0.587 0.620 0.656 0.627 0.665 0.747 0.803 0.794 0.763
    ##      year
    ## age   1975  1976  1977  1978  1979  1980  1981  1982  1983  1984  1985  1986 
    ##   all 0.815 0.867 0.829 0.907 0.860 0.930 0.948 1.047 1.046 0.988 0.955 1.001
    ##      year
    ## age   1987  1988  1989  1990  1991  1992  1993  1994  1995  1996  1997  1998 
    ##   all 0.984 1.005 1.019 0.955 0.942 0.936 0.944 0.958 0.992 0.991 0.975 1.001
    ##      year
    ## age   1999  2000  2001  2002  2003  2004  2005  2006  2007  2008  2009  2010 
    ##   all 1.044 1.040 0.976 0.924 0.905 0.859 0.799 0.735 0.689 0.658 0.650 0.578
    ##      year
    ## age   2011  2012  2013  2014  2015  2016  2017  2018 
    ##   all 0.485 0.450 0.442 0.445 0.433 0.423 0.444 0.446
    ## 
    ## units:  f

``` r
### the unit "f" means that this is a fishing mortality, and not a harvest rate (catch/stock)

# spawning stock biomass
ssb(stk)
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
    ## age   2013   2014   2015   2016   2017   2018  
    ##   all  99494 105714 119893 119699 113502 118387
    ## 
    ## units:  t

``` r
# recruitment (first age class)
rec(stk)
```

    ## An object of class "FLQuant"
    ## , , unit = unique, season = all, area = unique
    ## 
    ##    year
    ## age 1963    1964    1965    1966    1967    1968    1969    1970    1971   
    ##   1  398864  651351  874233 1062544  890549  448728  392556 1321591 1734814
    ##    year
    ## age 1972    1973    1974    1975    1976    1977    1978    1979    1980   
    ##   1  428894  635387  631387 1085420  752472 1832441 1121065 1400592 2261414
    ##    year
    ## age 1981    1982    1983    1984    1985    1986    1987    1988    1989   
    ##   1  876555 1439757  800367 1481585  358913 1625467  617457  426224  745534
    ##    year
    ## age 1990    1991    1992    1993    1994    1995    1996    1997    1998   
    ##   1  295322  339399  792194  394504  955384  547278  351284 1089999  111936
    ##    year
    ## age 1999    2000    2001    2002    2003    2004    2005    2006    2007   
    ##   1  229672  422524  154024  233307  115009  196468  154259  359929  168870
    ##    year
    ## age 2008    2009    2010    2011    2012    2013    2014    2015    2016   
    ##   1  190204  183318  274919  132904  179434  226194  317568  155316  109912
    ##    year
    ## age 2017    2018   
    ##   1  385593   97383
    ## 
    ## units:  1000

A complete list of available methods which can be used with `FLStock` is
available with

``` r
methods(class = "FLStock")
```

    ##   [1] [                [<-              +                acc             
    ##   [5] adjust           ageopt           ages             append          
    ##   [9] as.data.frame    as.FLSR          barchart         bwplot          
    ##  [13] catch            catch.n          catch.n<-        catch.sel       
    ##  [17] catch.wt         catch.wt<-       catch<-          coerce          
    ##  [21] coerce<-         combine          computeCatch     computeDiscards 
    ##  [25] computeHarvest   computeLandings  computeQ         computeStock    
    ##  [29] cpue             dbind            depletion        desc            
    ##  [33] desc<-           dim              dimnames         dimnames<-      
    ##  [37] dims             discards         discards.n       discards.n<-    
    ##  [41] discards.ratio   discards.ratio<- discards.sel     discards.wt     
    ##  [45] discards.wt<-    discards<-       divide           dotplot         
    ##  [49] exb              expand           fapex            fbar            
    ##  [53] fec              FLQuants         FLStockR         FLStocks        
    ##  [57] fwdWindow        getPlural        ggplot           harvest         
    ##  [61] harvest.spwn     harvest.spwn<-   harvest<-        histogram       
    ##  [65] hr               index            iter             iter<-          
    ##  [69] landings         landings.n       landings.n<-     landings.sel    
    ##  [73] landings.wt      landings.wt<-    landings<-       leslie          
    ##  [77] m                m.spwn           m.spwn<-         m<-             
    ##  [81] mat              mat<-            mbar             mcf             
    ##  [85] metrics          model.frame      name             name<-          
    ##  [89] plot             print            production       propagate       
    ##  [93] qapply           r                range            range<-         
    ##  [97] rec              rec<-            refpts<-         rngage          
    ## [101] rngage<-         rngyear          rngyear<-        ruleset         
    ## [105] setPlusGroup     show             simplify         slim            
    ## [109] slots            sp               split            spr0            
    ## [113] sr               sr<-             ssb              ssbpurec        
    ## [117] ssf              standardUnits    stock            stock.n         
    ## [121] stock.n<-        stock.wt         stock.wt<-       stock<-         
    ## [125] stripplot        summary          survey           survprob        
    ## [129] transform        trim             tsb              units           
    ## [133] units<-          update           vb               vecage          
    ## [137] vecyear          verify           window           wt<-            
    ## [141] xyplot           z                zbar            
    ## see '?methods' for accessing help and source code

### Plotting

A stock summary plot

``` r
plot(stk)
```

![](1_Intro_to_FLR_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

Plot individual elements, e.g. catch

``` r
plot(catch(stk))
```

    ## Warning: Removed 1 row containing missing values or values outside the scale range
    ## (`geom_line()`).

![](1_Intro_to_FLR_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->
