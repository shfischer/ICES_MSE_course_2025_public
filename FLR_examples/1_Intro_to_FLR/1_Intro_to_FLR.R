#' ---
#' title: "Introduction to FLR"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#' 
## ----setup, include=FALSE--------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Start using FLR
#' 
#' Lets start by loading some FLR R packages:
#' 
## --------------------------------------------------------------------------------------
library(FLCore) # core functionality

#' 
#' ### `FLQuant`
#' 
#' Data are usually stored in `FLQuant` objects. Let's create one:
#' 
## --------------------------------------------------------------------------------------
flq <- FLQuant(1)
flq

#' 
#' `FLQuant`s are six-dimensional objects
#' 
## --------------------------------------------------------------------------------------
dimnames(flq)
str(flq)

#' 
#' Create a more complex `FLQuant` with several ages and years: `FLQuant`s are six-dimensional objects
#' 
## --------------------------------------------------------------------------------------
flq <- FLQuant(1:10, dimnames = list(age = 2:3, year = 2001:2005))
flq

#' 
#' Age is the first dimension of an `FLQuant`. Lets look at the values for age 2. When accessing a specific age, make sure to include `ac()` (short for `as.character()`), because the index does not necessarily correspond to the actual age.
#' 
## --------------------------------------------------------------------------------------
dimnames(flq)$age
# try to get values at age 2
flq[2, ] 
# this was actually age 3, try with ac()
flq[ac(2), ]
# the same values can also be accessed with the index, but the index for age = 2 is 1
flq[1, ] # probably best avoided because indexing can be confusing

#' 
#' The same principle applies for years:
#' 
## --------------------------------------------------------------------------------------
dimnames(flq)$year
# get year 2003
flq[, ac(2003)]

#' 
#' Add some iterations:
#' 
## --------------------------------------------------------------------------------------
flq <- FLQuant(1:100, 
               dimnames = list(age = 2:3, 
                               year = 2001:2005,
                               iter = 1:10))
# the overview shows the median and the median absolute deviation from mad()
flq

#' 
#' ### `FLStock`
#' 
#' Let's look at an `FLStock` object. North Sea cod from ICES WGNSSK 2018 is included in this repository as `cod4.rds` (see `?saveRDS` about `*.rds` files).
#' 
#' For R to find the file `cod4.rds`, I recommend setting R's working directory to the directory of tutorial 1. To do this in RStudio, use the "Files" tab in the bottom right panel of RStudio, navigate into "FLR_examples/1_Intro_to_FLR/", click the gear icon, and select "Set As Working Directory":
#' 
#' ![](1_Intro_to_FLR_files/figure-gfm/setwd.png)
#' 
## ----echo = TRUE, results = "hide"-----------------------------------------------------
library(ggplotFL) # for plotting
stk <- readRDS("cod4.rds")

#' 
## --------------------------------------------------------------------------------------
stk

#' 
#' A description of `FLStock` and all its slots is available in the help file (accessed with `?FLStock`).
#' 
#' All slots can be accessed with their accessor functions, e.g. the total catch
#' 
## --------------------------------------------------------------------------------------
catch(stk)

#' 
#' or the natural mortality
#' 
## --------------------------------------------------------------------------------------
m(stk)[, ac(2000:2005)]

#' 
#' Additional metrics, such as the mean fishing mortality, can be calculated from existing slots and functions already exist for these.
#' 
#' The function `fbar(stk)` returns the mean fishing mortality, and is calculated from the F-at-age values in `harvest(stk)`. The ages included in this calculation need to be defined for this calculation.
#' 
## --------------------------------------------------------------------------------------
# mean fishing mortality of fbar ages
range(stk)[c("minfbar", "maxfbar")] # already defined
# calculate fbar
fbar(stk)
### the unit "f" means that this is a fishing mortality, and not a harvest rate (catch/stock)

# spawning stock biomass
ssb(stk)

# recruitment (first age class)
rec(stk)

#' 
#' A complete list of available methods which can be used with `FLStock` is available with
#' 
## --------------------------------------------------------------------------------------
methods(class = "FLStock")

#' 
#' ### Plotting
#' 
#' A stock summary plot
#' 
## ----dpi=300---------------------------------------------------------------------------
plot(stk)

#' 
#' Plot individual elements, e.g. catch
#' 
## ----dpi=300---------------------------------------------------------------------------
plot(catch(stk))

