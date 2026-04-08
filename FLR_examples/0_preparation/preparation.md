Preparation for MSE course
================

## Overview

Most of the practical examples of MSE course will use R and FLR
(Fisheries Library in R, <https://flr-project.org/>,
<https://github.com/flr/>). This document provides an overview of what
is required to run the examples on your computer.

Please follow these instructions and install or update the software on
your computer. If you experience problems, please contact me
(<email redacted>) or create an
[issue](../../../../issues/new) in this GitHub repository .

## Software

### R

A recent version of R (R version \>= 4.4) is required for the course. I
recommend installing R version 4.4.2, e.g. from
<https://cloud.r-project.org/bin/windows/base/R-4.4.2-win.exe> for
Windows. You do not need administrator privileges for this.

For other platforms (Mac, Linux), follow the instructions on
<https://cloud.r-project.org/>.

If you already have R installed, you can check the version with

``` r
sessionInfo()
```

    ## R version 4.4.2 (2024-10-31 ucrt)
    ## Platform: x86_64-w64-mingw32/x64
    ## Running under: Windows 10 x64 (build 19045)
    ## 
    ## Matrix products: default
    ## 
    ## 
    ## locale:
    ## [1] LC_COLLATE=English_United Kingdom.utf8 
    ## [2] LC_CTYPE=English_United Kingdom.utf8   
    ## [3] LC_MONETARY=English_United Kingdom.utf8
    ## [4] LC_NUMERIC=C                           
    ## [5] LC_TIME=English_United Kingdom.utf8    
    ## 
    ## time zone: Europe/London
    ## tzcode source: internal
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] compiler_4.4.2    fastmap_1.2.0     cli_3.6.3         tools_4.4.2      
    ##  [5] htmltools_0.5.8.1 rstudioapi_0.17.1 yaml_2.3.10       rmarkdown_2.29   
    ##  [9] knitr_1.49        xfun_0.50         digest_0.6.37     rlang_1.1.5      
    ## [13] evaluate_1.0.3

and update R by installing a newer version if necessary.

### R resources

Some (basic) R knowledge is required to follow the practicals. If you
have never used R before, there are free online resources available,
e.g.

- “R for Data Science” by Hadley Wickham, Mine Cetinkaya-Rundel &
  Garrett Grolemund - <http://r4ds.hadley.nz/>

- “R Cookbook” by James Long & Paul Teetor - <https://rc2e.com/>

No prior knowledge of FLR is required for the course and FLR as a tool
for MSE will be introduced during the course. If you are eager to start
with FLR before the course, there are some (possibly outdated…)
tutorials available from the official FLR website at
<https://flr-project.org/#tutorials>.

### R editor

Please also install an R editor. I recommend RStudio Desktop, which is
available from <https://posit.co/download/rstudio-desktop/>. Because R
4.4.2 is relatively new, please install/update a recent version of
RStudio. Older versions of RStudio can cause issues when compiling R
packages or plotting.

Administrator privileges might be required to install RStudio.

RStudio is particularly useful because of its debugging capabilities,
which we will use during the course.

If you use RStudio, please set up a project within RStudio for the
course:

- Click on “File” on the top left, select “New Project”. Select
  “Existing Directory”, click on “Browse” and navigate to the directory
  where you downloaded the material for the course, and “Create
  Project”.

- Alternatively, if you have already linked git/GitHub to RStudio, you
  can create a new project in RStudio and link it directly to this
  repository.

### Installing R and FLR packages (simple)

Installing the FLR packages has become much simpler and there are now
binary (compiled) versions available for Windows/Mac/Linux. The required
packages (and their dependencies) can be installed with:

``` r
### packages on CRAN
install.packages(c("dplyr", "tidyr"))
### packages not on CRAN
install.packages(pkgs = c("mse", "FLfse", "stockassessment"), 
                 repos = c(FLR="https://flr.r-universe.dev",
                 CRAN = "https://cloud.r-project.org"))
```

This code snippet will install all R packages required for the MSE
course.

The rest of this document is for more experienced R users who want to
compile the FLR packages from source (useful for debugging) but is
optional and can be skipped.

### Installing FLR packages from source (optional - for more experienced R users)

For easier debugging the R code, it is convenient to install the FLR
packages from source. The following sections describe how to do this. If
you have time before the course, please try these instructions. However,
this is not a requirement for the course.

To compile R packages from source, you will need the relevant compilers
for your system.

#### Windows: Rtools

On Windows, the compilers are neatly available as an Rtools software
package from <https://cran.r-project.org/bin/windows/Rtools/>. For R
4.4.x, these can be downloaded directly from
<https://cran.r-project.org/bin/windows/Rtools/rtools44/files/rtools44-6414-6401.exe>.
After downloading, please install Rtools by executing the file. You do
not need administrator privileges for this.

#### \[Optional\] Package management with `renv`

This step is optional. The installation of R packages can be managed
with the `renv` package. `renv` creates a local R package library and
stores package version information in a \[`renv.lock`\] file. This means
packages are installed locally and do not affect other packages
installed on the system and makes it possible to have different versions
of an R package for different projects. If you use RStudio, please only
use renv inside an RStudio project. See
<https://rstudio.github.io/renv/> for details. `renv` can be set up
with:

``` r
install.packages("renv")
renv::activate()
options(renv.config.install.verbose=TRUE) # display output during package install
```

If `renv` is causing issues with the installation of R packages, it can
be deactivated again with

``` r
renv::deactivate()
```

#### R packages

We need some R packages for R package compilation. These can be
installed from inside R with

``` r
install.packages(c("devtools", "remotes"))
```

After installing these, please check if you can load devtools without
errors:

``` r
library("devtools")
```

    ## Loading required package: usethis

There should not be any error message here. On Windows, if there is an
error message, such as

``` r
## WARNING: Rtools is required to build R packages but is not currently
## installed. Please download and install the appropriate version of Rtools
## before proceeding:
## 
## https://cran.rstudio.com/bin/windows/Rtools/
```

please check if you have installed Rtools, as described above. If you
are sure you have Rtools installed, and the message still appears,
please ensure you have the right version of Rtools for your version of R
installed (Rtools44 for R 4.4.x), and that you use the latest version of
RStudio. If you still receive and error message please see
[`Windows_Rtools.md`](Windows_Rtools.md).

On Linux, the installation of R packages can fail if system dependencies
such as libcurl are missing. However, R will return an error message and
provide help how they can be installed, e.g. in Ubuntu, libcurl can be
installed (outside R) with `sudo apt install libcurl4-openssl-dev`.

#### Non-CRAN R packages

Some R packages are not available from CRAN and need to be installed
from other sources.

The following sections provide instructions how to compile these R
packages from source code.

If the installation of any of the following packages fails on Windows,
please see [`Windows_Rtools.md`](Windows_Rtools.md).

#### SAM

The `stockassessment` package for running the SAM stockassessment model
is available from <https://github.com/fishfollower/SAM/> and can be
installed with:

``` r
remotes::install_github("fishfollower/SAM/stockassessment", ref = "7e947de", INSTALL_opts = c("--with-keep.source"))
### --with-keep.source to keep source code for easier debugging
```

and check

``` r
library(stockassessment)
```

There might be a warning message such as:

``` r
Warning message:
In checkMatrixPackageVersion() : Package version inconsistency detected.
TMB was built with Matrix version 1.3.4
Current Matrix version is 1.3.3
Please re-install 'TMB' from source using install.packages('TMB', type = 'source') or ask CRAN for a binary version of 'TMB' matching CRAN's 'Matrix' package
```

This message can safely be ignored and SAM will work anyway (but you can
update `TMB` if you want, as indicated in the warning message).

### FLR packages

The FLR packages are not available from CRAN and most are available from
FLR’s repository. If you have older version installed, please also
update to the versions described here.

Usually, it is advisable to install the latest release versions, which
can be installed with

``` r
# FLCore installation example
# install.packages(pkgs = "FLCore", 
#                  repos = "http://flr-project.org/R")
# Click on "Yes" if the query "Do you want to attempt to install these from 
#   sources?" appears
```

However, to make sure that everything is running and all participants
are using exactly the same package version, we will install the FLR
package versions as of early 2024.

Please install exactly the version described here, otherwise there may
be some version incompatibilities and the course tutorials might not
work.

#### Install `FLCore` (FLR’s core classes and methods)

``` r
remotes::install_github("flr/FLCore", ref = "f1db226", INSTALL_opts = c("--with-keep.source"))
```

Once the package is installed, please check if it can be loaded. This
will produce some (expected) messages. As long as there are no error
messages, everything is fine.

``` r
library("FLCore")
```

    ## Loading required package: lattice

    ## Loading required package: iterators

    ## FLCore (Version 2.6.20.9324, packaged: 2025-02-10 10:31:19 UTC)

#### `ggplotFL` (plotting)

``` r
remotes::install_github("flr/ggplotFL", ref = "816a150", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("ggplotFL")
```

    ## Loading required package: ggplot2

    ## 
    ## Attaching package: 'ggplot2'

    ## The following object is masked from 'package:FLCore':
    ## 
    ##     %+%

#### `FLFishery` (fishing fleets)

``` r
remotes::install_github("flr/FLFishery", ref = "4cc95a2", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("FLFishery")
```

#### `FLBRP` (biological reference points)

``` r
remotes::install_github("flr/FLBRP", ref = "ed8d4f7", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("FLBRP")
```

    ## 
    ## Attaching package: 'FLBRP'

    ## The following object is masked from 'package:stockassessment':
    ## 
    ##     ypr

#### `FLasher` (forecasting)

``` r
remotes::install_github("flr/FLasher", ref = "8c1317f", INSTALL_opts = c("--with-keep.source"))
```

When loading `FLasher`, there will be a (arbitrary) start-up message,
this is normal:

``` r
library("FLasher")
```

    ## FLasher: Into your ocean of love

#### `mse` (MSE framework)

``` r
remotes::install_github("flr/mse", ref = "4f50190", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("mse")
```

    ## Loading required package: doFuture

    ## Loading required package: foreach

    ## Loading required package: future

    ## Loading required package: data.table

    ## Loading required package: progressr

    ## 
    ## Attaching package: 'mse'

    ## The following object is masked from 'package:stockassessment':
    ## 
    ##     hcr

#### `FLfse` (for using SAM with FLR)

``` r
remotes::install_github("flr/FLfse/FLfse", ref = "7ddf642", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("FLfse")
```

    ## Warning: replacing previous import 'FLCore::weighted.mean' by
    ## 'stats::weighted.mean' when loading 'FLfse'

#### `FLife` (for creating operating models with life-history data)

``` r
remotes::install_github("flr/FLife", ref = "16b3476", INSTALL_opts = c("--with-keep.source"))
```

``` r
library("FLife")
```

    ## Warning: multiple methods tables found for 'leslie'

    ## 
    ## Attaching package: 'FLife'

    ## The following object is masked from 'package:FLBRP':
    ## 
    ##     leslie

    ## The following objects are masked from 'package:FLCore':
    ## 
    ##     gompertz, leslie, lopt, richards

## Checking package versions

If you experience unusual error message when trying to run the
tutorials, such as

    ## Error in validObject(.Object) :
    ## [truncated]

or

    ## Error in ctrl$value[1, ] : incorrect number of dimensions

This is most likely due to a different (incompatible) version of one the
FLR packages. For example, this can happen when you install/update an
FLR package and are being asked if you want to update another R package.
Please only select to update CRAN packages, never FLR packages, for the
purpose of this course.

If you are having issues, please check the package versions and make
sure you have the correct versions (and GitHubSHA1) installed, and if
not, install the versions instructed above.

``` r
packageDescription("FLCore", fields = c("Version", "GithubSHA1"))
```

    ## Version: 2.6.20.9324
    ## GithubSHA1: f1db2268b70929c91883493cec12729bb235b138

``` r
packageDescription("ggplotFL", fields = c("Version", "GithubSHA1"))
```

    ## Version: 2.7.0.9139
    ## GithubSHA1: 816a1506c67d18f122b626383b6bd8c5cefe29ef

``` r
packageDescription("FLFishery", fields = c("Version", "GithubSHA1"))
```

    ## Version: 0.3.8.9012
    ## GithubSHA1: 4cc95a2e98a287e5b322a4cec173bf3748381427

``` r
packageDescription("FLBRP", fields = c("Version", "GithubSHA1"))
```

    ## Version: 2.5.9.9051
    ## GithubSHA1: ed8d4f768e88839241219147a90ef8501ac118a4

``` r
packageDescription("FLasher", fields = c("Version", "GithubSHA1"))
```

    ## Version: 0.7.1.9223
    ## GithubSHA1: 8c1317fc4cc567707f989e8624463f8fe27d4555

``` r
packageDescription("mse", fields = c("Version", "GithubSHA1"))
```

    ## Version: 2.2.3.9354
    ## GithubSHA1: 4f50190052c64e2768e8cdea201d079d3dee80b6

``` r
packageDescription("FLfse", fields = c("Version", "GithubSHA1"))
```

    ## Version: 1.0.2
    ## GithubSHA1: 7ddf642e0fa9998ed54efcc2325304cd006701ce

``` r
packageDescription("FLife", fields = c("Version", "GithubSHA1"))
```

    ## Version: 3.4.0
    ## GithubSHA1: 16b34762fe075a44dd225756db34bc0ed69d26fd

For the SAM package `stockassessment`, the exact version is less
important as long as any recent version is installed, e.g.

``` r
packageDescription("stockassessment", fields = c("Version", "GithubSHA1"))
```

    ## Version: 0.12.0
    ## GithubSHA1: 7e947decf551ffb850a7164794176a61c4975569
