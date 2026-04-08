Windows and Rtools issues
================

Sometimes, after the installation of Rtools for R version 4.x on
Windows, R does not find the rtools and returns an error message such
as:

``` r
library(devtools)
## WARNING: Rtools is required to build R packages but is not currently
## installed. Please download and install the appropriate version of Rtools
## before proceeding:
## 
## https://cran.rstudio.com/bin/windows/Rtools/
```

or, R finds rtools but the compilation of R packages fails with error
messages such as:

``` r
remotes::install_github("flr/FLBRP", ref = "0ff1a4f")
## (... [output truncated])
## make[1]: ar: Command not found
## make[1]: *** [Makefile:34: ../adolc.a] Error 127
## (...)
## ERROR: compilation failed for package (...)
## Warning message:
## In i.p(...) :
##   installation of package ‘(...).tar.gz’ had non-zero exit status
```

This can happen if the environment variables for rtools are not set
properly and R cannot find the necessary build tools.

Please check if the environment variable `RTOOLS44_HOME` is set:

``` r
Sys.getenv("RTOOLS44_HOME")
```

    ## [1] "C:\\rtools44"

This should give an indication where rtools are installed.

Please check if R can find the build tools with:

``` r
Sys.which("make")
```

    ##                               make 
    ## "C:\\rtools44\\usr\\bin\\make.exe"

``` r
Sys.which("ar")
```

    ##                                        ar 
    ## "C:\\rtools44\\X86_64~1.POS\\bin\\ar.exe"

If any of the previous commands returns an empty result, e.g.

``` r
## ar 
## ""
```

this means that we need to set the environment variables manually.

We can do this with a `.Rprofile` file. Please open this file with

``` r
file.edit("~/.Rprofile")
```

and add the following code at the end of the file, assuming rtools44 are
installed in `C:/rtools44`:

``` r
Sys.setenv(PATH = paste("C:/rtools44/usr/bin",
                        "C:/rtools44/mingw64/bin",
                        Sys.getenv("PATH"), sep = ";"))
```

Then, save this file, close it and restart R.

After restarting R, check if rtools can be loaded successfully

``` r
library(devtools)
```

and that R find the build tools:

``` r
Sys.which("make")
```

    ##                               make 
    ## "C:\\rtools44\\usr\\bin\\make.exe"

``` r
Sys.which("ar")
```

    ##                                        ar 
    ## "C:\\rtools44\\X86_64~1.POS\\bin\\ar.exe"

After these modifications, you should be able to compile R packages from
source.
