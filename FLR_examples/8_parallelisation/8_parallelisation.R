#' ---
#' title: "Parallelisation"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' ---
#' 
## ----setup, include=FALSE---------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Introduction
#' 
#' So far, the examples were running on a single CPU core (or thread). The MSE can be sped up by spreading the computations over several parallel R processes. FLR's mse has been designed for internal parallelisation.
#' 
#' Internally, `mp()` can use a `foreach` loop to iterate over the simulation replicates, and uses the parallelisation facilities provided by the R package `doFuture`.
#' 
#' ## Example parallelisation
#' 
#' We can use the same example from a previous tutorial.
#' 
## ----warning=FALSE, message = FALSE-----------------------------------------------
library(mse)
library(FLfse)
library(stockassessment)

### load MSE input
input <- readRDS("input.rds")

### find number of cores (or threads) on the current system
parallel::detectCores()

#' 
#' We need to set up parallel workers (independent R processes) over which we want to spread the computations. The number of parallel workers should not exceed the value provided by `parallel::detectCores()`. It is also useful to leave some CPU cores free for system processes.
#' 
## ----warning=FALSE, message = FALSE-----------------------------------------------
### example: use 5 parallel workers
n_workers <- 5
n_workers

#' 
## ----warning=FALSE, message = FALSE-----------------------------------------------
### set up parallel workers
plan(multisession, workers = n_workers)
### load R packages in all parallel workers
. <- foreach(i = seq(n_workers)) %dofuture% {
  suppressPackageStartupMessages(library(mse))
  suppressPackageStartupMessages(library(FLfse))
  suppressPackageStartupMessages(library(stockassessment))
}

### pass argument to mp() to parallelise
input$parallel <- n_workers

#' 
#' The value in `input$parallel` defines into how many parts the simulation is split (5 in this example. The example has a total of 10 simulation replicates (iterations). This means that we have 5 parts, and each of these contains 2 replicates.
#' 
## ----dpi = 300--------------------------------------------------------------------
### run mp in parallel
set.seed(1)
system.time(
  res <- do.call(mp, input)
)
plot(res, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) +
  geom_vline(xintercept = 2018.5)

#' 
#' Once the computations are done, it is a good idea to close down the parallel workers because they may block memory resources.
#' 
## ---------------------------------------------------------------------------------
plan(sequential)

#' 
#' ## Some notes on parallelisation
#' 
#' ### Computational overhead
#' 
#' Setting up parallelisation, e.g. setting up the parallel workers, splitting the simulation into several parts and sending the parts to the parallel workers, and combining the results from the parallel workers can take some time. This means that parallelisation does not always reduce the total run time and could even increase the run time when there are only few simulation replicates.
#' 
#' ### `renv`
#' 
#' The `renv` package for R package management can interfere with parallelisation, e.g. because it "sandboxes" R base packages. This can take a very long time (hours), when running simulations on a high-performance computing (HPC) system. This behaviour can be changed with the `.Renviron` file:
#' 
#' ```         
#' file.edit("~/.Renviron")
#' ```
#' 
#' by adding the following to the file:
#' 
#' ```         
#' RENV_CONFIG_SANDBOX_ENABLED = FALSE
#' ```
#' 
#' then saving the file, and restarting R.
#' 
#' ### `future`
#' 
#' Internally, the `mse` package uses `doFuture` and `future` for parallelisation. There are some bugs in this framework and the same code may work perfectly when run without parallelisation but can fail in parallel. Even though global variables and functions should be exported, this is not always the case. In general, all functions used in MSE modules should be either be defined within R packages or passed on the MSE module as an argument.
