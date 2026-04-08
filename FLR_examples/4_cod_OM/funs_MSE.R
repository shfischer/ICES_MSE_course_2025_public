### ------------------------------------------------------------------------ ###
### calculate survey index/indices from stock ####
### ------------------------------------------------------------------------ ###
#' calculate survey index/indices from FLStock
#'
#' This function calculates survey indices from the numbers at age of an 
#' FLStock object
#'
#' @param stk Object of class \linkS4class{FLStock} with stock and fishery data.
#' @param idx Object of class \linkS4class{FLIndices} or \linkS4class{FLIndex}.
#' @param use_q If \code{TRUE} index numbers are calculated by multiplying
#'   numbers at age in the stock with the catchability.
#' @param use_time If \code{TRUE} observed numbers in the survey are corrected
#'   for fishing and natural mortality.
#'
#' @return An object of class \code{FLIndex} or \code{FLIndex} with the survey
#'   index stored in the \code{index} slot.
#'
#' @export

setGeneric("calc_survey", function(stk, idx, use_q = TRUE, use_time = TRUE,
                                   use_wt = FALSE) {
  standardGeneric("calc_survey")
})

### stk = FLStock, idx = FLIndices
#' @rdname calc_survey
setMethod(f = "calc_survey",
          signature = signature(stk = "FLStock", idx = "FLIndices"),
          definition = function(stk, idx, use_q = TRUE, use_time = TRUE,
                                use_wt = FALSE) {
            
            ### apply function to every element of FLIndices
            lapply(X = idx, FUN = calc_survey_ind, stk = stk, use_q = use_q, 
                   use_time = use_time, use_wt = use_wt)
            
          })
### stk = FLStock, idx = FLIndex
#' @rdname calc_survey
setMethod(f = "calc_survey",
          signature = signature(stk = "FLStock", idx = "FLIndex"),
          definition = function(stk, idx, use_q = TRUE, use_time = TRUE,
                                use_wt = FALSE) {
            
            calc_survey_ind(stk = stk, idx = idx, use_q = use_q, 
                            use_time = use_time, use_wt = use_wt)
            
          })



calc_survey_ind <- function(stk, idx, 
                            use_q = TRUE, ### catchability
                            use_time = TRUE, ### timing of survey
                            use_wt = FALSE ### use weights?
) {
  
  ### find ranges for years, ages & iters
  ages <- intersect(dimnames(index(idx))$age, dimnames(stock.n(stk))$age)
  years <- intersect(dimnames(index(idx))$year, dimnames(stock.n(stk))$year)
  iter <- intersect(dimnames(index(idx))$iter, dimnames(stock.n(stk))$iter)
  
  ### timing of survey
  if (isTRUE(use_time)) {
    ### use mean of fishing period
    time <- mean(range(idx)[c("startf", "endf")])
  } else {
    ### otherwise assume beginning of year
    time <- 0
  }
  
  ### extract stock numbers for requested/available dimensions
  index.n <- stock.n(stk)[ac(ages), ac(years),,,, ac(iter)]
  ### get Z = M & F
  Z <- m(stk)[ac(ages), ac(years),,,, ac(iter)] +
    harvest(stk)[ac(ages), ac(years),,,, ac(iter)]
  
  ### estimate stock numbers at time of survey
  index.n <- index.n * exp(-time * Z)
  catch.n(idx)[ac(ages), ac(years),,,, ac(iter)] <- index.n
  
  ### add catchability, if requested
  if (isTRUE(use_q)) {
    index.n <- index.n * index.q(idx)[ac(ages), ac(years),,,, ac(iter)]
  }
  
  ### use biomass (i.e. include weights)?
  if (isTRUE(use_wt)) {
    index.n <- index.n * catch.wt(idx)[ac(ages), ac(years),,,, ac(iter)]
  }
  
  ### insert values into index
  index(idx)[ac(ages), ac(years),,,, ac(iter)] <- index.n
  
  return(idx)
  
}

### ------------------------------------------------------------------------ ###
### SRR - plot models for all iters ####
### ------------------------------------------------------------------------ ###
### a function for plotting the stock-recruit model curves and data points
### for all iterations
### code from:
### https://github.com/shfischer/WKBPLAICE2024_ple.27.7e_MSE/blob/WKBPLAICE2024/OM_analysis.R#L1021-L1136

plot_sr_iter <- function(sr) {
  df_sr_median <- data.frame(year = as.numeric(dimnames(ssb(sr))$year),
                             ssb = c(iterMedians(ssb(sr))), 
                             rec = c(iterMedians(rec(sr)))) %>%
    mutate(type = "median")
  df_sr_iter <- data.frame(year = as.numeric(dimnames(ssb(sr))$year),
                           ssb = c(ssb(sr)), 
                           rec = c(rec(sr)),
                           iter = c(as.numeric(dimnames(sr)$iter))) %>%
    mutate(type = "replicates")
  df_sr <- bind_rows(df_sr_median, df_sr_iter) %>%
    mutate(type = factor(type, levels = c("median", "replicates"),
                         labels = c("median (stock-\nrecruit pairs)", 
                                    "replicates (stock-\nrecruit pairs)")))
  sr_pars_med <- list(a = c(iterMedians(params(sr)$a)),
                      b = c(iterMedians(params(sr)$b)))
  sr_model_bevholt <- function(ssb, a, b) {ifelse(ssb <= b, a * ssb, a* b)}
  ssbs <- seq(from = 0, to = max(ssb(sr), na.rm = TRUE), by = 10)
  sr_df <- lapply(seq(dim(sr)[6]), function(x) {
    data.frame(ssb = ssbs,
               rec = sr_model_bevholt(ssb = ssbs, 
                                      a = c(params(sr)$a[, x]),
                                      b = c(params(sr)$b[, x])),
               iter = x)
  })
  sr_df <- bind_rows(sr_df)
  sr_df <- bind_rows(data.frame(
    ssb = ssbs,
    rec = sr_model_bevholt(ssb = ssbs, 
                           a = c(iterMedians(params(sr)$a)),
                           b = c(iterMedians(params(sr)$b))),
    iter = 0) %>%
                       mutate(type = "median"),
                     sr_df %>%
                       mutate(type = "replicates")) %>%
    mutate(type = factor(type, levels = c("median", "replicates"),
                         labels = c("median (model)", 
                                    "replicates (model)")))
  
  p <- ggplot() +
    ## print points/lines separately so that median is on top
    geom_point(data = df_sr %>%
                 filter(type == "replicates (stock-\nrecruit pairs)"),
               aes(x = ssb, y = rec,
                   colour = type),
               alpha = 0.2, size = 0.3) +
    geom_line(data = sr_df %>% filter(type == "replicates (model)"),
              aes(x = ssb, y = rec, group = iter,
                  colour = type),
              linewidth = 0.1, alpha = 0.4) +
    geom_point(data = df_sr %>% filter(type == "median (stock-\nrecruit pairs)"),
               aes(x = ssb, y = rec,
                   colour = type),
               size = 0.4) +
    geom_line(data = sr_df %>% filter(type == "median (model)"),
              aes(x = ssb, y = rec, group = iter,
                  colour = type),
              linewidth = 0.4, alpha = 1) +
    scale_colour_manual("", 
                        values = c("median (stock-\nrecruit pairs)" = "red", 
                                   "replicates (stock-\nrecruit pairs)" = "black",
                                   "median (model)" = "red", 
                                   "replicates (model)" = "black")) +
    guides(colour = guide_legend(override.aes = list(alpha = 1))) +
    scale_x_continuous("SSB", breaks = scales::pretty_breaks()) +
    scale_y_continuous("Recruitment") +
    coord_cartesian(xlim = c(0, NA), ylim = c(0, NA)) +
    theme_bw(base_size = 8) +
    theme(legend.key.height = unit(0.7, "lines"))

  return(p)
  
}

