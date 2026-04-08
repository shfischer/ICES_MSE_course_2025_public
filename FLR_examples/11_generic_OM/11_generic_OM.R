#' ---
#' title: "Generic operating models"
#' output: github_document
#' editor_options: 
#'   chunk_output_type: console
#' chunk_output_type: console
#' ---
#' 
## ----setup, include=FALSE---------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ## Introduction
#' 
#' This tutorial gives a brief overview of how generic operating models can be created with FLR and the FLR package `FLife`. Parts of the descriptions are copied from Fischer (2022).
#' 
#' *This tutorial will only work for you if you have installed the package `FLife`. This package is not available as a binary package and needs to be installed from source.*
#' 
#' In most MSEs, the OMs are conditioned on stock assessment models, i.e. the OMs are stock-specific. However, this is not possible in all situations, particularly in data-limited cases. The alternative is to create OMs based on life-history considerations. Such OMs can be described as generic.
#' 
#' Please note that such generic simulations make various (potentially arbitrary!) assumptions. Therefore, when used in an MSE, this requires careful considerations of assumptions and uncertainties. Ideally, a wide range of alternative scenarios are included to ensure the outcomes are robust.
#' 
#' This approach was used by the ICES data-limited methods workshop WKLIFE to develop the advice methods for ICES category 3 data-limited stocks (ICES, 2024), i.e. the rfb/rb/chr rules were developed with this approach in FLR.
#' 
#' ## Life-history data
#' 
#' Lets load some life-history parameters used by WKLIFE.
#' 
## ----results = "hide", message = FALSE, warning = FALSE---------------------------
library(FLife) 
library(FLasher)
library(ggplot2)
library(tidyr)
library(dplyr)

### stocks and life-history parameters
stocks_lh <- read.csv("stocks.csv")

#' 
#' We will use a pollack-like stock.
#' 
## ----results = "hide", message = FALSE, warning = FALSE---------------------------
### select pollack
lh <- stocks_lh[12, ]

#' 
#' ## Growth
#' 
#' Growth can be modelled with the von Bertalanffy growth equation (von Bertalanffy, 1938; Beverton, 1954):
#' 
#' $$L_t = L_\infty \left(1 - e^{-k\left(t - t_0 \right)} \right)$$ where $L_t$ is the length $L$ at age $t$, $L_\infty$ the theoretical asymptotic length, $k$ the individual growth rate, and $t_0$ the hypothetical age at length zero.
#' 
## ----dpi = 300--------------------------------------------------------------------
### von Bertalanffy parameters
lh[c("linf", "k", "t0")]
### t0 is NA, let's define it (arbitrarily)
lh$t0 <- -0.1

### plot growth
df_length <- data.frame(age = seq(0, 20, 0.1))
df_length$length <- vonB(df_length$age, params = FLPar(lh))
df_length %>%
  ggplot(aes(x = age, y = length)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  geom_hline(yintercept = lh$linf, colour = "red") +
  labs(x = "Age (years)", y = "Length (cm)") +
  theme_bw()

#' 
#' The lengths can be converted into weights $W_t$ with an allometric length-weight relationship with parameters $a$ and $b$:
#' 
#' $$W_t = a L_t^b$$
#' 
## ----dpi = 300--------------------------------------------------------------------
### length-weight parameters
lh[c("a", "b")]

### plot relationship
data.frame(length = seq(0, lh$linf),
           weight = c(lh$a * seq(0, lh$linf)^lh$b)) %>%
  ggplot(aes(x = length, y = weight)) +
  geom_line() +
  labs(x = "Length (cm)", y = "Weight (g)") +
  theme_bw()

### plot weight at age
df_length$weight <- lh$a* df_length$length^lh$b
df_length %>%
  ggplot(aes(x = age, y = weight)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  labs(x = "Age (years)", y = "Weight (g)") +
  theme_bw()

#' 
#' ## Natural mortality
#' 
#' There are various formulations of how natural mortality $M$ can calculated from life-history paramters. One of them is the formulation of Gislason et al. (2010, Equation 2) defining $M$ at length $L$:
#' 
#' $$\text{ln}(M_L) = 0.55 - 1.61\ \text{ln}(L) + 1.44\ \text{ln}(L_\infty) + \text{ln}\(k)   $$ and can then be converted into $M$ at age with the von Bertalanffy growth equation.
#' 
## ----dpi = 300--------------------------------------------------------------------
### plot M
df_length$M <- exp(0.55 - 1.61*log(df_length$length) + 1.44*log(lh$linf) + log(lh$k))
df_length %>%
  ggplot(aes(x = age, y = M)) +
  geom_line() +
  geom_point(data = . %>% filter(age %in% 0:20)) +
  labs(x = "Age (years)", y = "Natural mortality") +
  theme_bw() +
  coord_cartesian(ylim = c(0, 3))

#' 
#' ## Other parameters
#' 
#' Other parameters can be modelled similary. By default, `FLife` uses a logistic function for maturity, and a double normal function for fisheries selectivity.
#' 
#' By default, recruitment $R$ is modelled with a Beverton-Holt stock recruitment model (Beverton and Holt, 1957):
#' 
#' $$R = \frac{\alpha B}{\beta+B} $$ where $\alpha$ and $\beta$ are the parameters of the recruitment model and $B$ the SSB. This equation can be reformulated in terms of steepness ($h$, the recruitment at 20% of unfished SSB $B_0$):
#' 
#' $$R = \frac{0.8\ R_0\ h\ B}{0.2\ B_0\ (1-h)+(h-0.2)\ B} $$
#' 
#' We can then use (arbitrary) definitions of unfished biomass $B_0$ and steepness $h$ to get a recruitment curve:
#' 
## ----dpi = 300--------------------------------------------------------------------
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

#' 
#' ## FLife
#' 
#' `FLife` then performs a numerical optimisation to find the unfished recruitment $R_0$ that leads to the unfished SSB $B_0$ under no fishing. Furthermore, `FLife` then estimates other equilibrium references points, such as $F_\text{MSY}$ (highest long-term catch) or $F_\text{crash}$ (lowest $F$ under which the stock crashes).
#' 
## ----dpi = 300--------------------------------------------------------------------
### generate missing life-history parameters
lh_pars <- lhPar(lh[c("linf", "k", "t0", "a", "b", "l50", "s", "v")])

### Max age: age at L = 0.95 * linf
max_age <- ceiling(log(0.05)/(-c(lh_pars["k"])) + c(lh_pars["t0"]))
  
### create FLBRP  with reference points
brp <- lhEql(lh_pars, range = c(min = 1, max = max_age, 
                                minfbar = 1, maxfbar = max_age,
                                plusgroup = max_age))

brp

### show reference points
refpts(brp)

### for plotting, remove Fmax
refpts(brp)["fmax", ] <- NA
### plot 
plot(brp)

#' 
#' For metrics such as natural mortality, maturity, fisheries selectivity, etc., the is a default in `lhPar()` and `lhEql()` but this can be changed. It is also possible to provide any custom function or values.
#' 
## ----dpi = 300--------------------------------------------------------------------
### plot some more metrics

### maturity
as.data.frame(mat(brp)) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  labs(x = "Age (years)", y = "Maturity (proportion)") +
  xlim(c(0, NA)) +
  theme_bw()

### fisheries selectivity
as.data.frame(landings.sel(brp)) %>%
  ggplot(aes(x = age, y = data)) +
  geom_line() +
  labs(x = "Age (years)", y = "Fisheries selectivity") +
  xlim(c(0, NA)) +
  theme_bw()

#' 
#' From the `FLBRP` object we can extract a stock object (`FLStock`) and the recruitment model (`FLSR`).
#' 
## ----dpi = 300--------------------------------------------------------------------
### get stock
stk <- as(brp, "FLStock")

plot(stk)
### year 1 is an unfished stock

### get stock-recruitment model
sr <- FLSR(params = params(brp),
           model = model(brp))
model(sr)
params(sr)

#' 
#' ## Fishing history
#' 
#' We can now use these objects to generate any fishing history we want. For example, we can create a "one-way" trip, where fishing mortality is increased over time.
#' 
## ----dpi = 300--------------------------------------------------------------------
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
ctrl <- fwdControl(data.frame(year = 2:101, quant = "f", value = fs))
stk_hist <- fwd(stk, control = ctrl, sr = sr)
plot(stk_hist)

#' 
#' In practice, we should consider some uncertainty in the OM, e.g. for the stock-recruitment model.
#' 
## ----dpi = 300--------------------------------------------------------------------
### create 100 iterations
its <- 100
stk100 <- propagate(stk, its)
sr100 <- sr

### create recruitment residuals
### use log-normal distribution with sd = 0.6 and correct for bias
set.seed(1)
residuals(sr100) <- rlnoise(n = its, 
                         len = rec(stk100) %=% (0 - (0.6^2)/2), ### mean
                         sd = 0.6, 
                         b = 0 ### no autocorrelation
                         )
### plot residuals
plot(residuals(sr100)) + ylim(c(0, NA))
as.data.frame(residuals(sr100)) %>%
  ggplot(aes(x = data)) +
  geom_histogram(bins = 100, alpha = 0.5, linewidth = 0.4, colour = "black") +
  geom_vline(xintercept = 1, colour = "red") +
  geom_vline(xintercept = exp(0 - (0.6^2)/2), colour = "blue") + ### mean
  labs(x = "Recruitment residuals (multiplicative)")


### create fishing history
stk_hist100 <- fwd(stk100, control = ctrl, 
                   sr = sr100, residuals = residuals(sr100))
plot(stk_hist100, iter = 1:5)

#' 
#' This stock could then be used in a generic MSE.
#' 
#' ## References
#' 
#' -   Beverton, R. J. H. (1954). Notes on the Use of Theoretical Models in the Study of the Dynamics of Exploited Fish Populations. From lectures by R. J. H. Beverton. U.S. Fishery Laboratory.
#' 
#' -   Beverton, R. J. H. & Holt, S. J. (1957). On the Dynamics of Exploited Fish Populations. HMSO for Ministry of Agriculture, Fisheries and Food.
#' 
#' -   Fischer, S. H. 2022. Developing empirical management procedures to meet management objectives for data-limited fisheries. PhD Thesis. Imperial College London. <https://doi.org/10.25560/101851>
#' 
#' -   Gislason, H., Daan, N., Rice, J. C. & Pope, J. G. (2010). Size, growth, temperature and the natural mortality of marine fish. Fish and Fisheries, 11 (2), 149–158. <https://doi.org/10.1111/j.1467-2979.2009.00350.x>
#' 
#' -   ICES. 2024. ICES Guidelines - Advice rules for stocks in category 2 and 3. Version 2. ICES Guidelines and Policies - Advice Technical Guidelines. 30 pp. <https://doi.org/10.17895/ices.pub.26056306>
#' 
#' -   von Bertalanffy, L. (1938). A quantitative theory of organic growth (Inquries on growth Laws. II). Human Biology, 10 (2), 181–213. <https://www.jstor.org/stable/41447359>
