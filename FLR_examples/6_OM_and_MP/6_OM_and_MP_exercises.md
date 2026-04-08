One year in an MSE: OM & MP - exercises
================

1.  Go through [`6_OM_and_MP.md`](6_OM_and_MP.md) and run the code.

2.  Replace the ICES MSY rule with the chr rule

Tutorial 6 used the ICES MSY rule as the MP. This is a model-based MP
and applicable to ICES category 1 data-rich stocks.

For ICES category 3 data-limited stocks, ICES uses empirical
(model-free) harvest control rules. One of these is the chr rule. The
chr rule is a harvest rate-based HCR and uses the relative harvest rate
(catch divided by a biomass index). It is defined as:

$$A_{y+1} = I \times HR \times b$$

where $A_{y+1}$ is the new catch advice, $I$ the most recent biomass
index value, $HR$ the harvest rate target, and $b$ a biomass safeguard.
The biomass safeguard reduces the catch advice when the biomass index
falls below a trigger value $I_\text{trigger}$:

$$b = \text{min}\left(1, I/I_\text{trigger} \right)$$

To implement the chr rule, use the code from tutorial 6 and change it
where needed (change/remove/add). Here are some hints for the different
parts:

*Observations*

Use the Q1 survey (`IBTS_Q1_gam`) to derive the biomass index.

So far, the two indices are numbers at age. However, the index objects
also contains the weights at age in the `catch.wt` slot. A biomass index
can be created my multiplying the numbers at age with the weights at age
(`index(some_index) * catch.wt(some_index)`) and summing up the values
over all ages (`quantSums()`).

*Estimator*

The chr rule is an empirical harvest control rule and does not need a
stock assessment, i.e. SAM can be removed.

*HCR parameters*

For $I_\text{trigger}$, use the lowest observed (i.e. `idx0`) biomass
index value and multiply it with 1.4.

For the target harvest rate, calculate the historical harvest rates
(observed catch, i.e. from `stk0` and divide it by the observed biomass
index values). Then, use the last harvest rate value as a target.

*HCR*

The chr rule has the same hockey-stick shape as the ICES MSY rule, but
uses the biomass index directly and the output is a catch value.

The chr rule includes a stability clause, which restricts changes in the
catch advice to +20% and -30%, relative to the previous catch advice.
However, it is only applied if the biomass index is at or above the
trigger value.

*Background reading (optional)*

For more details on the chr rule, see

> ICES. 2024. ICES Guidelines - Advice rules for stocks in category 2
> and 3. Version 2. ICES Guidelines and Policies - Advice Technical
> Guidelines. 30 pp. <https://doi.org/10.17895/ices.pub.26056306>

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2022. Exploring a relative harvest rate strategy for moderately
> data-limited fisheries management. *ICES Journal of Marine Science*,
> 79: 1730–1741. <https://doi.org/10.1093/icesjms/fsac103>.

> Fischer, S. H., De Oliveira, J. A. A., Mumford, J. D., and Kell, L. T.
> 2023. Risk equivalence in data‐limited and data‐rich fisheries
> management: An example based on the ICES advice framework. *Fish and
> Fisheries*, 24: 231–247. <https://doi.org/10.1111/faf.12722>.
