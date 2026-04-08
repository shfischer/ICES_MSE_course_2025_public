Use a data-limited harvest rate MP - exercises
================

The chr simulations runs very quickly. This allows to run many
simulations and makes optimising control parameters easier.

1.  Summarise the catch of the simulation (median over all replicates
    and years).

2.  Optimise (maximise) the catch by tuning the multiplier `m` of the
    chr rule (`input$ctrl$phcr@args$m`). Try to change the tuning
    parameter manually (see tutorial
    [9_HCR_tuning](../9_HCR_tuning/9_HCR_tuning.md)) or use one of R’s
    optimisers (e.g. `optimise()`).
