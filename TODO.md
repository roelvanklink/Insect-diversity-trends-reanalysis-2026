# TODO

## Plan the re-run of the reanalysis models (major task)

Write a plan before re-running anything. The plan should cover:

- [ ] **Which models:** list every model script and output in `R code/` that needs a refit: all biodiversity metrics v3, Population Models V2, Continental breakdown, all sensitivity models.
- [ ] **Tweedie p:** set `initial = 0` in every script (internal logit scale; this is the true p = 1.5). The old value `1.5` gave p = 1.82.
- [ ] **Tweedie phi prior:** use `phi = list(prior = "normal", param = c(0, 0.01))` instead of the default loggamma(100, 100).
- [ ] **Slope conventions:** random slopes on centred `cYear` (never `iYear`), offset `log(E)`, slope prior U = 3·sd(link-scale response) / median series length.
- [ ] **Credible intervals for population and dataset slopes:** fit with `config = TRUE` and use joint posterior draws via `R code/population slope draws.R`. Don't add marginal quantiles together. Save `<metric>popSlopeDraws.rds` and `<metric>popSlopes.rds`.
- [ ] **RtM correction with uncertainty:** apply it in the graph script via `pop_slopes_rtm()`, and state in the methods that it is conservative (it treats the censored and uncensored models as independent).
- [ ] **Order and compute:** decide which models to run first, estimate runtimes and RAM (the population-level AR1 needed more than 1 TB), and decide which run on the cluster and which locally.
- [ ] **Checks:** compare new and old outputs (`compare old and new outputs.R`), and update the graph scripts and tables.
- [ ] **Commit:** nothing from 2026-12-03 is committed yet, including the modified Population Models V2.

## Done

- 2026-12-04: graph script bugs fixed in `2026 reanalysis graphs main text and part of Extended Data.R`. `pop0Marg$xc` now uses `corr1CG0` (was `corr1CG1`). `pop1–5SlopeSD` no longer gets the RtM correction added to an SD.
