# Does the effect of grazer exclusion change along an aridity gradient?
# Run from the repo root:  Rscript R/08_aridity.R
#
# Aridity = Global Aridity Index v3.1 (Zomer, Xu & Trabucco 2022) sampled at each
# study site by scripts/02_extract_aridity.R into data/study_aridity.csv - the
# same raster and extraction as the soil_transplants meta-analysis.
# AI = annual precipitation / reference evapotranspiration: it INCREASES as sites
# get WETTER, so a positive slope means a larger exclusion effect at wetter sites
# and a negative slope a larger effect at drier sites.
#
# Same multilevel model as R/01 (location / study / effect size, shared-control
# covariance, t-tests with containment df, CR2 robust results alongside), with the
# raw aridity index as a linear moderator, fitted separately for each response.
# Rows without an aridity value (no or wrong coordinates) are dropped from these
# models only. Aridity is a site-level value, so the number of distinct aridity
# values (sites), not k, is the effective sample size along the gradient.

source("R/00_functions.R")
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

es <- load_inverts() |> compute_lnrr() |> add_aridity()
message(sprintf("Aridity assigned to %d of %d effect sizes", sum(!is.na(es$aridity_index)), nrow(es)))

est <- list(); tests <- list(); fits <- list(); sizes <- list()
for (rg in RESP_GROUPS) {
  message("== ", rg)
  d <- es |> filter(Response_group == rg, !is.na(aridity_index))

  sizes[[rg]] <- data.frame(response = rg, k = nrow(d), n_studies = n_distinct(d$Study_ID),
    n_locations = n_distinct(d$Location_ID), n_aridity_values = n_distinct(d$aridity_index),
    k_dropped_no_aridity = sum(es$Response_group == rg & is.na(es$aridity_index), na.rm = TRUE),
    aridity_min = min(d$aridity_index), aridity_median = median(d$aridity_index),
    aridity_max = max(d$aridity_index),
    studies_arid_semiarid = n_distinct(d$Study_ID[d$aridity_index < 0.5]),
    studies_dry_subhumid = n_distinct(d$Study_ID[d$aridity_index >= 0.5 & d$aridity_index < 0.65]),
    studies_humid = n_distinct(d$Study_ID[d$aridity_index >= 0.65]))

  m <- fit_mlma(d, ~ aridity_index); mr <- robustify(m, d)
  est[[rg]] <- tidy_fit(m, mr, d, "Aridity index", rg)
  tests[[rg]] <- data.frame(analysis = "Aridity index", response = rg, test = "slope",
    F = round(m$QM, 3), df1 = m$QMdf[1], df2 = m$QMdf[2], p = signif(m$QMp, 3),
    robust_F = round(mr$QM, 3), robust_p = signif(mr$QMp, 3),
    R2_het_pct = het_explained(m, d), R2_marginal_pct = r2_marginal(m))

  # fitted line + 95% CI over the observed range, for the figure (R/05_figures.R)
  xs <- seq(min(d$aridity_index), max(d$aridity_index), length.out = 100)
  p <- predict(m, newmods = xs)
  fits[[rg]] <- data.frame(response = rg, aridity_index = xs, pred = p$pred, ci_lb = p$ci.lb, ci_ub = p$ci.ub)
}

write.csv(bind_rows(sizes), "output/tables/aridity_sample_sizes.csv", row.names = FALSE)
write.csv(bind_rows(est), "output/tables/aridity_estimates.csv", row.names = FALSE)
write.csv(bind_rows(tests), "output/tables/aridity_tests.csv", row.names = FALSE)
write.csv(bind_rows(fits), "output/tables/aridity_fit.csv", row.names = FALSE)

print(bind_rows(sizes), row.names = FALSE)
print(bind_rows(est) |> select(response, term, estimate, ci_lb, ci_ub, p, robust_p, k, n_studies), row.names = FALSE)
print(bind_rows(tests), row.names = FALSE)
message("\nDone. Aridity tables in output/tables (aridity_*.csv); figure drawn by R/05_figures.R.")
