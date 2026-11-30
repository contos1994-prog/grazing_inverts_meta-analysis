# Does the effect of grazer exclusion differ among invertebrate body-size classes
# (microfauna, mesofauna, macrofauna)?
# Run from the repo root:  Rscript R/06_body_size.R
#
# Same effect size and multilevel model as R/01 and R/03 (location / study /
# effect size, t-tests with containment df, CR2 robust results alongside).
# Each response type is analysed separately; size classes with < 3 studies are
# dropped from a model (keep_levels).
#
# Body size is assigned from the taxon (classify_body_size in R/00_functions.R;
# Swift et al. 1979 body-width classes), so nematodes are microfauna, mites,
# springtails and enchytraeids mesofauna, and insects, spiders, earthworms and
# molluscs macrofauna. The unlabelled size column in the data is used only when
# no taxon is recorded. Rows spanning size classes ("Macro and mesoinvertebrates",
# "Mesofauna and macrofauna", arthropod totals from Tullgren/Winkler extraction)
# are excluded. The row-by-row assignment is written to body_size_classification.csv.
#
# Body size is largely confounded with stratum (all micro- and mesofauna live in
# soil or litter), so two checks are run alongside the main model:
#   1. soil & litter only: size classes compared within Ground & litter-dwelling
#      and Below-ground rows, and with stratum as a covariate
#   2. original coding: the size column as entered (Mesofauna + mesoinvertebrates
#      merged), to show whether the reclassification changes the conclusions

source("R/00_functions.R")
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

es <- load_inverts() |> compute_lnrr() |> classify_body_size()

# row-by-row record of the assignment
es |> transmute(excel_row, Study_ID, Response_group, Order, Common_name, Taxon_group, Stratum,
                Size_class_original = Size_class_orig, Body_size, Body_size_rule, Body_size_changed) |>
  arrange(excel_row) |>
  write.csv("output/tables/body_size_classification.csv", row.names = FALSE)
message(sprintf("Body size: %d rows reassigned from the original column; %d mixed; %d unclassified",
                sum(es$Body_size_changed), sum(es$Body_size %in% "Mixed"), sum(is.na(es$Body_size))))

es_b <- es |> filter(Body_size %in% BODY_SIZE_LV) |>
  mutate(Body_size = factor(Body_size, BODY_SIZE_LV))

all_est <- list(); tests <- list()

try_fit <- function(d, mods, what) {
  tryCatch(fit_mlma(d, mods), error = function(e) { message("  ", what, " failed: ", conditionMessage(e)); NULL })
}

record_test <- function(m, mr, analysis, response, what, r2 = NA) {
  tests[[length(tests) + 1]] <<- data.frame(
    analysis = analysis, response = response, test = what,
    F = round(m$QM, 3), df1 = m$QMdf[1], df2 = m$QMdf[2], p = signif(m$QMp, 3),
    robust_F = if (is.na(mr$QMp)) NA else round(mr$QM, 3), robust_p = signif(mr$QMp, 3),
    R2_het_pct = r2, R2_marginal_pct = r2_marginal(m))
}

# cell-means model for level estimates + intercept model for the omnibus test;
# `covar` (optional) is added to the test model only
run_size <- function(d, var, analysis, response, covar = NULL) {
  d <- keep_levels(d, var)
  if (nlevels(d[[var]]) < 2) { message("  skipped ", analysis, " (fewer than 2 levels)"); return(invisible()) }
  m <- try_fit(d, as.formula(paste("~", var, "- 1")), analysis)
  if (is.null(m)) return(invisible())
  all_est[[length(all_est) + 1]] <<- tidy_fit(m, robustify(m, d), d, analysis, response, var)
  m2 <- try_fit(d, as.formula(paste("~", var)), analysis)
  if (!is.null(m2)) record_test(m2, robustify(m2, d), analysis, response,
                                paste("difference among", var, "levels"), het_explained(m2, d))
  # pairwise contrasts against macrofauna (the reference with most data)
  if (!is.null(m2) && "Macrofauna" %in% levels(d[[var]])) {
    d$ref <- relevel(d[[var]], "Macrofauna")
    m3 <- try_fit(d, ~ ref, analysis)
    if (!is.null(m3)) {
      t3 <- tidy_fit(m3, robustify(m3, d), d, analysis, response)[-1, ]
      t3$term <- paste(sub("^ref", "", t3$term), "- Macrofauna")
      t3$k <- NA; t3$n_studies <- NA; t3$n_locations <- NA
      all_est[[length(all_est) + 1]] <<- t3
    }
  }
  if (!is.null(covar)) {
    d2 <- d |> filter(!is.na(.data[[covar]])) |> mutate(across(all_of(covar), droplevels))
    if (nlevels(d2[[covar]]) > 1) {
      m4 <- try_fit(d2, as.formula(paste("~", covar, "+", var)), analysis)
      b <- if (is.null(m4)) integer(0) else grep(paste0("^", var), rownames(m4$b))
      # if size and stratum are fully confounded the size terms are dropped as redundant
      if (length(b) == 0) message("  ", analysis, ": ", var, " not estimable once ", covar, " is controlled for")
      if (length(b) > 0) {
        a <- anova(m4, btt = b); ar <- anova(robustify(m4, d2), btt = b)
        tests[[length(tests) + 1]] <<- data.frame(
          analysis = analysis, response = response, test = paste(var, "controlling for", covar),
          F = round(a$QM, 3), df1 = a$QMdf[1], df2 = a$QMdf[2], p = signif(a$QMp, 3),
          robust_F = if (is.na(ar$QMp)) NA else round(ar$QM, 3), robust_p = signif(ar$QMp, 3),
          R2_het_pct = NA, R2_marginal_pct = NA)
      }
    }
  }
}

for (rg in RESP_GROUPS) {
  message("== ", rg)
  d <- es_b |> filter(Response_group == rg)
  run_size(d, "Body_size", "Body size", rg)

  # check 1: soil and litter fauna only (removes the above-ground macrofauna)
  ds <- d |> filter(Stratum %in% c("Ground & litter-dwelling", "Below-ground"))
  run_size(ds, "Body_size", "Body size (soil & litter only)", rg, covar = "Stratum")

  # check 2: the size column as entered
  do <- es |> filter(Response_group == rg, Size_class_orig_std %in% BODY_SIZE_LV) |>
    mutate(Body_size = factor(Size_class_orig_std, BODY_SIZE_LV))
  run_size(do, "Body_size", "Body size (original coding)", rg)
}

write.csv(bind_rows(all_est), "output/tables/body_size_estimates.csv", row.names = FALSE)
write.csv(bind_rows(tests), "output/tables/body_size_tests.csv", row.names = FALSE)

# sample sizes by size class x stratum x response (shows the confounding)
es |> mutate(Body_size = coalesce(Body_size, "Unclassified")) |>
  group_by(Response_group, Body_size, Stratum) |>
  summarise(k = n(), n_studies = n_distinct(Study_ID), .groups = "drop") |>
  arrange(Response_group, Body_size, Stratum) |>
  write.csv("output/tables/body_size_sample_sizes.csv", row.names = FALSE)

message("\nDone. Body-size tables in output/tables (body_size_*.csv); figure drawn by R/05_figures.R.")
