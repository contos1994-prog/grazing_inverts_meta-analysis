# Grazer exclusion and invertebrates: meta-analysis

Effects of excluding grazers on invertebrate abundance, richness and diversity,
and whether these depend on stratum, grazer size and body mass, grazer origin (native vs
domestic), time since exclusion, invertebrate trophic level, invertebrate body size, biome and aridity. Also tests whether
invertebrate responses track plant above-ground biomass responses in studies
that measured both.

## Files

| File | What it is |
|---|---|
| `MetaAnalysis_data.xlsx` | Original data (unchanged) |
| `MetaAnalysis_data_v2.xlsx` | Cleaned data used by the analysis. Yellow cells = edited, blue columns = derived; every edit is listed in the `Cleaning_log` sheet |
| `scripts/01_extract_biomes.R` | Assigns a RESOLVE Ecoregions 2017 biome to each study site -> `data/study_biomes.csv` |
| `data/study_biomes.csv` | Biome and ecoregion per study site, with coordinate source and match notes |
| `scripts/00_make_v2.py` | Builds v2 from the original (`python3 scripts/00_make_v2.py`, needs `openpyxl`) |
| `R/00_functions.R` | Shared helpers: effect sizes, covariance matrix, model fitting, plots |
| `R/01_invertebrate_models.R` | Overall effect + all moderator analyses + sensitivity checks |
| `R/02_plant_biomass_link.R` | Invertebrate lnRR vs plant above-ground biomass lnRR: study-level Pearson correlation + multilevel meta-regression (overall, abundance, richness) |
| `R/03_trophic_level.R` | Effect by invertebrate trophic level |
| `R/04_biome.R` | Effect by biome |
| `R/06_time_by_stratum.R` | Time since exclusion x stratum interaction: omnibus test, slope per stratum, pairwise slope contrasts |
| `R/07_body_size.R` | Effect by invertebrate body size (micro- / meso- / macrofauna), with soil-only and original-coding checks |
| `R/08_aridity.R` | Effect vs Global Aridity Index v3.1 (meta-regression) |
| `R/09_study_summary.R` | Descriptive summary of the studies: continents and grazer origin, time since exclusion at sampling, strata, taxonomic groups and orders -> `study_summary_*.csv` |
| `R/05_figures.R` | All publication figures (600 dpi PNG, 183 mm wide) from the model tables |
| `docs/Methods_Results.docx` | Draft Methods and Results with tables and figures (`docs/build_methods_results.js` builds it) |
| `output/tables/` | CSV outputs (effect sizes, estimates, moderator tests, heterogeneity) |
| `output/figures/` | Fig1 site map; Fig2 overall + grazer origin; Fig3 heterogeneity (variance partition, prediction intervals, % explained by moderators); Fig4 grazer size (size class + body mass of heaviest grazer); Fig5 stratum + time since exclusion; Fig6 trophic level; Fig7 plant biomass link; FigS1 abundance vs time since exclusion by stratum; FigS2 body size (all strata, and soil & litter only); FigS3 funnel plots; FigS4 biome; FigS5 aridity |

Run from the repo root:

```sh
Rscript R/01_invertebrate_models.R   # ~10 min (leave-one-study-out refits)
Rscript R/02_plant_biomass_link.R    # ~10 s
Rscript R/03_trophic_level.R         # ~30 s
Rscript R/04_biome.R
Rscript R/06_time_by_stratum.R       # ~10 s; run before R/05
Rscript R/07_body_size.R             # ~1 min; run before R/05
Rscript R/08_aridity.R               # run before R/05
Rscript R/09_study_summary.R         # descriptive tables for Results 3.1
Rscript R/05_figures.R               # needs patchwork, sf, maps, ragg
```

`data/study_biomes.csv` only needs regenerating if site coordinates change:
`Rscript scripts/01_extract_biomes.R` (downloads the ~150 MB RESOLVE shapefile; needs `sf`).

R packages: `metafor`, `clubSandwich`, `readxl`, `dplyr`, `tidyr`, `ggplot2`.

If you edit `MetaAnalysis_data_v2.xlsx` directly (e.g. back-filling missing n),
just re-run the R scripts. Only re-run `00_make_v2.py` if you change the
original file; it overwrites v2.

## Methods

**Effect size.** lnRR = ln(mean exclosure / mean grazed) (`escalc(measure = "ROM")`).
Positive values mean the metric is higher where grazers were excluded. SEs are
converted to SDs with SD = SE * sqrt(n). `% change = 100 * (exp(lnRR) - 1)`.

**Model.** Multilevel random-effects model, `rma.mv` with random effects
`~ 1 | Location_ID / Study_ID / es_id`, so studies at the same location
(within 100 km) and effect sizes within a study are not treated as independent.
When several comparisons in a study share the same exclosure (or grazed)
group, their sampling covariance is included in V. Tests use t-distributions
with containment df; cluster-robust (CR2, clustered by location) CIs and
p-values are reported alongside as a check.

**Responses** are analysed separately: Abundance (abundance + density),
Richness, Diversity (Shannon and other diversity indices).

**Heterogeneity.** Cochran's *Q* tests whether effect sizes vary more than sampling
error allows; multilevel *I*^2 gives the share of total variance that is real and
splits it among locations, studies and effect sizes within studies (location and study
are poorly separated because most locations hold one study, so they are summed).
95% prediction intervals and the expected share of sites with a negative effect are in
`heterogeneity_overall.csv`. For every moderator, `R2_het_pct` in the test tables is the
% of heterogeneity explained (1 - sum(sigma2 with moderator) / sum(sigma2 without),
same data, truncated at 0); `R2_marginal_pct` is the marginal R2 (fixed-effect variance
as a share of fixed + random variance).

**Moderators** (each fitted separately within each response):

| Hypothesis | Coding |
|---|---|
| Stratum | Above-ground / Ground & litter-dwelling (soil/litter, ground-dwelling and the 3 mixed rows) / Below-ground |
| Grazer size | Largest size class excluded (Small < Medium < Large < Mega); categorical + linear trend. "NR" rows excluded |
| Grazer body mass | log10 body mass (kg) of the heaviest grazer excluded (`Max_Body_Mass_kg` column; HerbiTraits species means, approximate values for pika, prairie dog, rabbit, jackrabbit); continuous meta-regression. Rows with no named species excluded. Outputs: `Grazer body mass (log10 kg)` rows in `model_estimates.csv` / `moderator_tests.csv`, fitted line in `grazer_mass_fit.csv` |
| Origin | Native vs Domestic, tested first; not significant for any response, so other moderators pool across origins. Mixed assemblages and invasive grazers excluded from this test |
| Time since exclusion | ln(years + 1), where years = last sampling year - exclusion year, or the stated duration. Ranges use the midpoint; open-ended values (">40 years") use the bound. Every sampling year is kept as its own effect size |

| Trophic level (`R/03`) | Cleaned `Trophic_Level` labels used as they are (no merging into broader guilds). Rows with a blank, "Total" or "Herbivore/detritivore" trophic level are excluded |
| Body size (`R/07`) | Assigned from the taxon using the body-width classes of Swift, Heal & Anderson (1979): Microfauna = nematodes; Mesofauna = mites (Acari, Sarcoptiformes, Mesostigmata), springtails (Collembola, Entomobryomorpha, Poduromorpha) and enchytraeids; Macrofauna = all other named taxa (insects, spiders, earthworms, molluscs, woodlice). The unlabelled size column after `Trophic_Level` is used only when no taxon is recorded (38 rows where it conflicts with the taxon were reassigned, e.g. #1511 springtails/mites and #1154 nematodes coded "Macroinvertebrates", #1662 enchytraeids coded "Microinvertebrates"). Rows spanning size classes ("Macro and mesoinvertebrates" #2026_2, "Mesofauna and macrofauna" #1609, #1180 arthropod totals from Tullgren/Winkler extraction) are excluded. Row-by-row assignment in `body_size_classification.csv`. Because micro- and mesofauna occur only in soil and litter, the model is re-run on soil & litter rows only (with a stratum-adjusted test), and with the size column as entered. Outputs: `body_size_estimates.csv` (level estimates and contrasts with macrofauna), `body_size_tests.csv`, `body_size_sample_sizes.csv` |
| Biome (`R/04`) | RESOLVE Ecoregions 2017 biome (Dinerstein et al. 2017; the layer served on ArcGIS Online as "Biomes") at each site, by point-in-polygon; sites just off a polygon edge take the nearest ecoregion within 25 km. 13 studies without coordinates were placed from their site description (`coord_source = manual`; #1609 and #1825 are ambiguous). RESOLVE biomes describe potential natural vegetation, so many grazed grasslands fall in forest biomes |

Levels with fewer than 3 studies are dropped from that moderator's model.
The omnibus F-test for "do levels differ?" is in `moderator_tests.csv`.
Trophic-level outputs are in `trophic_estimates.csv` and `trophic_tests.csv`. The CR2 robust omnibus test cannot be computed when
a model has many levels relative to the number of locations; it is reported as NA.

**Sensitivity / bias.** Design (exclosure vs natural grazed-vs-ungrazed);
removing rows with a zero mean; multilevel Egger test (SE as a moderator);
leave-one-study-out range of the overall estimate; funnel plots.

## Data cleaning (v2)

See the `Cleaning_log` sheet for the full list. In summary:

- Drag-fill (auto-increment) errors reset to the first row of the block:
  #1013 (exclusion year, sampling date), #2260 (sampling date), #1589 (exclusion
  year, sampling date), #1289 and #2492 (Author_Year).
- #1796 exclusion year was stored as an Excel date serial (shown as 1905) -> 1999.
- Zero means (#1624, #2025_3): a constant c = half the smallest non-zero mean in
  the study is added to both group means; the zero SE is set to c.
- Zero SE with a non-zero mean (#1508, #1125): imputed from the study's mean
  coefficient of variation (a tiny constant SE would give these rows enormous weight).
- #3610 control SE was a broken formula (`=AG491-AG490`, pointing at another
  study) -> blanked; the row drops until re-extracted.
- Whitespace in Study_ID / Author_Year stripped; a number stored as text converted.
- #2025_1 partial exclosures (livestock + rabbits, rows 521 and 523) were coded Native (wild);
  recoded to "Domestic and invasive" (Mixed), so they leave the native vs domestic test.
- **Order** standardised (81 cells): misspellings (Aranaea, Hymenpotera, Homeptera) and
  "Spider" corrected; Homoptera merged into Hemiptera; families entered as orders moved to
  their order (Formicidae -> Hymenoptera, Lumbricidae -> Crassiclitellata, Enchytraeidae ->
  Enchytraeida, Oribatida -> Sarcoptiformes), with the family written into a blank Family
  cell (18 cells); earthworms and *Helminthoglypta* moved from class to order; blank Orders
  filled where the common name identifies the taxon (spiders, ground beetles, plant hoppers,
  nematodes, mites, enchytraeids, molluscs). Higher ranks are kept where the order is unknown
  (Acari, Collembola, Gastropoda, Nematoda).
- **Trophic_Level** standardised (248 cells) to singular labels: Herbivore (incl. phytophagous,
  plant feeders), Predator (incl. carnivore, zoophagous, predatory), Detritivore (incl.
  decomposers), Bacterivore, Fungivore, Algivore (nematode feeding groups), Omnivore,
  Parasitoid, Pollinator, Scavenger, Herbivore/detritivore, Total. Blank trophic level set
  to Predator for spiders.
- Order is used only by `classify_body_size()` (`R/07_body_size.R`). Trophic_Level is used only by `R/03_trophic_level.R`.
  Remaining taxonomic queries (e.g. #1097 "Total" rows, mismatched common names) are flagged
  at the bottom of `Cleaning_log`.

**Rows currently dropped:** missing n (#2260 x6, #2115 x1), missing SE
(#3610 x1), no response type (#1022 nematodes x5, one "Functional richness" row).
