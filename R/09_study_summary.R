# Descriptive summary of the studies in the meta-analysis (Results section 1).
# Run from the repo root:  Rscript R/09_study_summary.R
#
# Uses the same rows as the models (load_inverts() |> compute_lnrr()), so every
# count refers to the analysed dataset. Writes:
#   study_summary_continent.csv  studies per continent (n, %) split by grazer origin
#   study_summary_origin.csv     studies and effect sizes by grazer origin
#   study_summary_time.csv       time since exclusion at sampling (per effect size and per study)
#   study_summary_stratum.csv    studies and effect sizes per stratum (all responses and by response)
#   study_summary_taxa.csv       studies and effect sizes per broad taxonomic group
#   study_summary_orders.csv     studies and effect sizes per order (insects and arachnids named to order)

source("R/00_functions.R")
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

es <- load_inverts() |> compute_lnrr() |> classify_taxon_group() |>
  mutate(Continent = CONTINENT_OF(Country),
         origin2 = dplyr::recode(Herbivore_origin, Domestic = "Non-native", Invasive = "Non-native"))
if (anyNA(es$Continent)) stop("No continent for: ", paste(unique(es$Country[is.na(es$Continent)]), collapse = ", "))
N_STUDIES <- n_distinct(es$Study_ID)
pct1 <- function(x, tot = N_STUDIES) round(100 * x / tot, 1)

message(sprintf("%d effect sizes, %d studies, %d locations, %d countries",
                nrow(es), N_STUDIES, n_distinct(es$Location_ID), n_distinct(es$Country)))

# ---- grazer origin per study, continents
study_origin <- es |> group_by(Study_ID, Continent) |>
  summarise(origin = combine_origin(origin2), .groups = "drop")
cont <- study_origin |> group_by(Continent) |>
  summarise(n_studies = n(), Native = sum(origin == "Native"), Non_native = sum(origin == "Non-native"),
            Mixed = sum(origin == "Mixed"), .groups = "drop") |>
  mutate(pct_studies = pct1(n_studies), .after = n_studies) |>
  left_join(es |> group_by(Continent) |> summarise(k = n(), n_locations = n_distinct(Location_ID),
                                                   n_countries = n_distinct(Country)), by = "Continent") |>
  arrange(desc(n_studies))
write.csv(cont, "output/tables/study_summary_continent.csv", row.names = FALSE)

origin <- bind_rows(
  study_origin |> count(level = origin, name = "n_studies") |>
    mutate(grouping = "Study (Native / Non-native / Mixed)", pct_studies = pct1(n_studies)),
  es |> group_by(level = Herbivore_origin) |>
    summarise(n_studies = n_distinct(Study_ID), k = n(), .groups = "drop") |>
    mutate(grouping = "Effect size (as coded)", pct_studies = pct1(n_studies)))
write.csv(origin |> relocate(grouping), "output/tables/study_summary_origin.csv", row.names = FALSE)

# ---- time since exclusion at sampling
yr <- es |> filter(!is.na(Years_since_exclusion))
per_study <- yr |> group_by(Study_ID) |>
  summarise(max_years = max(Years_since_exclusion), min_years = min(Years_since_exclusion),
            n_times = n_distinct(Years_since_exclusion), .groups = "drop")
summ <- function(x) c(n = length(x), min = min(x), q25 = unname(quantile(x, 0.25)), median = median(x),
                      mean = round(mean(x), 1), q75 = unname(quantile(x, 0.75)), max = max(x))
time_tab <- bind_rows(
  data.frame(basis = "Effect sizes (all responses)", t(summ(yr$Years_since_exclusion))),
  bind_rows(lapply(RESP_GROUPS, function(r)
    data.frame(basis = paste("Effect sizes:", r), t(summ(yr$Years_since_exclusion[yr$Response_group == r]))))),
  data.frame(basis = "Studies: longest exclusion sampled", t(summ(per_study$max_years))),
  data.frame(basis = "Studies: shortest exclusion sampled", t(summ(per_study$min_years))))
time_tab$studies_with_time <- c(n_distinct(yr$Study_ID),
                                sapply(RESP_GROUPS, function(r) n_distinct(yr$Study_ID[yr$Response_group == r])),
                                nrow(per_study), nrow(per_study))
time_tab$studies_le5y <- NA; time_tab$studies_ge10y <- NA; time_tab$studies_multi_time <- NA
i <- time_tab$basis == "Studies: longest exclusion sampled"
time_tab$studies_le5y[i] <- sum(per_study$max_years <= 5)
time_tab$studies_ge10y[i] <- sum(per_study$max_years >= 10)
time_tab$studies_multi_time[i] <- sum(per_study$n_times > 1)
write.csv(time_tab, "output/tables/study_summary_time.csv", row.names = FALSE)

# ---- stratum
strat <- bind_rows(
  es |> filter(!is.na(Stratum)) |> group_by(Stratum) |>
    summarise(response = "All", n_studies = n_distinct(Study_ID), k = n(), .groups = "drop"),
  es |> filter(!is.na(Stratum)) |> group_by(response = Response_group, Stratum) |>
    summarise(n_studies = n_distinct(Study_ID), k = n(), .groups = "drop")) |>
  mutate(pct_studies = pct1(n_studies), pct_k = round(100 * k / nrow(es), 1))
strat$pct_k[strat$response != "All"] <- NA
write.csv(strat, "output/tables/study_summary_stratum.csv", row.names = FALSE)
message(sprintf("Studies in more than one stratum: %d",
                sum(table(unique(es[!is.na(es$Stratum), c("Study_ID", "Stratum")])$Study_ID) > 1)))

# ---- taxonomic groups and orders
taxa <- es |> group_by(Taxon_class) |>
  summarise(n_studies = n_distinct(Study_ID), k = n(), .groups = "drop") |>
  mutate(pct_studies = pct1(n_studies), pct_k = round(100 * k / nrow(es), 1),
         Taxon_class = factor(Taxon_class, TAXON_GROUP_LV)) |> arrange(Taxon_class)
write.csv(taxa, "output/tables/study_summary_taxa.csv", row.names = FALSE)
orders <- es |> filter(Taxon_class %in% c("Insects", "Arachnids", "Springtails"), !is.na(Order), Order != "Multiple") |>
  group_by(Taxon_class, Order) |> summarise(n_studies = n_distinct(Study_ID), k = n(), .groups = "drop") |>
  arrange(Taxon_class, desc(n_studies))
write.csv(orders, "output/tables/study_summary_orders.csv", row.names = FALSE)
message(sprintf("Studies sampling a single broad group: %d",
                sum(table(unique(es[, c("Study_ID", "Taxon_class")])$Study_ID) == 1)))

print(cont, n = Inf); print(origin); print(time_tab); print(strat, n = Inf); print(taxa); print(orders, n = Inf)
