# Shared helpers for the grazing-exclusion invertebrate meta-analysis.
# Effect size: lnRR = ln(mean exclosure / mean grazed)
#   > 0  -> invertebrate metric is higher where grazers were excluded
#   < 0  -> metric is lower where grazers were excluded

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(metafor)
  library(clubSandwich)
  library(ggplot2)
})

DATA_FILE <- "MetaAnalysis_data_v2.xlsx"
RESP_GROUPS <- c("Abundance", "Richness", "Diversity")
MIN_STUDIES_PER_LEVEL <- 3   # moderator levels with fewer studies are dropped from that model

# ------------------------------------------------------------------ data
col_like <- function(df, prefix) {
  hit <- names(df)[startsWith(names(df), prefix)]
  stopifnot(length(hit) == 1)
  df[[hit]]
}

se_to_sd <- function(x, n, type) ifelse(toupper(type) == "SD", x, x * sqrt(n))

load_inverts <- function(path = DATA_FILE) {
  raw <- read_excel(path, sheet = "Invertebrates", guess_max = 5000, .name_repair = "unique_quiet")
  d <- tibble(
    excel_row     = seq_len(nrow(raw)) + 1,
    Study_ID      = trimws(raw$Study_ID),
    Author_Year   = trimws(raw$Author_Year),
    Country       = trimws(raw$Country),
    Location_ID   = col_like(raw, "Location_ID"),
    Latitude      = as.numeric(raw$Latitude_decimal),
    Longitude     = as.numeric(raw$Longitude_decimal),
    Measured      = col_like(raw, "Measured"),
    Order         = raw$Order,
    Family        = raw$Family,
    Common_name   = raw$`Common name`,
    Trophic_Level = raw$Trophic_Level,
    Size_class_orig = raw[[which(names(raw) == "Trophic_Level") + 1]],   # unlabelled column after Trophic_Level
    Taxon_group   = col_like(raw, "Group"),
    Sampling_method = raw$Sampling_Method,
    Sampling_date = as.character(raw$Sampling_date),
    variation     = raw$variation,
    m_g = as.numeric(raw$Mean_Grazed),  se_g = as.numeric(raw$SD_or_SE_Grazed),  n_g = as.numeric(raw$n_Grazed),
    m_c = as.numeric(raw$Mean_Control), se_c = as.numeric(raw$SD_or_SE_Control), n_c = as.numeric(raw$n_Control),
    Stratum          = factor(raw$Stratum, levels = c("Above-ground", "Ground & litter-dwelling", "Below-ground")),
    Herbivore_origin = raw$Herbivore_origin,
    Max_size_class   = factor(raw$Max_size_class, levels = c("Small", "Medium", "Large", "Mega")),
    Max_body_mass_kg = suppressWarnings(as.numeric(col_like(raw, "Max_Body_Mass"))),   # heaviest grazer excluded
    Response_group   = raw$Response_group,
    Design           = raw$Design,
    Years_since_exclusion = as.numeric(raw$Years_since_exclusion)
  ) |>
    filter(!is.na(Study_ID))

  # rows whose zero means were offset by a constant in v2 (for sensitivity analysis)
  log <- read_excel(path, sheet = "Cleaning_log")
  zero_rows <- unique(log$Excel_row[grepl("^zero mean", log$Reason %||% "") & log$Sheet == "Invertebrates"])
  d$zero_adjusted <- d$excel_row %in% zero_rows

  d |>
    mutate(sd_g = se_to_sd(se_g, n_g, variation),
           sd_c = se_to_sd(se_c, n_c, variation))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

compute_lnrr <- function(d) {
  n_before <- nrow(d)
  d <- d |> filter(!is.na(n_g), !is.na(n_c), !is.na(sd_g), !is.na(sd_c), !is.na(Response_group))
  message(sprintf("Dropped %d rows with missing n, SE or response type", n_before - nrow(d)))
  # correct = FALSE: plain lnRR = ln(m_c / m_g). metafor >= 5 otherwise applies the
  # Lajeunesse (2015) bias correction to ROM by default, which changes every estimate
  # and is unstable for rows with very small means and large SDs (e.g. #1687 rows
  # 245-246 become lnRR -4.9 and -410 instead of +2.9 and +2.7)
  d <- escalc("ROM", m1i = m_c, sd1i = sd_c, n1i = n_c,
                     m2i = m_g, sd2i = sd_g, n2i = n_g, data = d, correct = FALSE)
  d$es_id <- seq_len(nrow(d))
  d
}

# Variance-covariance matrix accounting for shared groups: when several
# comparisons within a study re-use the same exclosure (or grazed) group,
# their sampling errors covary by that group's contribution sd^2 / (n m^2).
build_V <- function(d) {
  key <- function(m, s, n) paste(d$Study_ID, d$Response_group, d$Order, d$Family, d$Common_name,
                                 d$Trophic_Level, d$Stratum, d$Sampling_date,
                                 signif(m, 8), signif(s, 8), n, sep = "|")
  kc <- key(d$m_c, d$sd_c, d$n_c)
  kg <- key(d$m_g, d$sd_g, d$n_g)
  vc <- d$sd_c^2 / (d$n_c * d$m_c^2)
  vg <- d$sd_g^2 / (d$n_g * d$m_g^2)
  V <- (outer(kc, kc, "==") * outer(sqrt(vc), sqrt(vc))) +
       (outer(kg, kg, "==") * outer(sqrt(vg), sqrt(vg)))
  diag(V) <- d$vi
  V
}

# ------------------------------------------------------------------ models
fit_mlma <- function(d, mods = ~ 1) {
  V <- build_V(d)
  rma.mv(yi, V, mods = mods, data = d,
         random = ~ 1 | Location_ID / Study_ID / es_id,
         method = "REML", test = "t", dfs = "contain", sparse = TRUE)
}

# cluster-robust (CR2) inference, clustered at the top level (location)
robustify <- function(m, d) robust(m, cluster = d$Location_ID, clubSandwich = TRUE)

# multilevel I^2 (Nakagawa & Santos 2012)
i2_ml <- function(m) {
  W <- solve(m$V)
  X <- model.matrix(m)
  P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
  typical_v <- (m$k - m$p) / sum(diag(P))
  s <- m$sigma2
  out <- 100 * c(s, sum(s)) / (sum(s) + typical_v)
  setNames(round(out, 1), c("I2_location", "I2_study", "I2_within", "I2_total"))
}

# share of the total heterogeneity (sum of the variance components) explained by
# a moderator: 1 - sum(sigma2 with moderator) / sum(sigma2 without), on the same
# data, truncated at 0 (the "pseudo-R2" for meta-regression; Raudenbush 2009)
het_explained <- function(m, d) {
  m0 <- fit_mlma(d)
  round(100 * max(0, 1 - sum(m$sigma2) / sum(m0$sigma2)), 1)
}

# marginal R2 (Nakagawa & Schielzeth 2013): variance of the fixed-effect
# predictions as a share of that plus the random-effect variances
r2_marginal <- function(m) {
  vf <- var(as.vector(model.matrix(m) %*% coef(m)))
  round(100 * vf / (vf + sum(m$sigma2)), 1)
}

pct <- function(x) round(100 * (exp(x) - 1), 1)

# tidy table of coefficient estimates with model-based and robust inference
tidy_fit <- function(m, mr, d, analysis, response, level_var = NULL) {
  est <- data.frame(
    analysis = analysis, response = response, term = rownames(m$b),
    estimate = round(m$b[, 1], 3), ci_lb = round(m$ci.lb, 3), ci_ub = round(m$ci.ub, 3),
    p = signif(m$pval, 3),
    robust_ci_lb = round(mr$ci.lb, 3), robust_ci_ub = round(mr$ci.ub, 3), robust_p = signif(mr$pval, 3),
    pct_change = pct(m$b[, 1]), pct_ci_lb = pct(m$ci.lb), pct_ci_ub = pct(m$ci.ub),
    row.names = NULL
  )
  if (!is.null(level_var)) {
    cnt <- d |> group_by(level = .data[[level_var]]) |>
      summarise(k = n(), n_studies = n_distinct(Study_ID), n_locations = n_distinct(Location_ID), .groups = "drop")
    est$level <- sub(paste0("^", level_var), "", est$term)
    est <- left_join(est, cnt, by = "level") |> select(-level)
  } else {
    est$k <- m$k; est$n_studies <- n_distinct(d$Study_ID); est$n_locations <- n_distinct(d$Location_ID)
  }
  est
}

# drop moderator levels backed by too few studies
keep_levels <- function(d, var, min_studies = MIN_STUDIES_PER_LEVEL) {
  ok <- d |> filter(!is.na(.data[[var]])) |>
    group_by(.data[[var]]) |> summarise(ns = n_distinct(Study_ID), .groups = "drop") |>
    filter(ns >= min_studies) |> pull(1)
  dropped <- setdiff(unique(as.character(na.omit(d[[var]]))), as.character(ok))
  if (length(dropped)) message(sprintf("  %s: dropped level(s) with < %d studies: %s",
                                       var, min_studies, paste(dropped, collapse = ", ")))
  out <- d |> filter(.data[[var]] %in% ok)
  out[[var]] <- droplevels(factor(out[[var]], levels = intersect(levels(factor(d[[var]])), as.character(ok))))
  out
}

# ------------------------------------------------------------------ body size
# Invertebrate body-size class by taxon, following the body-width classes of
# Swift, Heal & Anderson (1979): micro < 0.1 mm (nematodes), meso 0.1-2 mm
# (mites, springtails, enchytraeids, proturans, diplurans), macro > 2 mm (insects,
# spiders, earthworms, molluscs, woodlice, myriapods ...). The unlabelled size
# column in the data is used only where the taxon does not decide the class.
BODY_SIZE_LV <- c("Microfauna", "Mesofauna", "Macrofauna")
MICRO_TAXA <- c("Nematoda")
MESO_TAXA  <- c("Acari", "Sarcoptiformes", "Mesostigmata", "Trombidiformes", "Collembola",
                "Entomobryomorpha", "Poduromorpha", "Symphypleona", "Enchytraeida", "Protura", "Diplura")
MACRO_GROUPS <- c("Insect", "Insecta", "Arachnida", "Araneae", "Insecta + Arachnida",
                  "Insecta and arachinid", "Molluscs", "gastropod", "Oligochaeta")
# whole-arthropod totals from extraction methods that collect meso- and macrofauna together
MIXED_METHOD <- "Tullgren|Winkler|Berlese"

classify_body_size <- function(d) {
  ord <- trimws(d$Order); grp <- trimws(d$Taxon_group); orig <- tolower(trimws(d$Size_class_orig))
  orig_cls <- case_when(
    grepl("and", orig) ~ "Mixed",
    grepl("^micro", orig) ~ "Microfauna",
    grepl("^meso", orig) ~ "Mesofauna",
    grepl("^macro", orig) ~ "Macrofauna",
    TRUE ~ NA_character_)
  no_order <- is.na(ord) | ord == ""
  d |> mutate(
    Size_class_orig_std = orig_cls,
    Body_size = case_when(
      ord %in% MICRO_TAXA | grp %in% "Nematoda" ~ "Microfauna",
      ord %in% MESO_TAXA  | grp %in% c("Enchytraeida", "Arachnida (mite)") ~ "Mesofauna",
      !no_order ~ "Macrofauna",                              # any other named order (incl. "Multiple" insect/spider communities)
      grp %in% MACRO_GROUPS | grepl("insect|bristletail", tolower(Common_name)) ~ "Macrofauna",
      grp %in% "Arthropoda" & grepl(MIXED_METHOD, Sampling_method, ignore.case = TRUE) ~ "Mixed",
      TRUE ~ orig_cls),
    Body_size_rule = case_when(
      ord %in% MICRO_TAXA | grp %in% "Nematoda" ~ "taxon: nematodes",
      ord %in% MESO_TAXA  | grp %in% c("Enchytraeida", "Arachnida (mite)") ~ "taxon: mites/springtails/enchytraeids",
      !no_order ~ "taxon: order",
      grp %in% MACRO_GROUPS | grepl("insect|bristletail", tolower(Common_name)) ~ "taxon: group (insects/spiders/molluscs/earthworms)",
      grp %in% "Arthropoda" & grepl(MIXED_METHOD, Sampling_method, ignore.case = TRUE) ~ "mixed: arthropod total from Tullgren/Winkler extraction",
      !is.na(orig_cls) ~ "data column (taxon not recorded)",
      TRUE ~ "unclassified"),
    Body_size_changed = !is.na(Size_class_orig_std) & !is.na(Body_size) & Body_size != Size_class_orig_std
  )
}

# ------------------------------------------------------------------ study descriptors
# country (as entered) -> continent; Greenland is placed in North America
CONTINENT_OF <- function(country) {
  dplyr::case_when(
    grepl("^(USA|United States|Mexico|Canada|Greenland)", country)                    ~ "North America",
    grepl("^(Argentina|Brazil|Chile|Uruguay|Peru|Bolivia|Colombia|Ecuador)", country) ~ "South America",
    grepl("^(Kenya|South Africa|Mozambique|Tanzania|Namibia|Botswana|Zimbabwe|Ethiopia|Uganda)", country) ~ "Africa",
    grepl("^(China|India|Japan|Mongolia|Iran|Israel|Nepal|Pakistan|Kazakhstan)", country) ~ "Asia",
    grepl("^(Australia|New Zealand)", country)                                         ~ "Oceania",
    grepl("^(Switzerland|Netherlands|UK|Spain|Hungary|Romania|Germany|Finland|Finlad|Greece|Portugal|Sweden|Norway|France|Italy|Austria|Denmark|Ireland|Poland|Czech|Belgium|Estonia)",
          country)                                                                     ~ "Europe",
    TRUE ~ NA_character_)
}

# grazer origin per study (or site): Native, Non-native (domestic and/or invasive)
# or Mixed (both, or a mixed assemblage). `o` is Herbivore_origin with Domestic
# and Invasive already recoded to "Non-native".
ORIGIN_LEVELS <- c("Native", "Non-native", "Mixed")
combine_origin <- function(o) {
  o <- unique(na.omit(o))
  if (length(o) == 1 && o %in% c("Native", "Non-native")) o else "Mixed"
}

# broad taxonomic group sampled, from Order (as cleaned in v2), falling back on the
# "Group" column and common name where no order is recorded
TAXON_GROUP_LV <- c("Insects", "Arachnids", "Springtails", "Nematodes", "Annelids", "Molluscs",
                    "Isopods", "Mixed taxa / whole community")
classify_taxon_group <- function(d) {
  ord <- trimws(d$Order); grp <- tolower(trimws(d$Taxon_group))
  insect_orders <- c("Coleoptera", "Hemiptera", "Orthoptera", "Hymenoptera", "Diptera", "Lepidoptera",
                     "Isoptera", "Lepidoptera; Hymenoptera (Symphyta)")
  d |> mutate(Taxon_class = case_when(
    ord %in% insect_orders ~ "Insects",
    ord %in% c("Araneae", "Acari", "Mesostigmata", "Sarcoptiformes", "Trombidiformes") ~ "Arachnids",
    ord %in% c("Collembola", "Entomobryomorpha", "Poduromorpha", "Symphypleona") ~ "Springtails",
    ord %in% "Nematoda" ~ "Nematodes",
    ord %in% c("Crassiclitellata", "Enchytraeida") ~ "Annelids",
    ord %in% c("Gastropoda", "Stylommatophora") ~ "Molluscs",
    ord %in% "Isopoda" ~ "Isopods",
    ord %in% "Multiple" & grp %in% c("insect", "insecta") ~ "Insects",
    ord %in% "Multiple" ~ "Mixed taxa / whole community",
    grp %in% c("insect", "insecta") | grepl("insect|bristletail", tolower(Common_name)) ~ "Insects",
    # arthropod / invertebrate totals and samples with no taxon recorded (suction,
    # pitfall and soil-extraction totals)
    TRUE ~ "Mixed taxa / whole community"))
}

# ------------------------------------------------------------------ biome
# RESOLVE 2017 biome per row, from data/study_biomes.csv (scripts/01_extract_biomes.R),
# matched on Study_ID + coordinates (rows without coordinates match on Study_ID)
BIOME_LABELS <- c(
  "Boreal Forests/Taiga" = "Boreal forest",
  "Deserts & Xeric Shrublands" = "Desert & xeric shrubland",
  "Flooded Grasslands & Savannas" = "Flooded grassland",
  "Mediterranean Forests, Woodlands & Scrub" = "Mediterranean",
  "Montane Grasslands & Shrublands" = "Montane grassland",
  "Temperate Broadleaf & Mixed Forests" = "Temperate broadleaf forest",
  "Temperate Conifer Forests" = "Temperate conifer forest",
  "Temperate Grasslands, Savannas & Shrublands" = "Temperate grassland",
  "Tropical & Subtropical Coniferous Forests" = "Tropical conifer forest",
  "Tropical & Subtropical Dry Broadleaf Forests" = "Tropical dry forest",
  "Tropical & Subtropical Grasslands, Savannas & Shrublands" = "Tropical savanna",
  "Tropical & Subtropical Moist Broadleaf Forests" = "Tropical moist forest",
  "Tundra" = "Tundra")

add_biome <- function(d, path = "data/study_biomes.csv") {
  bio <- read.csv(path) |>
    transmute(Study_ID, lat_key = round(Latitude_decimal, 5), lon_key = round(Longitude_decimal, 5),
              Biome = unname(BIOME_LABELS[BIOME_NAME]))
  # studies placed without data coordinates (none in the data, or listed in BAD_COORDS
  # in scripts/01_extract_biomes.R) match on Study_ID alone
  no_xy <- bio$Study_ID[is.na(bio$lat_key)]
  d |> mutate(lat_key = ifelse(Study_ID %in% no_xy, NA, round(Latitude, 5)),
              lon_key = ifelse(Study_ID %in% no_xy, NA, round(Longitude, 5))) |>
    left_join(bio, by = c("Study_ID", "lat_key", "lon_key")) |> select(-lat_key, -lon_key)
}

# ------------------------------------------------------------------ aridity
# Global Aridity Index v3.1 (Zomer et al. 2022) per row, from data/study_aridity.csv
# (scripts/02_extract_aridity.R), matched on Study_ID + coordinates. AI = annual
# precipitation / reference ET0, so it INCREASES towards wetter sites. Rows without
# coordinates, or with coordinates flagged as wrong, get NA.
add_aridity <- function(d, path = "data/study_aridity.csv") {
  ai <- read.csv(path) |>
    transmute(Study_ID, lat_key = round(Latitude_decimal, 5), lon_key = round(Longitude_decimal, 5),
              aridity_index, aridity_class)
  d |> mutate(lat_key = round(Latitude, 5), lon_key = round(Longitude, 5)) |>
    left_join(ai, by = c("Study_ID", "lat_key", "lon_key")) |> select(-lat_key, -lon_key)
}
