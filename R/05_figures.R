# Publication figures. Run after R/01-R/04, R/06-R/08:  Rscript R/05_figures.R
#
# Reads the model tables in output/tables and the effect sizes, and writes each
# figure as a 600 dpi PNG to output/figures. Sized for a
# double-column width of 183 mm. Orchard-style panels show individual effect
# sizes (point size = precision), the model estimate and its 95% CI.

source("R/00_functions.R")
suppressPackageStartupMessages({ library(patchwork); library(sf); library(maps) })
sf_use_s2(FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
set.seed(1)

FONT <- "Liberation Sans"            # metric-compatible with Arial / Helvetica
RESP_COL <- c(Abundance = "#0072B2", Richness = "#D55E00", Diversity = "#009E73")   # Okabe-Ito
ORIGIN_COL <- c(Native = "#E69F00", Domestic = "#56B4E9", Mixed = "#999999")
TAB <- "output/tables/"
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", paste("=", formatC(p, digits = 2, format = "f")))

theme_pub <- function() {
  theme_classic(base_size = 7, base_family = FONT) +
    theme(axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3),
          axis.ticks.length = unit(1.2, "mm"),
          axis.text = element_text(colour = "black", size = 6), axis.title = element_text(size = 7),
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", size = 7),
          panel.spacing.x = unit(5, "mm"), panel.spacing.y = unit(3, "mm"),
          legend.title = element_text(size = 6.5), legend.text = element_text(size = 6),
          legend.key.size = unit(3, "mm"), legend.background = element_blank(),
          plot.tag = element_text(face = "bold", size = 8, family = FONT),
          plot.margin = margin(2, 4, 2, 2, "mm"))
}

save_fig <- function(p, name, w = 183, h = 120) {
  ggsave(file.path("output/figures", paste0(name, ".png")), p, width = w, height = h, units = "mm",
         dpi = 600, device = ragg::agg_png, bg = "white")
  message("wrote output/figures/", name, ".png")
}

# % change on the top axis; breaks chosen so labels never crowd (>= 15% of the lnRR range apart)
pct_breaks <- function(lims) {
  r <- log(1 + lims / 100); span <- diff(r)
  cand <- c(0, -25, 25, -50, 50, 100, -75, 200, -90, 500, 1000, -95, 2000, 5000, 10000)
  keep <- c()
  for (b in cand) {
    x <- log(1 + b / 100)
    if (x >= r[1] && x <= r[2] && all(abs(x - log(1 + keep / 100)) >= 0.15 * span)) keep <- c(keep, b)
  }
  sort(keep)
}
pct_axis <- sec_axis(~ 100 * (exp(.) - 1), name = "Change in exclosures (%)", breaks = pct_breaks)
X_LNRR <- "Effect size (lnRR, exclosure / grazed)"

# ------------------------------------------------------------------ data
es <- load_inverts() |> compute_lnrr() |> add_biome()

est_of <- function(file, analysis_name, prefix) {
  read.csv(paste0(TAB, file)) |> filter(analysis == analysis_name) |>
    mutate(level = sub(paste0("^", prefix), "", term))
}
# raw effect sizes for the levels that were modelled
pts_of <- function(est, var, data = es) {
  data |> mutate(level = as.character(.data[[var]]), response = Response_group) |>
    semi_join(est, by = c("response", "level")) |> select(response, level, yi, vi)
}

# ------------------------------------------------------------------ orchard panel
orchard_panel <- function(est, pts, levels, col_by = "response", cols = RESP_COL, show_n = TRUE) {
  rs <- intersect(RESP_GROUPS, unique(est$response))
  prep <- function(df) {
    df$response <- factor(df$response, rs)
    df$y <- match(df$level, rev(levels)); df
  }
  est <- prep(est); pts <- prep(pts)
  pts$y <- pts$y + runif(nrow(pts), -0.2, 0.2)
  est$lab <- sprintf("%d (%d)", est$k, est$n_studies)
  g <- ggplot() +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
    geom_point(data = pts, aes(x = yi, y = y, size = 1 / sqrt(vi), colour = .data[[col_by]]),
               alpha = 0.3, stroke = 0) +
    geom_errorbarh(data = est, aes(y = y, xmin = ci_lb, xmax = ci_ub), height = 0, linewidth = 0.8,
                   colour = "black") +
    geom_point(data = est, aes(x = estimate, y = y, fill = .data[[col_by]]), shape = 21, size = 2.2,
               stroke = 0.4, colour = "black") +
    facet_grid(. ~ response, scales = "free_x") +
    scale_y_continuous(breaks = seq_along(levels), labels = rev(levels), expand = expansion(add = 0.6)) +
    scale_x_continuous(sec.axis = pct_axis) +
    scale_size_continuous(range = c(0.4, 2.8), guide = "none") +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    labs(x = X_LNRR, y = NULL) + theme_pub()
  if (show_n) g <- g + geom_text(data = est, aes(x = Inf, y = y + 0.36, label = lab), hjust = 1, size = 1.9,
                                 colour = "grey30", family = FONT)
  g
}

# ------------------------------------------------------------------ Figure 1: map + studies per continent
# Grazer origin is grouped as Native vs Non-native (domestic and invasive grazers);
# a study / site excluding both, or coded "Mixed", is "Mixed".
sites <- read.csv("data/study_biomes.csv")
ORIGIN_FIG1_COL <- setNames(unname(ORIGIN_COL), ORIGIN_LEVELS)
es_o <- es |> mutate(lat_key = round(Latitude, 5), lon_key = round(Longitude, 5),
                     origin2 = dplyr::recode(Herbivore_origin, Domestic = "Non-native", Invasive = "Non-native"),
                     Continent = CONTINENT_OF(Country))
if (anyNA(es_o$Continent)) stop("No continent for country: ",
                                paste(unique(es_o$Country[is.na(es_o$Continent)]), collapse = ", "))

origin_site <- es_o |> group_by(Study_ID, lat_key, lon_key) |>
  summarise(origin = combine_origin(origin2), .groups = "drop")
map_pts <- sites |> mutate(lat_key = round(Latitude_decimal, 5), lon_key = round(Longitude_decimal, 5)) |>
  inner_join(origin_site, by = c("Study_ID", "lat_key", "lon_key")) |>
  group_by(query_lat, query_lon) |>
  summarise(origin = if (n_distinct(origin) == 1) first(origin) else "Mixed", .groups = "drop") |>
  mutate(origin = factor(origin, ORIGIN_LEVELS))
PROJ <- "+proj=robin"
world <- st_as_sf(maps::map("world", plot = FALSE, fill = TRUE, wrap = c(-180, 180))) |>
  filter(ID != "Antarctica") |> st_make_valid() |>
  st_wrap_dateline(options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180")) |> st_transform(PROJ)
pts_sf <- st_as_sf(map_pts, coords = c("query_lon", "query_lat"), crs = 4326) |> st_transform(PROJ) |>
  arrange(origin == "Native")      # Native (most common) drawn last, on top
p_map <- ggplot() +
  geom_sf(data = world, fill = "grey88", colour = "white", linewidth = 0.12) +
  geom_sf(data = pts_sf, aes(fill = origin), shape = 21, size = 1.8, colour = "black", stroke = 0.3,
          alpha = 0.85) +
  scale_fill_manual(values = ORIGIN_FIG1_COL, drop = FALSE, guide = "none") +   # legend from bar panel
  coord_sf(crs = PROJ, expand = FALSE, datum = NA) +
  theme_void(base_size = 7, base_family = FONT) + theme(plot.margin = margin(0, 0, 0, 0))

# number of studies per continent, split by the origin of the grazers excluded in that study
cont <- es_o |> group_by(Continent, Study_ID) |>
  summarise(origin = combine_origin(origin2), .groups = "drop") |>
  count(Continent, origin, name = "n") |>
  mutate(origin = factor(origin, ORIGIN_LEVELS))
cont_tot <- cont |> group_by(Continent) |> summarise(n = sum(n), .groups = "drop") |> arrange(desc(n))
cont <- cont |> mutate(Continent = factor(Continent, rev(cont_tot$Continent)))
cont_tot <- cont_tot |> mutate(Continent = factor(Continent, levels(cont$Continent)))
p_cont <- ggplot(cont, aes(n, Continent)) +
  geom_col(aes(fill = origin), width = 0.7, colour = "white", linewidth = 0.2,
           position = position_stack(reverse = TRUE)) +
  geom_text(data = cont_tot, aes(label = n), hjust = -0.3, size = 2, family = FONT, colour = "grey20") +
  scale_fill_manual(values = ORIGIN_FIG1_COL, drop = FALSE, name = "Grazers excluded") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Number of studies", y = NULL) +
  theme_pub() + theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
                      plot.margin = margin(2, 2, 2, 2, "mm"))

fig1 <- (p_map + p_cont) + plot_layout(widths = c(3.9, 1), guides = "collect") &
  theme(legend.position = "bottom", legend.title = element_text(size = 6.5),
        legend.text = element_text(size = 6))
save_fig(fig1, "Fig1_study_sites", h = 76)

# ------------------------------------------------------------------ Figure 2: overall + grazer origin
ov <- est_of("model_estimates.csv", "Overall", "") |> mutate(level = response)
ov_pts <- es |> transmute(response = Response_group, level = Response_group, yi, vi) |> filter(!is.na(response))
p_ov <- {
  e <- ov; p <- ov_pts
  e$y <- match(e$level, rev(RESP_GROUPS)); p$y <- match(p$level, rev(RESP_GROUPS)) + runif(nrow(p), -0.2, 0.2)
  e$lab <- sprintf("%d (%d)", e$k, e$n_studies)
  ggplot() +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
    geom_point(data = p, aes(yi, y, size = 1 / sqrt(vi), colour = level), alpha = 0.3, stroke = 0) +
    geom_errorbarh(data = e, aes(y = y, xmin = ci_lb, xmax = ci_ub), height = 0, linewidth = 0.8) +
    geom_point(data = e, aes(estimate, y, fill = level), shape = 21, size = 2.4, stroke = 0.4) +
    geom_text(data = e, aes(x = Inf, y = y + 0.36, label = lab), hjust = 1, size = 1.9, colour = "grey30", family = FONT) +
    scale_y_continuous(breaks = 1:3, labels = rev(RESP_GROUPS), expand = expansion(add = 0.6)) +
    scale_x_continuous(sec.axis = pct_axis) +
    scale_size_continuous(range = c(0.4, 2.8), guide = "none") +
    scale_colour_manual(values = RESP_COL, guide = "none") + scale_fill_manual(values = RESP_COL, guide = "none") +
    labs(x = X_LNRR, y = NULL) + theme_pub()
}
og <- est_of("model_estimates.csv", "Herbivore origin", "Herbivore_origin")
p_og <- orchard_panel(og, pts_of(og, "Herbivore_origin"), c("Native", "Domestic"))
fig2 <- (p_ov / p_og) + plot_layout(heights = c(1.1, 0.9)) + plot_annotation(tag_levels = "a")
save_fig(fig2, "Fig2_overall_origin", h = 115)

# ------------------------------------------------------------------ Figure 3: heterogeneity
het <- read.csv(paste0(TAB, "heterogeneity_overall.csv"))
# (a) where the variation lies: the location / study split is poorly identified
# (most locations hold one study), so the two are combined
part <- het |> transmute(response, `Among studies and locations` = I2_location + I2_study,
                         `Within studies` = I2_within, `Sampling error` = 100 - I2_total) |>
  tidyr::pivot_longer(-response, names_to = "source", values_to = "pct") |>
  mutate(response = factor(response, rev(RESP_GROUPS)),
         source = factor(source, c("Among studies and locations", "Within studies", "Sampling error")))
p_part <- ggplot(part, aes(pct, response, fill = source)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c("Among studies and locations" = "#33415C", "Within studies" = "#7D8FB3",
                               "Sampling error" = "#D9DDE6"), name = NULL) +
  scale_x_continuous(expand = c(0, 0), limits = c(0, 100.5), breaks = seq(0, 100, 25)) +
  labs(x = "Share of total variance in effect sizes (%)", y = NULL) +
  theme_pub() + theme(legend.position = "bottom", axis.line.y = element_blank(), axis.ticks.y = element_blank())

# (b) mean effect (95% CI) vs the range of effects expected at a new site (95% PI)
pi_df <- ov |> select(response, estimate, ci_lb, ci_ub) |>
  left_join(het |> select(response, pi_lb, pi_ub), by = "response") |>
  mutate(response = factor(response, rev(RESP_GROUPS)))
p_pi <- ggplot(pi_df, aes(y = response)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_linerange(aes(xmin = pi_lb, xmax = pi_ub, colour = response), linewidth = 5, alpha = 0.25) +
  geom_linerange(aes(xmin = ci_lb, xmax = ci_ub), linewidth = 1.2) +
  geom_point(aes(estimate, fill = response), shape = 21, size = 2.4, stroke = 0.4) +
  scale_x_continuous(sec.axis = pct_axis) +
  scale_colour_manual(values = RESP_COL, guide = "none") + scale_fill_manual(values = RESP_COL, guide = "none") +
  labs(x = X_LNRR, y = NULL) + theme_pub()

# (c) heterogeneity explained by each moderator
MODS <- c("Herbivore origin" = "Grazer origin", "Stratum" = "Stratum",
          "Grazer size (largest class excluded)" = "Grazer size class",
          "Grazer body mass (log10 kg)" = "Grazer body mass",
          "Time since exclusion (ln years+1)" = "Time since exclusion",
          "Trophic level" = "Trophic group", "Biome" = "Biome")
r2 <- bind_rows(read.csv(paste0(TAB, "moderator_tests.csv")), read.csv(paste0(TAB, "trophic_tests.csv")),
                read.csv(paste0(TAB, "biome_tests.csv"))) |>
  filter(analysis %in% names(MODS)) |>
  mutate(moderator = factor(MODS[analysis], rev(MODS)), response = factor(response, RESP_GROUPS))
p_r2 <- ggplot(r2, aes(R2_het_pct, moderator)) +
  geom_col(aes(fill = response), width = 0.65) +
  geom_text(aes(label = sprintf("%.1f", R2_het_pct)), hjust = -0.25, size = 1.9, family = FONT, colour = "grey30") +
  facet_grid(. ~ response) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100), expand = c(0, 0)) +
  scale_fill_manual(values = RESP_COL, guide = "none") +
  labs(x = "Heterogeneity explained by moderator (%)", y = NULL) + theme_pub()

fig3 <- (p_part + p_pi) / p_r2 + plot_layout(heights = c(1, 1.3)) + plot_annotation(tag_levels = "a")
save_fig(fig3, "Fig3_heterogeneity", h = 120)

# ------------------------------------------------------------------ Figure 4: grazer size
# (a) largest size class excluded; (b) body mass of the heaviest grazer excluded (log10 kg)
SIZE_LV <- c("Small", "Medium", "Large", "Mega")
sz <- est_of("model_estimates.csv", "Grazer size (largest class excluded)", "Max_size_class")
p_sz <- orchard_panel(sz, pts_of(sz, "Max_size_class"), SIZE_LV)
mf <- read.csv(paste0(TAB, "grazer_mass_fit.csv"))
me <- read.csv(paste0(TAB, "model_estimates.csv")) |> filter(analysis == "Grazer body mass (log10 kg)", term == "log_mass")
mp <- es |> filter(!is.na(Max_body_mass_kg), !is.na(Response_group)) |>
  transmute(response = Response_group, log_mass = log10(Max_body_mass_kg), yi, vi)
me$lab <- sprintf("slope = %.2f, P %s\n%d (%d)", me$estimate, fmt_p(me$p), me$k, me$n_studies)
for (v in c("mf", "me", "mp")) assign(v, mutate(get(v), response = factor(response, RESP_GROUPS)))
mass_br <- c(0.1, 1, 10, 100, 1000, 5000)
p_mass <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_point(data = mp, aes(log_mass, yi, size = 1 / sqrt(vi), colour = response), alpha = 0.3, stroke = 0,
             position = position_jitter(width = 0.03, height = 0)) +
  geom_ribbon(data = mf, aes(log_mass, ymin = ci_lb, ymax = ci_ub, fill = response), alpha = 0.2) +
  geom_line(data = mf, aes(log_mass, pred, colour = response), linewidth = 0.7) +
  geom_label(data = me, aes(x = Inf, y = Inf, label = lab), hjust = 1, vjust = 1, size = 1.9,
             family = FONT, colour = "grey20", lineheight = 0.95, fill = "white", label.size = 0,
             label.padding = unit(0.5, "mm")) +
  facet_wrap(~ response, scales = "free_y") +
  scale_x_continuous(breaks = log10(mass_br), labels = format(mass_br, drop0trailing = TRUE, trim = TRUE, scientific = FALSE)) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  scale_size_continuous(range = c(0.4, 2.8), guide = "none") +
  scale_colour_manual(values = RESP_COL, guide = "none") + scale_fill_manual(values = RESP_COL, guide = "none") +
  labs(x = "Body mass of heaviest grazer excluded (kg, log scale)", y = "Effect size (lnRR)") + theme_pub()
fig4 <- (p_sz / p_mass) + plot_layout(heights = c(1.15, 1)) + plot_annotation(tag_levels = "a")
save_fig(fig4, "Fig4_grazer_size", h = 130)

# ------------------------------------------------------------------ Figure 5: stratum + time since exclusion
st <- est_of("model_estimates.csv", "Stratum", "Stratum")
p_st <- orchard_panel(st, pts_of(st, "Stratum"), c("Above-ground", "Ground & litter-dwelling", "Below-ground"))
tf <- read.csv(paste0(TAB, "time_since_exclusion_fit.csv"))
tp <- es |> filter(!is.na(Years_since_exclusion), !is.na(Response_group)) |>
  transmute(response = Response_group, log_years = log(Years_since_exclusion + 1), yi, vi)
te <- read.csv(paste0(TAB, "model_estimates.csv")) |> filter(analysis == "Time since exclusion (ln years+1)", term == "log_years")
te$lab <- sprintf("slope = %.2f, P %s\n%d (%d)", te$estimate, fmt_p(te$p), te$k, te$n_studies)
for (v in c("tf", "tp", "te")) assign(v, mutate(get(v), response = factor(response, RESP_GROUPS)))
yrs <- c(0, 1, 5, 10, 25, 50, 100)
p_t <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_point(data = tp, aes(log_years, yi, size = 1 / sqrt(vi), colour = response), alpha = 0.3, stroke = 0) +
  geom_ribbon(data = tf, aes(log_years, ymin = ci_lb, ymax = ci_ub, fill = response), alpha = 0.2) +
  geom_line(data = tf, aes(log_years, pred, colour = response), linewidth = 0.7) +
  geom_label(data = te, aes(x = Inf, y = Inf, label = lab), hjust = 1, vjust = 1, size = 1.9,
             family = FONT, colour = "grey20", lineheight = 0.95, fill = "white", label.size = 0,
             label.padding = unit(0.5, "mm")) +
  facet_wrap(~ response, scales = "free_y") +
  scale_x_continuous(breaks = log(yrs + 1), labels = yrs) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  scale_size_continuous(range = c(0.4, 2.8), guide = "none") +
  scale_colour_manual(values = RESP_COL, guide = "none") + scale_fill_manual(values = RESP_COL, guide = "none") +
  labs(x = "Years since grazer exclusion (log scale)", y = "Effect size (lnRR)") + theme_pub()
fig5 <- (p_st / p_t) + plot_layout(heights = c(1, 1)) + plot_annotation(tag_levels = "a")
save_fig(fig5, "Fig5_stratum_time", h = 130)

# ------------------------------------------------------------------ Figure S5: aridity index
# same layout as Fig 5; fits from the aridity meta-regression (R/08_aridity.R).
# Aridity index = precipitation / PET, so it increases towards wetter sites.
af <- read.csv(paste0(TAB, "aridity_fit.csv"))
ae <- read.csv(paste0(TAB, "aridity_estimates.csv")) |> filter(term == "aridity_index")
ap <- es |> add_aridity() |> filter(!is.na(aridity_index), !is.na(Response_group)) |>
  transmute(response = Response_group, aridity_index, yi, vi)
ae$lab <- sprintf("slope = %.2f, P %s\n%d (%d)", ae$estimate, fmt_p(ae$p), ae$k, ae$n_studies)
af$response <- factor(af$response, RESP_GROUPS); ap$response <- factor(ap$response, RESP_GROUPS)
ae$response <- factor(ae$response, RESP_GROUPS)
p_ai <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_point(data = ap, aes(aridity_index, yi, size = 1 / sqrt(vi), colour = response), alpha = 0.3, stroke = 0) +
  geom_ribbon(data = af, aes(aridity_index, ymin = ci_lb, ymax = ci_ub, fill = response), alpha = 0.2) +
  geom_line(data = af, aes(aridity_index, pred, colour = response), linewidth = 0.7) +
  geom_label(data = ae, aes(x = Inf, y = Inf, label = lab), hjust = 1, vjust = 1, size = 1.9,
             family = FONT, colour = "grey20", lineheight = 0.95, fill = "white", label.size = 0,
             label.padding = unit(0.5, "mm")) +
  facet_wrap(~ response, scales = "free_y") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  scale_size_continuous(range = c(0.4, 2.8), guide = "none") +
  scale_colour_manual(values = RESP_COL, guide = "none") + scale_fill_manual(values = RESP_COL, guide = "none") +
  labs(x = "Aridity index (precipitation / PET; higher = wetter)", y = "Effect size (lnRR)") + theme_pub()
save_fig(p_ai, "FigS5_aridity", h = 65)

# ------------------------------------------------------------------ Figure S1: abundance vs time since exclusion, by stratum
# one panel per stratum (a-c), shared y-axis; fits from the Stratum x time model (R/06)
STRATA <- levels(es$Stratum)
tsf <- read.csv(paste0(TAB, "time_by_stratum_fit.csv")) |> filter(response == "Abundance")
tse <- read.csv(paste0(TAB, "time_by_stratum_estimates.csv")) |> filter(grepl("slope", parameter), response == "Abundance")
tsp <- es |> filter(Response_group == "Abundance", !is.na(Years_since_exclusion), !is.na(Stratum)) |>
  transmute(Stratum = as.character(Stratum), log_years = log(Years_since_exclusion + 1), yi, vi)
tse$lab <- sprintf("slope = %.2f, P %s\n%d (%d)", tse$estimate, fmt_p(tse$p), tse$k, tse$n_studies)
ts_ylim <- range(c(tsp$yi, tsf$ci_lb, tsf$ci_ub)) * c(1, 1.15)
ts_panel <- function(s, first) {
  ggplot() +
    geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
    geom_point(data = filter(tsp, Stratum == s), aes(log_years, yi, size = 1 / sqrt(vi)),
               colour = RESP_COL[["Abundance"]], alpha = 0.3, stroke = 0) +
    geom_ribbon(data = filter(tsf, Stratum == s), aes(log_years, ymin = ci_lb, ymax = ci_ub),
                fill = RESP_COL[["Abundance"]], alpha = 0.2) +
    geom_line(data = filter(tsf, Stratum == s), aes(log_years, pred), colour = RESP_COL[["Abundance"]], linewidth = 0.7) +
    geom_label(data = filter(tse, Stratum == s), aes(x = Inf, y = Inf, label = lab), hjust = 1, vjust = 1, size = 1.9,
               family = FONT, colour = "grey20", lineheight = 0.95, fill = "white", label.size = 0,
               label.padding = unit(0.5, "mm")) +
    scale_x_continuous(breaks = log(yrs + 1), labels = yrs, limits = c(0, log(55))) +
    scale_y_continuous(limits = ts_ylim) +
    scale_size_continuous(range = c(0.4, 2.8), limits = range(1 / sqrt(tsp$vi)), guide = "none") +
    labs(title = s, x = if (s == STRATA[2]) "Years since grazer exclusion (log scale)" else NULL,
         y = if (first) "Effect size on abundance (lnRR)" else NULL) +
    theme_pub() + theme(plot.title = element_text(face = "bold", size = 7, hjust = 0.5))
}
p_ts <- wrap_plots(lapply(seq_along(STRATA), function(i) ts_panel(STRATA[i], i == 1)), nrow = 1) +
  plot_annotation(tag_levels = "a")
save_fig(p_ts, "FigS1_time_by_stratum", h = 65)

# ------------------------------------------------------------------ Figure 6: trophic level
TROPH_LV <- c("Herbivore", "Pollinator", "Omnivore", "Predator", "Parasitoid", "Detritivore",
              "Bacterivore", "Fungivore", "Scavenger", "Algivore")
es_t <- es |> filter(!is.na(Trophic_Level), !Trophic_Level %in% c("Total", "Herbivore/detritivore"))
tr <- est_of("trophic_estimates.csv", "Trophic level", "Trophic_Level")
p_tr <- orchard_panel(tr, pts_of(tr, "Trophic_Level", es_t), intersect(TROPH_LV, tr$level))
save_fig(p_tr, "Fig6_trophic_level", h = 90)

# ------------------------------------------------------------------ Figure 7: plant biomass link
# one point per study (study-level mean lnRR); line = least-squares fit with 95% CI
PL_SETS <- c("Overall", "Abundance", "Richness")
PL_COL <- c(Overall = "grey30", RESP_COL[c("Abundance", "Richness")])
pl_pts <- read.csv(paste0(TAB, "plant_link_points.csv")) |> mutate(set = factor(set, PL_SETS))
pl_fit <- read.csv(paste0(TAB, "plant_link_fit.csv")) |> mutate(set = factor(set, PL_SETS))
pl_lab <- read.csv(paste0(TAB, "plant_link_correlations.csv")) |>
  left_join(read.csv(paste0(TAB, "plant_link_metaregression.csv")) |> select(set = response, slope = estimate, mr_p = p),
            by = "set") |>
  mutate(set = factor(set, PL_SETS),
         lab = sprintf("r = %.2f, P %s, n = %d\nslope = %.2f, P %s", pearson_r, fmt_p(p), n_studies, slope, fmt_p(mr_p)))
p_pl <- ggplot(pl_pts, aes(plant_lnRR, inv_lnRR)) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_ribbon(data = pl_fit, aes(x = x, ymin = lb, ymax = ub, fill = set), inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pl_fit, aes(x = x, y = pred, colour = set), linewidth = 0.6) +
  geom_point(aes(size = 1 / sqrt(inv_vi), fill = set), shape = 21, colour = "black", stroke = 0.3, alpha = 0.8) +
  geom_label(data = pl_lab, aes(x = Inf, y = Inf, label = lab), hjust = 1, vjust = 1, size = 1.9,
             family = FONT, colour = "grey20", lineheight = 0.95, fill = "white", label.size = 0,
             label.padding = unit(0.6, "mm")) +
  facet_grid(. ~ set, labeller = as_labeller(c(Overall = "Overall (abundance + richness)",
                                               Abundance = "Abundance", Richness = "Richness"))) +
  scale_colour_manual(values = PL_COL, guide = "none") + scale_fill_manual(values = PL_COL, guide = "none") +
  scale_size_continuous(range = c(0.8, 3.2), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.3))) +
  labs(x = "Plant above-ground biomass effect (lnRR, exclosure / grazed)",
       y = "Invertebrate effect (lnRR)") + theme_pub()
save_fig(p_pl, "Fig7_plant_biomass", h = 70)

# ------------------------------------------------------------------ Figure S2: body size
# (a) all strata; (b) soil & litter fauna only, so macrofauna are compared with
# micro- and mesofauna from the same strata (R/07_body_size.R)
es_b <- es |> classify_body_size() |> filter(Body_size %in% BODY_SIZE_LV)
bs <- est_of("body_size_estimates.csv", "Body size", "Body_size") |> filter(!grepl(" - ", term))
p_bs <- orchard_panel(bs, pts_of(bs, "Body_size", es_b), intersect(BODY_SIZE_LV, bs$level))
bs_soil <- est_of("body_size_estimates.csv", "Body size (soil & litter only)", "Body_size") |> filter(!grepl(" - ", term))
es_bs <- es_b |> filter(Stratum %in% c("Ground & litter-dwelling", "Below-ground"))
p_bs_soil <- orchard_panel(bs_soil, pts_of(bs_soil, "Body_size", es_bs), intersect(BODY_SIZE_LV, bs_soil$level))
figS4 <- (p_bs / p_bs_soil) + plot_annotation(tag_levels = "a")
save_fig(figS4, "FigS2_body_size", h = 110)

# ------------------------------------------------------------------ Figure S4: biome
bi <- read.csv(paste0(TAB, "biome_estimates.csv")) |> mutate(level = sub("^Biome", "", term))
p_bi <- orchard_panel(bi, pts_of(bi, "Biome"), sort(unique(bi$level)))
save_fig(p_bi, "FigS4_biome", h = 95)

# ------------------------------------------------------------------ Figure S3: funnel plots
# precision (1/SE) on the y-axis; shaded region = overall estimate +/- 1.96 SE
ov_est <- setNames(ov$estimate, ov$response)
fp <- es |> filter(!is.na(Response_group)) |> mutate(response = factor(Response_group, RESP_GROUPS), prec = 1 / sqrt(vi))
reg <- bind_rows(lapply(RESP_GROUPS, function(r) {
  pr <- exp(seq(log(min(fp$prec[fp$Response_group == r])), log(max(fp$prec[fp$Response_group == r])), length.out = 200))
  b <- ov_est[[r]]
  data.frame(response = factor(r, RESP_GROUPS), prec = c(pr, rev(pr)), x = c(b - 1.96 / pr, rev(b + 1.96 / pr)))
}))
xl <- fp |> group_by(response) |> summarise(lo = min(yi), hi = max(yi))
reg <- reg |> left_join(xl, by = "response") |> mutate(x = pmin(pmax(x, lo - 0.3), hi + 0.3))
figS2 <- ggplot() +
  geom_polygon(data = reg, aes(x, prec), fill = "grey92") +
  geom_vline(data = data.frame(response = factor(RESP_GROUPS, RESP_GROUPS), b = ov_est[RESP_GROUPS]),
             aes(xintercept = b), linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3, colour = "grey45") +
  geom_point(data = fp, aes(yi, prec, colour = response), alpha = 0.45, size = 0.9, stroke = 0) +
  facet_wrap(~ response, scales = "free") + scale_y_log10(labels = function(x) format(x, drop0trailing = TRUE, trim = TRUE, scientific = FALSE)) +
  scale_colour_manual(values = RESP_COL, guide = "none") +
  labs(x = X_LNRR, y = "Precision (1/SE, log scale)") + theme_pub()
save_fig(figS2, "FigS3_funnel", h = 65)

message("\nDone.")
