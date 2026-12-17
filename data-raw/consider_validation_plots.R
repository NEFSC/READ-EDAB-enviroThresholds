# data-raw/consider_validation_plots.R
#
# Purpose: Explore the current validation approach for the thermal habitat
#          suitability indicator and compare it against more statistically
#          defensible alternatives. Exploratory — not part of the 00–04 pipeline.
#
# Structure:
#   PART A  Current method, rebuilt on the fall-only seasonal pipeline
#           (% historic area with >=3 positive stations vs. indicator), plus a
#           diagnostic of what actually drives that y-axis (effort, abundance).
#   PART B  Is the thermal niche meaningful? Tow-level presence/absence inside
#           the footprint, in-niche vs. out-of-niche, with the niche re-derived
#           from baseline years (1982–2011) and tested out-of-sample (2012+).
#           Includes GAM response curves, per-species GLMMs, and a shifted-
#           window null.
#   PART C  Does the annual indicator carry a distributional signal? Pooled
#           binomial GLMM of within-footprint encounter rate on the indicator,
#           controlling for abundance, survey era, and temporal autocorrelation.
#
# Inputs:
#   Survey data   : ~/EDAB_Datasets/Workflows/delete_brandon/{surveyNoLengthsData,massInshoreData}.rds
#   Species list  : ~/EDAB_Datasets/Workflows/SOE_species_list_24.rds
#   Strata        : ~/Maxwell.Grezlik/Rprojects/READ-PDB-StockEff/gis_files/survey_strata.shp
#   Footprints    : data/historic_habitat_V6_seasonal/historic_habitat_V6_seasonal.rds
#   Niches        : data-raw/thermal_niche.rds
#   Indicator     : data/indicators/perc_suitable_thermal_habitat_seasonally.rds
#
# Outputs:
#   images/validation_exploration/*.png
#   data/validation_exploration/validation_exploration_results.rds
#
# Dependencies: tidyverse, sf, here, glmmTMB, mgcv, patchwork

# -------------------------------------------------------------------
# 0. Packages & parameters
# -------------------------------------------------------------------

library(tidyverse)
library(sf)
library(here)
library(glmmTMB)
library(mgcv)
library(patchwork)

params <- list(
  season              = "FALL",
  train_years         = 1982:2011,   # matches the risk-scoring baseline
  test_year_min       = 2012,
  niche_probs         = c(0.10, 0.90),
  # Original survey niches pooled all seasons; keep TRUE to mirror that method
  niche_train_all_seasons = TRUE,
  shift_grid          = seq(-6, 6, by = 0.5),  # deg C, for the shifted-window null
  min_presences       = 20,          # min positive tows for per-species models
  bigelow_year        = 2009,        # survey vessel change
  min_obs_per_stratum = 3            # V6 footprint rule
)

# Species whose niche bounds were (partly) replaced with literature values in
# R/utils_get_niche_temps.R. These are not re-derived from survey data in Part B.
lit_species <- c("THORNY SKATE", "ATLANTIC HERRING", "ATLANTIC COD",
                 "ATLANTIC HALIBUT", "WINTER FLOUNDER", "SEA SCALLOP",
                 "OFFSHORE HAKE", "ATLANTIC SALMON")

dir_img <- here::here("images/validation_exploration")
dir_dat <- here::here("data/validation_exploration")
for (d in c(dir_img, dir_dat)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

# Planar predicates are much faster for point-in-polygon on these geometries
sf::sf_use_s2(FALSE)


# -------------------------------------------------------------------
# 1. Load data
# -------------------------------------------------------------------

message("Loading survey, footprint, niche and indicator data...")

survdat <- readRDS("~/EDAB_Datasets/Workflows/Survey_Data/survey_no_lengths_data.rds")$survdat
inshore <- readRDS("~/EDAB_Datasets/Workflows/Survey_Data/mass_inshore_data.rds")$survdat

survdat <- dplyr::full_join(survdat, inshore, by = join_by(
  CRUISE6, STATION, STRATUM, TOW, YEAR, SEASON, LAT, LON, DEPTH,
  SURFTEMP, BOTTEMP, SVSPP, CATCHSEX, ABUNDANCE, BIOMASS
)) |>
  mutate(
    SEASON    = toupper(SEASON),
    YEAR      = as.numeric(YEAR),
    LAT       = as.numeric(LAT),
    LON       = as.numeric(LON),
    BOTTEMP   = as.numeric(BOTTEMP),
    ABUNDANCE = as.numeric(ABUNDANCE),
    tow_id    = paste(CRUISE6, STATION, TOW, sep = "_")
  ) |>
  filter(SEASON %in% c("SPRING", "FALL"), !is.na(LAT), !is.na(LON), !is.na(YEAR))

# Managed species (same definition as 00_get_historic_habitat_V6_seasonal.R)
asmfc_species <- c(
  "STRIPED BASS", "ATLANTIC MENHADEN", "TAUTOG", "WEAKFISH",
  "ATLANTIC CROAKER", "SPOT", "AMERICAN EEL", "ATLANTIC STURGEON",
  "HORSESHOE CRAB", "AMERICAN SHAD", "ALEWIFE", "BLUEBACK HERRING"
)

managed_species <- readRDS("~/EDAB_Resources/static_workflow_inputs/SOE_species_list_24.rds") |>
  mutate(
    Fed.Managed   = ifelse(COMNAME == "WINDOWPANE", "NEFMC", Fed.Managed),
    State.Managed = ifelse(COMNAME %in% asmfc_species, "ASMFC", NA_character_)
  ) |>
  filter(Fed.Managed %in% c("NEFMC", "MAFMC", "JOINT") | State.Managed == "ASMFC") |>
  distinct(SVSPP, .keep_all = TRUE) |>
  select(SVSPP, COMNAME)

habitat_v6_seasonal <- readRDS(here::here("data/historic_habitat_V6_seasonal/historic_habitat_V6_seasonal.rds"))

niche_current <- readRDS(here::here("data-raw/thermal_niche.rds")) |>
  rename(species = COMNAME, tmin_current = tmin, tmax_current = tmax)

indicator_raw <- readRDS(here::here("data/indicators/perc_suitable_thermal_habitat_seasonally.rds"))

# --- Guard against duplicate years (e.g. 2021 present in both the duPontavice
#     and GLORYS loops of script 01). Keep the last row, which is GLORYS because
#     01 binds historical results first and arrange() is stable.
dups <- indicator_raw |> count(species, year, season) |> filter(n > 1)
if (nrow(dups) > 0) {
  warning("Duplicate species-year-season rows in indicator (years: ",
          paste(unique(dups$year), collapse = ", "),
          "). Keeping the last row of each. Fix upstream in script 01.")
}
indicator <- indicator_raw |>
  group_by(species, year, season) |>
  slice_tail(n = 1) |>
  ungroup() |>
  filter(season == params$season) |>
  select(species, year, perc_within_hist)

# --- Survey strata (with area) ---
Sys.setenv(SHAPE_RESTORE_SHX = "YES")
strata <- sf::st_read("~/Maxwell.Grezlik/Rprojects/READ-PDB-StockEff/gis_files/survey_strata.shp",
                      quiet = TRUE) |>
  sf::st_set_crs(4269) |>
  sf::st_transform(4326) |>
  sf::st_make_valid() |>
  mutate(strata_uid = row_number())
Sys.unsetenv("SHAPE_RESTORE_SHX")

strata_area <- strata |>
  mutate(area_km2 = as.numeric(sf::st_area(sf::st_transform(geometry, 5070))) / 1e6) |>
  sf::st_drop_geometry() |>
  select(strata_uid, area_km2)


# -------------------------------------------------------------------
# 2. Tow-level tables
# -------------------------------------------------------------------

message("Building tow-level presence/absence tables...")

# One row per tow (all tows, regardless of what they caught)
tows <- survdat |>
  group_by(tow_id) |>
  summarise(
    YEAR    = first(YEAR),
    SEASON  = first(SEASON),
    LAT     = first(LAT),
    LON     = first(LON),
    DEPTH   = first(DEPTH),
    BOTTEMP = first(na.omit(BOTTEMP)),
    .groups = "drop"
  )

# Positive catches of managed species, summed over CATCHSEX
catch <- survdat |>
  inner_join(managed_species, by = "SVSPP") |>
  group_by(tow_id, species = COMNAME) |>
  summarise(abundance = sum(ABUNDANCE, na.rm = TRUE), .groups = "drop") |>
  filter(abundance > 0)

# Target-season tows as sf, with stratum assignment
tows_season_sf <- tows |>
  filter(SEASON == params$season) |>
  sf::st_as_sf(coords = c("LON", "LAT"), crs = 4326, remove = FALSE)

tow_strata <- suppressMessages(sf::st_join(tows_season_sf, strata |> select(strata_uid))) |>
  sf::st_drop_geometry() |>
  distinct(tow_id, .keep_all = TRUE) |>
  select(tow_id, strata_uid)

# Species to evaluate: have a footprint for the season AND a niche
eval_species <- intersect(
  sub(paste0("_", params$season, "$"), "",
      grep(paste0("_", params$season, "$"), names(habitat_v6_seasonal), value = TRUE)),
  niche_current$species
)
eval_species <- setdiff(eval_species, "ATLANTIC SALMON")  # excluded (single obs)

# Footprint polygons and areas
footprints <- set_names(eval_species) |>
  map(~ sf::st_transform(habitat_v6_seasonal[[paste0(.x, "_", params$season)]], 4326))

footprint_area <- imap_dfr(footprints, ~ tibble(
  species = .y,
  fp_area_km2 = sum(as.numeric(sf::st_area(sf::st_transform(.x, 5070)))) / 1e6
))

# Every target-season tow inside each species' footprint, with presence/absence
tow_species <- imap_dfr(footprints, function(poly, sp) {
  in_fp <- lengths(suppressMessages(sf::st_intersects(tows_season_sf, poly))) > 0
  tows_season_sf[in_fp, ] |>
    sf::st_drop_geometry() |>
    mutate(species = sp)
}) |>
  left_join(tow_strata, by = "tow_id") |>
  left_join(catch, by = c("tow_id", "species")) |>
  mutate(
    abundance = replace_na(abundance, 0),
    present   = as.integer(abundance > 0)
  )

message("  ", n_distinct(tow_species$species), " species; ",
        nrow(tow_species), " species x tow rows inside footprints.")


# ===================================================================
# PART A — Current validation method (fall-only rebuild) + diagnostics
# ===================================================================

message("PART A: rebuilding the current validation metric...")

# Annual realized area: strata with >= 3 positive stations, / footprint area
pos_season <- catch |>
  inner_join(tows |> filter(SEASON == params$season), by = "tow_id") |>
  filter(species %in% eval_species) |>
  left_join(tow_strata, by = "tow_id") |>
  filter(!is.na(strata_uid))

survey_years <- sort(unique(tows_season_sf$YEAR))

realized_ratio <- pos_season |>
  count(species, YEAR, strata_uid, name = "n_pos") |>
  filter(n_pos >= params$min_obs_per_stratum) |>
  left_join(strata_area, by = "strata_uid") |>
  group_by(species, YEAR) |>
  summarise(realized_km2 = sum(area_km2), .groups = "drop") |>
  right_join(expand_grid(species = eval_species, YEAR = survey_years),
             by = c("species", "YEAR")) |>
  mutate(realized_km2 = replace_na(realized_km2, 0)) |>
  left_join(footprint_area, by = "species") |>
  mutate(ratio_pct = pmin(100, realized_km2 / fp_area_km2 * 100))

# Effort and abundance inside the footprint each year
annual_fp <- tow_species |>
  group_by(species, YEAR) |>
  summarise(
    n_tows          = n(),
    n_pos           = sum(present),
    n_strata        = n_distinct(strata_uid, na.rm = TRUE),
    tows_per_stratum = n_tows / pmax(n_strata, 1),
    mean_abund      = mean(abundance),
    mean_bt         = mean(BOTTEMP, na.rm = TRUE),
    .groups = "drop"
  )

partA <- realized_ratio |>
  inner_join(indicator, by = c("species", "YEAR" = "year")) |>
  inner_join(annual_fp, by = c("species", "YEAR"))

# What explains the current y-axis? Per-species correlations of the ratio with
# the thermal indicator vs. survey effort vs. abundance.
partA_drivers <- partA |>
  group_by(species) |>
  filter(n() >= 10) |>
  summarise(
    `Thermal indicator`           = cor(ratio_pct, perc_within_hist, use = "complete.obs"),
    `Tows per stratum (effort)`   = cor(ratio_pct, tows_per_stratum, use = "complete.obs"),
    `log mean catch (abundance)`  = cor(ratio_pct, log1p(mean_abund), use = "complete.obs"),
    .groups = "drop"
  ) |>
  pivot_longer(-species, names_to = "driver", values_to = "r")

# --- Plot A1: current method, fall-only ---
pA1 <- ggplot(partA, aes(perc_within_hist, ratio_pct)) +
  geom_point(alpha = 0.5, size = 1.2, colour = "grey30") +
  geom_smooth(method = "lm", se = TRUE, colour = "firebrick", linewidth = 0.6) +
  facet_wrap(~species, ncol = 6) +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100)) +
  labs(
    title = "Current validation metric, rebuilt on the fall-only pipeline",
    x = "Thermal indicator (% suitable habitat-days, fall)",
    y = "% of historic footprint with >= 3 positive stations"
  ) +
  theme_bw(base_size = 10) +
  theme(strip.text = element_text(face = "bold", size = 7))

ggsave(file.path(dir_img, "A1_current_method_fall.png"), pA1,
       width = 14, height = 11, dpi = 300, bg = "white")

# --- Plot A2: what drives the current y-axis ---
pA2 <- ggplot(partA_drivers, aes(x = r, y = driver)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_boxplot(outlier.shape = NA, fill = "grey90", width = 0.5) +
  geom_jitter(height = 0.12, alpha = 0.6, size = 1.6) +
  labs(
    title = "What does the current y-axis track?",
    subtitle = "Per-species Pearson r between the % footprint occupied and each candidate driver",
    x = "Correlation (r)", y = NULL
  ) +
  theme_bw(base_size = 11)

ggsave(file.path(dir_img, "A2_drivers_of_current_yaxis.png"), pA2,
       width = 8, height = 4, dpi = 300, bg = "white")


# ===================================================================
# PART B — Is the thermal niche meaningful? (tow-level, out-of-sample)
# ===================================================================

message("PART B: tow-level niche discrimination...")

# --- B0. Re-derive niche from baseline years only ---
pos_all <- catch |>
  inner_join(tows, by = "tow_id") |>
  filter(species %in% eval_species, !is.na(BOTTEMP))

niche_train <- pos_all |>
  filter(YEAR %in% params$train_years,
         params$niche_train_all_seasons | SEASON == params$season) |>
  group_by(species) |>
  summarise(
    tmin_train = unname(quantile(BOTTEMP, params$niche_probs[1])),
    tmax_train = unname(quantile(BOTTEMP, params$niche_probs[2])),
    n_train    = n(),
    .groups = "drop"
  )

niches <- niche_current |>
  filter(species %in% eval_species) |>
  left_join(niche_train, by = "species") |>
  mutate(
    lit_based  = species %in% lit_species,
    # Literature-based bounds are already independent of the survey, so keep them
    tmin_test  = if_else(lit_based, tmin_current, tmin_train),
    tmax_test  = if_else(lit_based, tmax_current, tmax_train)
  )

# How much does the niche move when estimated from baseline years only?
niche_stability <- niches |>
  filter(!lit_based) |>
  transmute(species,
            d_tmin = tmin_train - tmin_current,
            d_tmax = tmax_train - tmax_current)

# Test set: target-season tows in the footprint after the baseline period
test_df <- tow_species |>
  filter(YEAR >= params$test_year_min, !is.na(BOTTEMP)) |>
  left_join(niches |> select(species, tmin_test, tmax_test, tmin_current, tmax_current),
            by = "species") |>
  mutate(
    in_niche         = BOTTEMP >= tmin_test & BOTTEMP <= tmax_test,
    in_niche_current = BOTTEMP >= tmin_current & BOTTEMP <= tmax_current
  )

# --- B1. Classification metrics ---
classify_metrics <- function(present, in_niche) {
  tp <- sum(present == 1 &  in_niche); fn <- sum(present == 1 & !in_niche)
  fp <- sum(present == 0 &  in_niche); tn <- sum(present == 0 & !in_niche)
  sens <- tp / (tp + fn)
  spec <- tn / (tn + fp)
  tibble(
    n_tows      = length(present),
    n_present   = tp + fn,
    sensitivity = sens,
    specificity = spec,
    tss         = sens + spec - 1,
    p_pres_in   = tp / (tp + fp),           # encounter rate in-niche
    p_pres_out  = fn / (fn + tn),           # encounter rate out-of-niche
    odds_ratio  = ((tp + 0.5) * (tn + 0.5)) / ((fp + 0.5) * (fn + 0.5))  # Haldane
  )
}

metrics_oos <- test_df |>
  group_by(species) |>
  filter(sum(present) >= params$min_presences) |>
  summarise(classify_metrics(present, in_niche), .groups = "drop") |>
  mutate(niche = "Baseline-derived (out-of-sample)")

metrics_insample <- tow_species |>
  filter(!is.na(BOTTEMP)) |>
  left_join(niches |> select(species, tmin_current, tmax_current), by = "species") |>
  mutate(in_niche = BOTTEMP >= tmin_current & BOTTEMP <= tmax_current) |>
  group_by(species) |>
  filter(sum(present) >= params$min_presences) |>
  summarise(classify_metrics(present, in_niche), .groups = "drop") |>
  mutate(niche = "Current niche, all years (in-sample)")

metrics_all <- bind_rows(metrics_oos, metrics_insample)

# --- B2. Per-species GLMM: presence ~ in_niche + (1|year) + (1|stratum) ---
fit_species_glmm <- function(d) {
  d <- d |> filter(!is.na(strata_uid)) |>
    mutate(year_f = factor(YEAR), strata_f = factor(strata_uid))
  fit <- tryCatch(
    glmmTMB(present ~ in_niche + (1 | year_f) + (1 | strata_f),
            family = binomial, data = d),
    error = function(e) NULL
  )
  if (is.null(fit)) return(tibble(log_or = NA_real_, se = NA_real_))
  co <- summary(fit)$coefficients$cond
  if (!"in_nicheTRUE" %in% rownames(co)) return(tibble(log_or = NA_real_, se = NA_real_))
  tibble(log_or = co["in_nicheTRUE", "Estimate"], se = co["in_nicheTRUE", "Std. Error"])
}

glmm_oos <- test_df |>
  group_by(species) |>
  filter(sum(present) >= params$min_presences) |>
  group_modify(~ fit_species_glmm(.x)) |>
  ungroup() |>
  mutate(
    or    = exp(log_or),
    or_lo = exp(log_or - 1.96 * se),
    or_hi = exp(log_or + 1.96 * se)
  )

# --- B3. Shifted-window null: does the actual niche beat arbitrary windows? ---
shift_null <- test_df |>
  group_by(species) |>
  filter(sum(present) >= params$min_presences) |>
  group_modify(function(d, key) {
    map_dfr(params$shift_grid, function(s) {
      in_w <- d$BOTTEMP >= d$tmin_test[1] + s & d$BOTTEMP <= d$tmax_test[1] + s
      classify_metrics(d$present, in_w) |> mutate(shift = s)
    })
  }) |>
  ungroup()

shift_summary <- shift_null |>
  group_by(species) |>
  summarise(
    tss_actual    = tss[shift == 0],
    best_shift    = shift[which.max(tss)],
    rank_actual   = rank(-tss, ties.method = "min")[shift == 0],
    n_windows     = n(),
    .groups = "drop"
  )

# --- B4. GAM response curves (descriptive, all target-season years) ---
gam_curves <- tow_species |>
  filter(!is.na(BOTTEMP)) |>
  group_by(species) |>
  filter(sum(present) >= params$min_presences) |>
  group_modify(function(d, key) {
    fit <- tryCatch(
      mgcv::gam(present ~ s(BOTTEMP, k = 6), family = binomial, data = d, method = "REML"),
      error = function(e) NULL
    )
    if (is.null(fit)) return(tibble())
    grid <- tibble(BOTTEMP = seq(quantile(d$BOTTEMP, 0.01), quantile(d$BOTTEMP, 0.99),
                                 length.out = 100))
    pr <- predict(fit, grid, se.fit = TRUE)
    grid |> mutate(
      fit = plogis(pr$fit),
      lo  = plogis(pr$fit - 1.96 * pr$se.fit),
      hi  = plogis(pr$fit + 1.96 * pr$se.fit)
    )
  }) |>
  ungroup()

# --- Plot B1: GAM response curves with niche bounds ---
niche_lines <- niches |>
  filter(species %in% unique(gam_curves$species)) |>
  select(species, tmin_current, tmax_current, tmin_test, tmax_test) |>
  pivot_longer(-species, names_to = c("bound", "which"),
               names_pattern = "(tmin|tmax)_(current|test)", values_to = "temp") |>
  mutate(which = recode(which, current = "Current niche", test = "Baseline (1982–2011) niche"))

pB1 <- ggplot(gam_curves, aes(BOTTEMP, fit)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey85") +
  geom_line(linewidth = 0.7) +
  geom_vline(data = niche_lines, aes(xintercept = temp, linetype = which, colour = which),
             linewidth = 0.5) +
  facet_wrap(~species, ncol = 6, scales = "free") +
  scale_colour_manual(values = c("Current niche" = "firebrick",
                                 "Baseline (1982–2011) niche" = "steelblue")) +
  scale_linetype_manual(values = c("Current niche" = "solid",
                                   "Baseline (1982–2011) niche" = "dashed")) +
  labs(
    title = "Probability of presence vs. bottom temperature inside the fall footprint",
    subtitle = "Binomial GAM, all fall tows; vertical lines are niche bounds",
    x = "Bottom temperature at tow (°C)", y = "P(present)",
    colour = NULL, linetype = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(strip.text = element_text(face = "bold", size = 7), legend.position = "bottom")

ggsave(file.path(dir_img, "B1_niche_response_curves.png"), pB1,
       width = 14, height = 11, dpi = 300, bg = "white")

# --- Plot B2: out-of-sample odds ratios + TSS ---
pB2a <- glmm_oos |>
  filter(!is.na(or)) |>
  mutate(species = fct_reorder(species, log_or)) |>
  ggplot(aes(x = or, y = species)) +
  geom_vline(xintercept = 1, colour = "grey60") +
  geom_pointrange(aes(xmin = or_lo, xmax = or_hi), size = 0.3) +
  scale_x_log10() +
  labs(title = "Odds of presence, in-niche vs out-of-niche",
       subtitle = paste0("GLMM with year & stratum REs; test years ", params$test_year_min, "+"),
       x = "Odds ratio (log scale)", y = NULL) +
  theme_bw(base_size = 10)

pB2b <- metrics_all |>
  mutate(species = factor(species, levels = levels(fct_reorder(glmm_oos$species, glmm_oos$log_or)))) |>
  filter(!is.na(species)) |>
  ggplot(aes(x = tss, y = species, colour = niche, shape = niche)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2) +
  scale_colour_manual(values = c("steelblue", "grey50")) +
  labs(title = "True skill statistic", x = "TSS (sensitivity + specificity − 1)",
       y = NULL, colour = NULL, shape = NULL) +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom", axis.text.y = element_blank())

ggsave(file.path(dir_img, "B2_niche_discrimination_oos.png"), pB2a + pB2b,
       width = 12, height = 8, dpi = 300, bg = "white")

# --- Plot B3: shifted-window null ---
pB3 <- ggplot(shift_null, aes(shift, tss)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "firebrick", linetype = "dashed") +
  geom_line() +
  facet_wrap(~species, ncol = 6) +
  labs(
    title = "Shifted-window null: TSS as the niche window slides along the temperature axis",
    subtitle = "Dashed line = actual (baseline-derived) niche. A peak near 0 means the niche is well located.",
    x = "Window shift (°C)", y = "TSS (test years)"
  ) +
  theme_bw(base_size = 10) +
  theme(strip.text = element_text(face = "bold", size = 7))

ggsave(file.path(dir_img, "B3_shifted_window_null.png"), pB3,
       width = 14, height = 11, dpi = 300, bg = "white")


# ===================================================================
# PART C — Does the annual indicator carry a distributional signal?
# ===================================================================

message("PART C: pooled annual encounter-rate models...")

# Standardize within species relative to the baseline (as in risk scoring)
z_baseline <- function(x, yr, base = params$train_years) {
  mu <- mean(x[yr %in% base], na.rm = TRUE)
  sdv <- sd(x[yr %in% base], na.rm = TRUE)
  (x - mu) / sdv
}

annual_df <- annual_fp |>
  inner_join(indicator, by = c("species", "YEAR" = "year")) |>
  group_by(species) |>
  filter(sum(n_pos) >= params$min_presences, n() >= 15) |>
  mutate(
    ind_z   = z_baseline(perc_within_hist, YEAR),
    abund_z = z_baseline(log1p(mean_abund), YEAR),
    enc     = n_pos / n_tows
  ) |>
  ungroup() |>
  filter(is.finite(ind_z), is.finite(abund_z)) |>
  mutate(
    era     = factor(if_else(YEAR >= params$bigelow_year, "Bigelow", "Albatross")),
    year_f  = factor(YEAR, levels = seq(min(YEAR), max(YEAR))),
    species = factor(species)
  )

# NOTE: abundance here is mean catch/tow inside the footprint, which is partly
# mechanically linked to encounter rate. Swap in an external index (stratified
# mean from survdat or the assessment) when available.

fit_safe <- function(formula, data) {
  tryCatch(glmmTMB(formula, family = binomial, data = data),
           error = function(e) { message("  model failed: ", conditionMessage(e)); NULL })
}

mods <- list(
  C0_indicator_only = fit_safe(
    cbind(n_pos, n_tows - n_pos) ~ ind_z + (1 + ind_z | species), annual_df),
  C1_plus_abund_era = fit_safe(
    cbind(n_pos, n_tows - n_pos) ~ ind_z + abund_z + era + (1 + ind_z | species), annual_df),
  C2_plus_ar1 = fit_safe(
    cbind(n_pos, n_tows - n_pos) ~ ind_z + abund_z + era + (1 + ind_z | species) +
      ar1(year_f + 0 | species), annual_df)
)
mods <- compact(mods)

model_table <- imap_dfr(mods, function(m, nm) {
  co <- summary(m)$coefficients$cond
  tibble(
    model      = nm,
    AIC        = AIC(m),
    beta_ind   = co["ind_z", "Estimate"],
    se_ind     = co["ind_z", "Std. Error"],
    p_ind      = co["ind_z", "Pr(>|z|)"]
  )
})
print(model_table)

# Species-specific slopes from the most complete model that converged
best_mod <- mods[[last(names(mods))]]
species_slopes <- coef(best_mod)$cond$species |>
  rownames_to_column("species") |>
  as_tibble() |>
  select(species, slope = ind_z)

# Simple, assumption-light companion: first-difference correlations
fd_cor <- annual_df |>
  arrange(species, YEAR) |>
  group_by(species) |>
  mutate(
    logit_enc = qlogis((n_pos + 0.5) / (n_tows + 1)),
    consec    = YEAR - lag(YEAR) == 1,
    d_ind     = if_else(consec, ind_z - lag(ind_z), NA_real_),
    d_enc     = if_else(consec, logit_enc - lag(logit_enc), NA_real_)
  ) |>
  summarise(
    r_raw = cor(perc_within_hist, enc, use = "complete.obs"),
    r_fd  = cor(d_ind, d_enc, use = "complete.obs"),
    .groups = "drop"
  )

# --- Plot C1: species slopes ---
pC1 <- species_slopes |>
  mutate(species = fct_reorder(species, slope)) |>
  ggplot(aes(slope, species)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_vline(xintercept = fixef(best_mod)$cond["ind_z"], colour = "steelblue",
             linetype = "dashed") +
  geom_point(size = 2) +
  labs(
    title = "Effect of thermal indicator on within-footprint encounter rate",
    subtitle = paste0("Species-level slopes (log-odds per baseline SD) from ",
                      last(names(mods)), "; dashed = pooled effect"),
    x = "Slope on indicator z-score", y = NULL
  ) +
  theme_bw(base_size = 10)

ggsave(file.path(dir_img, "C1_encounter_rate_species_slopes.png"), pC1,
       width = 8, height = 8, dpi = 300, bg = "white")

# --- Plot C2: raw vs first-difference correlations ---
pC2 <- fd_cor |>
  pivot_longer(c(r_raw, r_fd), names_to = "type", values_to = "r") |>
  mutate(type = recode(type, r_raw = "Raw levels", r_fd = "First differences")) |>
  ggplot(aes(r, fct_reorder(species, r), colour = type)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2) +
  scale_colour_manual(values = c("Raw levels" = "grey50", "First differences" = "firebrick")) +
  labs(
    title = "Indicator vs encounter rate: raw vs first-differenced correlation",
    subtitle = "Differencing removes shared trends that inflate or mask raw correlations",
    x = "Pearson r", y = NULL, colour = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom")

ggsave(file.path(dir_img, "C2_raw_vs_first_difference_r.png"), pC2,
       width = 8, height = 8, dpi = 300, bg = "white")


# -------------------------------------------------------------------
# 3. Save results
# -------------------------------------------------------------------

results <- list(
  params           = params,
  niches           = niches,
  niche_stability  = niche_stability,
  partA            = partA,
  partA_drivers    = partA_drivers,
  metrics_all      = metrics_all,
  glmm_oos         = glmm_oos,
  shift_null       = shift_null,
  shift_summary    = shift_summary,
  annual_df        = annual_df,
  model_table      = model_table,
  species_slopes   = species_slopes,
  fd_cor           = fd_cor
)

saveRDS(results, file.path(dir_dat, "validation_exploration_results.rds"))
message("Done. Figures in ", dir_img, "; results in ", dir_dat)