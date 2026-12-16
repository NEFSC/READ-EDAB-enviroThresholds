# R/06_validate_indicator.R
#
# Purpose: Compare the modelled fall thermal suitability indicator S with two
#          independent measures from the fall surveys (manuscript Section 2.5).
#          Replaces the Figure 6 candidates in plot_Grezlik_etal_2027.R, which
#          were built on the old (V6, fall-only) pipeline.
#
#   1. Observed suitability (S_obs): of all fall tows inside the species'
#      footprint, the percentage whose in situ (CTD) bottom temperature was
#      inside the species' niche. Same question as S, answered with point
#      observations instead of the model: checks the temperature input.
#   2. Within-footprint encounter rate (E): of all fall tows inside the
#      footprint, the percentage that caught the species. Checks whether
#      thermal suitability is reflected in where the species is caught.
#      (Former candidate 6D; restricting to the footprint avoids diluting the
#      rate with tows outside the species' range.)
#
#   "Inside the footprint" = the tow's survey stratum is one of the
#   footprint's strata, matching how footprints are built in 01.
#   Both surveys (NEFSC + MassDMF) are used, as in 00-01.
#
# Output (data/validation/):
#   CSV : validation_species_year.csv   (S, S_obs, E, tow counts by species-year)
#   CSV : validation_by_species.csv     (correlations, n years)
#   PNG : images/validation/validation_correlations.png   (summary, candidate main figure)
#         images/validation/validation_Sobs_scatter.png
#         images/validation/validation_encounter_scatter.png
#
# Runs on the container (needs the survey data). Reads the committed niche,
# footprint and indicator files; no bottom temperature files needed.
#
# Dependencies: tidyverse, sf, here

library(tidyverse)
library(sf)
library(here)

source(here::here("R/utils_config.R"))
source(here::here("R/utils_pipeline.R"))

min_tows_year <- 10        # species-years with fewer footprint tows are dropped

dir_val <- ensure_dir(here::here("data/validation"))
dir_img <- ensure_dir(paths$images_dir, "validation")

pal <- c(S_obs = "#0072B2", E = "#E69F00")     # Okabe-Ito
metric_names <- c(S_obs = "Observed suitability (CTD)", E = "Encounter rate in footprint")


# -------------------------------------------------------------------
# 1. Inputs
# -------------------------------------------------------------------

niche      <- readRDS(paths$niche) |> filter(included)
footprints <- readRDS(paths$habitat)
adequate   <- names(keep(footprints, ~ isTRUE(.x$adequate_footprint)))
species_list <- sort(intersect(adequate, niche$COMNAME))

indicator <- readRDS(paths$indicator) |>
  filter(species %in% species_list, n_days >= params$season_days, !is.na(perc_suitable)) |>
  select(species, year, S = perc_suitable)

# All fall tows (positive or not), one row per tow, from both surveys
standardize <- function(df, survey) {
  df |>
    as_tibble() |>
    transmute(
      SURVEY  = survey,
      CRUISE6 = as.character(CRUISE6), STATION = as.character(STATION), TOW = as.character(TOW),
      YEAR    = as.integer(as.character(YEAR)),
      SEASON  = toupper(as.character(SEASON)),
      LAT = as.numeric(LAT), LON = as.numeric(LON),
      BOTTEMP = as.numeric(BOTTEMP),
      SVSPP   = as.integer(as.character(SVSPP)),
      ABUNDANCE = as.numeric(ABUNDANCE)
    )
}

survey <- bind_rows(
  standardize(readRDS(path.expand(paths$survdat))$survdat, "NEFSC"),
  standardize(readRDS(path.expand(paths$inshore))$survdat, "MassDMF")
) |>
  filter(SEASON == params$season, !is.na(LAT), !is.na(LON), !is.na(YEAR)) |>
  mutate(tow_id = paste(SURVEY, CRUISE6, STATION, TOW, sep = "_"))

strata <- load_strata(paths)

tows <- survey |>
  distinct(tow_id, SURVEY, YEAR, LAT, LON, BOTTEMP) |>
  distinct(tow_id, .keep_all = TRUE) |>
  st_as_sf(coords = c("LON", "LAT"), crs = 4326, remove = FALSE) |>
  st_join(strata["strata_uid"]) |>
  st_drop_geometry() |>
  distinct(tow_id, .keep_all = TRUE) |>
  filter(!is.na(strata_uid))

managed <- load_managed_species(paths, params) |> select(SVSPP, COMNAME)
positives <- survey |>
  filter(ABUNDANCE > 0) |>
  inner_join(managed, by = "SVSPP") |>
  distinct(COMNAME, tow_id)

message(nrow(tows), " fall tows inside survey strata (",
        sum(!is.na(tows$BOTTEMP)), " with bottom temperature).")


# -------------------------------------------------------------------
# 2. Observed suitability and encounter rate by species-year
# -------------------------------------------------------------------

obs <- map_dfr(species_list, function(sp) {
  fp_strata <- footprints[[sp]]$strata_uids[[1]]
  th        <- niche[niche$COMNAME == sp, ]
  pos_ids   <- positives$tow_id[positives$COMNAME == sp]
  
  tows |>
    filter(strata_uid %in% fp_strata) |>
    group_by(year = YEAR) |>
    summarise(
      n_tows      = n(),
      n_tows_temp = sum(!is.na(BOTTEMP)),
      S_obs = if (n_tows_temp > 0)
        100 * mean(BOTTEMP[!is.na(BOTTEMP)] >= th$tmin & BOTTEMP[!is.na(BOTTEMP)] <= th$tmax) else NA_real_,
      n_pos = sum(tow_id %in% pos_ids),
      E     = 100 * n_pos / n_tows,
      .groups = "drop"
    ) |>
    mutate(species = sp, .before = 1)
})

val <- obs |>
  inner_join(indicator, by = c("species", "year")) |>
  mutate(
    S_obs = if_else(n_tows_temp >= min_tows_year, S_obs, NA_real_),
    E     = if_else(n_tows      >= min_tows_year, E,     NA_real_)
  )
write_csv(val, file.path(dir_val, "validation_species_year.csv"))


# -------------------------------------------------------------------
# 3. Correlations by species
# -------------------------------------------------------------------

cor_test <- function(x, y) {
  ok <- complete.cases(x, y)
  if (sum(ok) < 5 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(tibble(r = NA_real_, p = NA_real_, n = sum(ok)))
  ct <- cor.test(x[ok], y[ok])
  tibble(r = unname(ct$estimate), p = ct$p.value, n = sum(ok))
}

by_species <- val |>
  group_by(species) |>
  group_modify(~ bind_rows(
    cor_test(.x$S, .x$S_obs) |> mutate(metric = "S_obs"),
    cor_test(.x$S, .x$E)     |> mutate(metric = "E")
  )) |>
  ungroup() |>
  left_join(distinct(niche, species = COMNAME, manager), by = "species")
write_csv(by_species, file.path(dir_val, "validation_by_species.csv"))


# -------------------------------------------------------------------
# 4. Figures (colour-blind safe)
# -------------------------------------------------------------------

# Summary: r per species for both measures (candidate main-text figure)
sp_order <- by_species |> filter(metric == "S_obs") |> arrange(r) |> pull(species)
p_sum <- by_species |>
  mutate(species = factor(species_label(species), levels = species_label(sp_order)),
         sig = if_else(!is.na(p) & p < 0.05, "p < 0.05", "p ≥ 0.05")) |>
  ggplot(aes(r, species, colour = metric, shape = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(size = 2.4) +
  scale_colour_manual(values = pal, labels = metric_names, name = NULL) +
  scale_shape_manual(values = c("p < 0.05" = 16, "p ≥ 0.05" = 1), name = NULL) +
  scale_x_continuous(limits = c(-1, 1)) +
  labs(x = "Correlation with modelled suitability (Pearson r)", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", legend.box = "vertical", panel.grid.major.y = element_blank())
ggsave(file.path(dir_img, "validation_correlations.png"), p_sum, width = 7, height = 8.5, dpi = 300, bg = "white")

scatter <- function(yvar, ylab, file, col) {
  lab <- by_species |> filter(metric == yvar) |>
    transmute(species, label = if_else(is.na(r), "", sprintf("r = %.2f", r)))
  d <- val |> filter(!is.na(.data[[yvar]]))
  p <- ggplot(d, aes(S, .data[[yvar]])) +
    geom_point(alpha = 0.5, size = 1) +
    geom_smooth(method = "lm", se = FALSE, colour = col, linewidth = 0.7, formula = y ~ x) +
    geom_text(data = lab, aes(x = -Inf, y = Inf, label = label), hjust = -0.1, vjust = 1.3, size = 2.8) +
    facet_wrap(~species, scales = "free", ncol = 6, labeller = as_labeller(species_label)) +
    labs(x = "Modelled suitability S (% of footprint cell-days)", y = ylab) +
    theme_minimal(base_size = 8) +
    theme(strip.text = element_text(face = "bold"))
  ggsave(file.path(dir_img, file), p, width = 14, height = 12, dpi = 300, bg = "white")
}
scatter("S_obs", "Observed suitability (% of footprint tows with in situ BT in niche)",
        "validation_Sobs_scatter.png", pal[["S_obs"]])
scatter("E", "Encounter rate (% of footprint tows with the species)",
        "validation_encounter_scatter.png", pal[["E"]])


# -------------------------------------------------------------------
# 5. Console summary
# -------------------------------------------------------------------

summ <- by_species |>
  group_by(metric) |>
  summarise(
    n_species   = sum(!is.na(r)),
    median_r    = round(median(r, na.rm = TRUE), 2),
    min_r       = round(min(r, na.rm = TRUE), 2),
    max_r       = round(max(r, na.rm = TRUE), 2),
    n_sig_pos   = sum(r > 0 & p < 0.05, na.rm = TRUE),
    n_sig_neg   = sum(r < 0 & p < 0.05, na.rm = TRUE),
    median_years = median(n),
    .groups = "drop"
  ) |>
  mutate(metric = metric_names[metric])

cat("\n==== Validation of modelled suitability (fall surveys, >=", min_tows_year, "footprint tows per year) ====\n")
print(summ, width = Inf)

cat("\nNEFMC and jointly managed species only:\n")
by_species |>
  filter(manager %in% c("NEFMC", "JOINT")) |>
  group_by(metric) |>
  summarise(n_species = sum(!is.na(r)), median_r = round(median(r, na.rm = TRUE), 2),
            n_sig_pos = sum(r > 0 & p < 0.05, na.rm = TRUE), .groups = "drop") |>
  mutate(metric = metric_names[metric]) |>
  print()

cat("\nBy species:\n")
by_species |>
  select(species, manager, metric, r, p, n) |>
  pivot_wider(names_from = metric, values_from = c(r, p, n)) |>
  mutate(across(where(is.double), ~ round(.x, 3))) |>
  arrange(r_S_obs) |>
  print(n = Inf, width = Inf)

cat("\nSurvey years with no species meeting the tow minimum:\n")
print(setdiff(sort(unique(indicator$year[indicator$year >= 1963])),
              unique(val$year[!is.na(val$S_obs)])))

message("\nOutputs: ", dir_val, " and ", dir_img)