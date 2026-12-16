# R/check_glorys_erddap_overlap.R
#
# Purpose: Check whether the switch from the du Pontavice (ERDDAP) product to
#          GLORYS12v1 in 2021 changes the indicator. Both products are scored
#          over the years they overlap (default 1993-2020), using the same
#          footprints, common temperature domain and niches as 02.
#
# Logic:   1. For each overlap year, S and the area-weighted mean fall bottom
#             temperature (BT) over each footprint, from both products.
#          2. Differences (GLORYS - ERDDAP) by species and by year: mean bias,
#             SD, RMSE, correlation. Mean BT isolates the temperature bias from
#             threshold effects in S.
#          3. Risk-score agreement over the overlap (same 1982-2011 baseline,
#             taken from the ERDDAP-based indicator, SD floor as in 03).
#          4. Sensitivity: 2021-2025 scores after removing each species' mean
#             overlap bias from the GLORYS-based S.
#
# Output (data/validation/):
#   CSV : overlap_species_year.csv, overlap_by_species.csv, overlap_by_year.csv,
#         overlap_score_agreement.csv, glorys_bias_adjusted_scores.csv
#   PNG : images/validation/overlap_S_difference_by_species.png
#         images/validation/overlap_bias_by_year.png
#         images/validation/overlap_timeseries_all_species.png
#
# Run after 02 and 03. The GLORYS part reads ~91 daily files per year
# (~2,500 files for 1993-2020) through the local cache, so it is slow the
# first time; finished years are saved and skipped if the script is re-run.
#
# Dependencies: tidyverse, sf, terra, exactextractr, here

library(tidyverse)
library(sf)
library(terra)
library(exactextractr)
library(here)

source(here::here("R/utils_config.R"))
source(here::here("R/utils_pipeline.R"))

overlap_years <- 1993:params$erddap_last_year     # GLORYS12v1 starts in 1993
adjust_years  <- (params$erddap_last_year + 1):2025

dir_val  <- ensure_dir(here::here("data/validation"))
dir_img  <- ensure_dir(paths$images_dir, "validation")
resume_f <- file.path(dir_val, "overlap_glorys_partial.rds")

pal_src <- c("ERDDAP (du Pontavice)" = "#0072B2", "GLORYS" = "#E69F00")   # Okabe-Ito


# -------------------------------------------------------------------
# 1. Inputs (as in 02)
# -------------------------------------------------------------------

footprints <- readRDS(paths$habitat)
niche      <- readRDS(paths$niche) |> filter(included)
adequate   <- names(keep(footprints, ~ isTRUE(.x$adequate_footprint)))
species_list <- sort(intersect(adequate, niche$COMNAME))

erddap_first  <- terra::rast(paths$bt_erddap, lyrs = 1)
erddap_domain <- terra::ifel(is.na(erddap_first), NA, 1) |>
  terra::as.polygons() |> sf::st_as_sf() |> sf::st_union() |> sf::st_make_valid()

footprints_scored <- imap(footprints[species_list], function(p, sp) {
  clipped <- suppressWarnings(sf::st_intersection(sf::st_geometry(p), erddap_domain))
  sf::st_sf(geometry = sf::st_union(clipped))
})
footprint_ext <- map(footprints_scored, function(p) terra::ext(terra::vect(p)))

fall_layers <- function(r, year) {
  t <- terra::time(r)
  idx <- which(as.integer(format(t, "%Y")) == year &
                 as.integer(format(t, "%m")) %in% params$season_months)
  if (length(idx) == 0) return(NULL)
  r[[idx]]
}

# Same calculation as 02, plus the area-weighted mean bottom temperature
calc_fall <- function(bt_fall, year, bt_source) {
  n_days <- terra::nlyr(bt_fall)
  names(bt_fall) <- paste0("d", seq_len(n_days))
  map_dfr(species_list, function(sp) {
    th <- niche[niche$COMNAME == sp, ]
    ex <- exactextractr::exact_extract(
      terra::crop(bt_fall, footprint_ext[[sp]], snap = "out"),
      footprints_scored[[sp]], include_area = TRUE, progress = FALSE
    )[[1]]
    temps    <- as.matrix(ex[, setdiff(names(ex), c("coverage_fraction", "area")), drop = FALSE])
    w        <- ex$coverage_fraction * ex$area
    has_temp <- !is.na(temps)
    total_w  <- sum(w * rowSums(has_temp))
    tibble(
      species = sp, year = year, bt_source = bt_source, n_days = n_days,
      S       = if (total_w > 0) 100 * sum(w * rowSums(has_temp & temps >= th$tmin & temps <= th$tmax)) / total_w else NA_real_,
      mean_bt = if (total_w > 0) sum(w * rowSums(temps, na.rm = TRUE)) / total_w else NA_real_
    )
  })
}


# -------------------------------------------------------------------
# 2. ERDDAP over the overlap
# -------------------------------------------------------------------

message("ERDDAP: ", min(overlap_years), "-", max(overlap_years))
bt_all <- terra::rast(paths$bt_erddap)
res_erddap <- map_dfr(overlap_years, function(yr) {
  b <- fall_layers(bt_all, yr)
  if (is.null(b)) return(NULL)
  message("  ", yr)
  calc_fall(b, yr, "ERDDAP (du Pontavice)")
})


# -------------------------------------------------------------------
# 3. GLORYS over the overlap (resumable)
# -------------------------------------------------------------------

glorys_index <- index_glorys(paths$bt_glorys_dir, params$glorys_pattern) |>
  mutate(year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m"))) |>
  filter(year %in% overlap_years, month %in% params$season_months)

g_years <- sort(unique(glorys_index$year))
message("GLORYS: ", if (length(g_years)) paste(range(g_years), collapse = "-") else "none",
        " (", nrow(glorys_index), " files)")
if (!length(g_years)) stop("No GLORYS files found for the overlap years in ", paths$bt_glorys_dir)

res_glorys <- if (file.exists(resume_f)) readRDS(resume_f) else tibble()
for (yr in setdiff(g_years, unique(res_glorys$year))) {
  files <- cache_glorys(unique(glorys_index$file[glorys_index$year == yr]), paths$glorys_cache)
  b <- fall_layers(read_glorys(files, params$glorys_var), yr)
  if (is.null(b)) next
  dup <- duplicated(terra::time(b))
  if (any(dup)) b <- b[[which(!dup)]]
  message("  ", yr, " (", terra::nlyr(b), " days)")
  res_glorys <- bind_rows(res_glorys, calc_fall(b, yr, "GLORYS"))
  saveRDS(res_glorys, resume_f)                       # resume point
}


# -------------------------------------------------------------------
# 4. Differences
# -------------------------------------------------------------------

paired <- inner_join(
  res_erddap |> select(species, year, S_erddap = S, bt_erddap = mean_bt, days_erddap = n_days),
  res_glorys |> select(species, year, S_glorys = S, bt_glorys = mean_bt, days_glorys = n_days),
  by = c("species", "year")
) |>
  mutate(dS = S_glorys - S_erddap, dBT = bt_glorys - bt_erddap)

incomplete <- paired |> filter(days_erddap < params$season_days | days_glorys < params$season_days) |>
  distinct(year, days_erddap, days_glorys)
if (nrow(incomplete)) { message("Incomplete falls dropped:"); print(incomplete) }
paired <- paired |> filter(days_erddap >= params$season_days, days_glorys >= params$season_days)
write_csv(paired, file.path(dir_val, "overlap_species_year.csv"))

by_species <- paired |>
  group_by(species) |>
  summarise(
    n_years   = n(),
    bias_S    = mean(dS),  sd_dS = sd(dS), rmse_S = sqrt(mean(dS^2)),
    r_S       = cor(S_erddap, S_glorys),
    bias_BT   = mean(dBT), rmse_BT = sqrt(mean(dBT^2)),
    r_BT      = cor(bt_erddap, bt_glorys),
    # Does the bias change over the overlap? (slope of dS per decade)
    dS_trend_per_decade = 10 * coef(lm(dS ~ year))[2],
    .groups = "drop"
  ) |>
  arrange(bias_S)
write_csv(by_species, file.path(dir_val, "overlap_by_species.csv"))

by_year <- paired |>
  group_by(year) |>
  summarise(median_dS = median(dS), q25_dS = quantile(dS, 0.25), q75_dS = quantile(dS, 0.75),
            mean_dBT = mean(dBT), .groups = "drop")
write_csv(by_year, file.path(dir_val, "overlap_by_year.csv"))


# -------------------------------------------------------------------
# 5. Score agreement over the overlap (ERDDAP-based baseline)
# -------------------------------------------------------------------

baseline <- readRDS(paths$indicator) |>
  filter(species %in% species_list, year %in% params$baseline_years,
         n_days >= params$season_days, !is.na(perc_suitable)) |>
  group_by(species) |>
  summarise(base_mean = mean(perc_suitable),
            sd_used   = pmax(sd(perc_suitable), params$min_baseline_sd), .groups = "drop")

score_agree <- paired |>
  left_join(baseline, by = "species") |>
  mutate(score_erddap = z_to_risk_score((S_erddap - base_mean) / sd_used),
         score_glorys = z_to_risk_score((S_glorys - base_mean) / sd_used),
         d_score      = score_glorys - score_erddap)
write_csv(score_agree, file.path(dir_val, "overlap_score_agreement.csv"))


# -------------------------------------------------------------------
# 6. Sensitivity: 2021-2025 with each species' overlap bias removed
# -------------------------------------------------------------------

adjusted <- readRDS(paths$indicator) |>
  filter(species %in% species_list, year %in% adjust_years, n_days >= params$season_days) |>
  left_join(select(by_species, species, bias_S), by = "species") |>
  left_join(baseline, by = "species") |>
  mutate(S_adjusted     = pmin(100, pmax(0, perc_suitable - bias_S)),
         score_original = z_to_risk_score((perc_suitable - base_mean) / sd_used),
         score_adjusted = z_to_risk_score((S_adjusted   - base_mean) / sd_used)) |>
  select(species, year, perc_suitable, bias_S, S_adjusted, score_original, score_adjusted)
write_csv(adjusted, file.path(dir_val, "glorys_bias_adjusted_scores.csv"))


# -------------------------------------------------------------------
# 7. Figures (colour-blind safe)
# -------------------------------------------------------------------

sp_order <- by_species$species
p1 <- paired |>
  mutate(species = factor(species_label(species), levels = species_label(sp_order))) |>
  ggplot(aes(dS, species)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_boxplot(fill = "#E69F00", alpha = 0.5, outlier.size = 0.8) +
  labs(title = paste0("GLORYS minus ERDDAP suitability, ", min(paired$year), "-", max(paired$year)),
       x = "Difference in suitable habitat (percentage points)", y = NULL) +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_img, "overlap_S_difference_by_species.png"), p1, width = 8, height = 9, dpi = 300, bg = "white")

p2 <- ggplot(by_year, aes(year, median_dS)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_ribbon(aes(ymin = q25_dS, ymax = q75_dS), fill = "#E69F00", alpha = 0.3) +
  geom_line(colour = "#E69F00", linewidth = 0.8) +
  labs(title = "Median GLORYS - ERDDAP difference across species (ribbon = IQR)",
       x = NULL, y = "Difference (percentage points)") +
  theme_minimal(base_size = 11)
ggsave(file.path(dir_img, "overlap_bias_by_year.png"), p2, width = 8, height = 4, dpi = 300, bg = "white")

p3 <- bind_rows(
  readRDS(paths$indicator) |> filter(species %in% species_list, n_days >= params$season_days, year >= 1985) |>
    transmute(species, year, S = perc_suitable, bt_source),
  res_glorys |> filter(year %in% paired$year) |> transmute(species, year, S, bt_source = "GLORYS")
) |>
  mutate(bt_source = if_else(bt_source == "GLORYS", "GLORYS", "ERDDAP (du Pontavice)")) |>
  ggplot(aes(year, S, colour = bt_source)) +
  geom_vline(xintercept = params$erddap_last_year + 0.5, linetype = "dotted") +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values = pal_src, name = NULL) +
  facet_wrap(~species, ncol = 6, labeller = as_labeller(species_label)) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(title = "Fall thermal suitability from both products (dotted line = product switch in the indicator)",
       x = NULL, y = "Suitable habitat (%)") +
  theme_minimal(base_size = 8) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold"))
ggsave(file.path(dir_img, "overlap_timeseries_all_species.png"), p3, width = 15, height = 12, dpi = 300, bg = "white")


# -------------------------------------------------------------------
# 8. Console summary
# -------------------------------------------------------------------

cat("\n==== GLORYS vs ERDDAP over", min(paired$year), "-", max(paired$year),
    "(", n_distinct(paired$species), "species ) ====\n")
cat("Suitability (GLORYS - ERDDAP), percentage points:\n")
cat("  median species bias:", round(median(by_species$bias_S), 2),
    "| range", paste(round(range(by_species$bias_S), 1), collapse = " to "), "\n")
cat("  species with |bias| > 3 pts:", sum(abs(by_species$bias_S) > 3), "\n")
cat("  median correlation (r):", round(median(by_species$r_S), 2), "\n")
cat("Mean fall bottom temperature (GLORYS - ERDDAP), degC:\n")
cat("  median species bias:", round(median(by_species$bias_BT), 2),
    "| range", paste(round(range(by_species$bias_BT), 2), collapse = " to "), "\n")
cat("  median correlation (r):", round(median(by_species$r_BT), 2), "\n")

cat("\nBy species (sorted by suitability bias):\n")
print(by_species |> mutate(across(where(is.double), ~ round(.x, 2))), n = Inf, width = Inf)

cat("\nBy year:\n")
print(by_year |> mutate(across(where(is.double), ~ round(.x, 2))), n = Inf)

cat("\nRisk-score agreement over the overlap:\n")
cat("  identical:", round(100 * mean(score_agree$d_score == 0), 1), "%",
    "| within +/-1:", round(100 * mean(abs(score_agree$d_score) <= 1), 1), "%",
    "| mean difference:", round(mean(score_agree$d_score), 2), "\n")
print(count(score_agree, d_score) |> mutate(pct = round(100 * n / sum(n), 1)))

cat("\nSensitivity: 2021-2025 scores with species-specific overlap bias removed\n")
adjusted |>
  group_by(year) |>
  summarise(mean_score_original = round(mean(score_original), 2),
            mean_score_adjusted = round(mean(score_adjusted), 2),
            n_ge2_original = sum(score_original >= 2),
            n_ge2_adjusted = sum(score_adjusted >= 2), .groups = "drop") |>
  print()

message("\nOutputs: ", dir_val, " and ", dir_img)