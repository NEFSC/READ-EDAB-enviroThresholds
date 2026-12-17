# R/sensitivity_niche_season.R
#
# Purpose: Compare the main analysis (niches from spring + fall tows) with the
#          sensitivity run using niches from fall tows only (manuscript
#          Sections 2.1.2 and 3.2; Figure 6).
#
# Run after the fall-only variant of 00, 02 and 03:
#   Sys.setenv(THERMAL_VARIANT = "fall_niche")
#   source 00, 02, 03
#   Sys.unsetenv("THERMAL_VARIANT")
# Then run this script in the normal (unset) state.
#
# Output:
#   CSV : data/sensitivity/fall_niche/niche_season_comparison.csv
#   PNG : images/sensitivity/fall_niche/Fig6_niche_season.png
#         images/sensitivity/fall_niche/niche_season_median_timeseries.png
#
# Dependencies: tidyverse, patchwork, here

library(tidyverse)
library(patchwork)
library(here)

Sys.unsetenv("THERMAL_VARIANT")          # always read the main paths here
source(here::here("R/utils_config.R"))
source(here::here("R/utils_pipeline.R"))

out_dir <- ensure_dir(dirname(paths_fall_niche$indicator))
img_dir <- ensure_dir(paths_fall_niche$images_dir)

def_lab <- c(main = "Spring + fall tows", fall = "Fall tows only")
pal     <- c("Spring + fall tows" = "#0072B2", "Fall tows only" = "#E69F00")   # Okabe-Ito

base_yrs <- params$baseline_years


# -------------------------------------------------------------------
# 1. Inputs
# -------------------------------------------------------------------

footprints <- readRDS(paths$habitat)
adequate   <- names(keep(footprints, ~ isTRUE(.x$adequate_footprint)))

niche <- bind_rows(
  readRDS(paths$niche)            |> mutate(def = "main"),
  readRDS(paths_fall_niche$niche) |> mutate(def = "fall")
) |>
  filter(COMNAME %in% adequate) |>
  select(def, species = COMNAME, manager, n_tows, tmin, tmax, included) |>
  mutate(width = tmax - tmin)

# Species scored under both definitions
species_list <- niche |> group_by(species) |> filter(all(included), n() == 2) |> pull(species) |> unique() |> sort()
dropped <- setdiff(unique(niche$species), species_list)
if (length(dropped)) message("Not scored under both definitions: ", paste(dropped, collapse = ", "))

read_ind <- function(f, d) {
  readRDS(f) |>
    filter(species %in% species_list, n_days >= params$season_days, !is.na(perc_suitable)) |>
    transmute(def = d, species, year, S = perc_suitable)
}
ind <- bind_rows(read_ind(paths$indicator, "main"), read_ind(paths_fall_niche$indicator, "fall"))

read_scores <- function(dir, d) {
  readRDS(file.path(dir, "risk_scores_hindcast_fall.rds")) |>
    filter(species %in% species_list) |>
    transmute(def = d, species, year, period = as.character(period), score = risk_score)
}
scores <- bind_rows(read_scores(paths$scoring_dir, "main"), read_scores(paths_fall_niche$scoring_dir, "fall"))


# -------------------------------------------------------------------
# 2. Comparisons
# -------------------------------------------------------------------

slope_decade <- function(y, x) {
  m <- summary(lm(y ~ x))$coefficients
  c(10 * m["x", "Estimate"], m["x", "Pr(>|t|)"])
}

by_sp <- ind |>
  group_by(def, species) |>
  summarise(
    mean_baseline = mean(S[year %in% base_yrs]),
    mean_post     = mean(S[year > max(base_yrs)]),
    change_post   = mean_post - mean_baseline,
    trend_per_decade = slope_decade(S[year >= min(base_yrs)], year[year >= min(base_yrs)])[1],
    trend_p          = slope_decade(S[year >= min(base_yrs)], year[year >= min(base_yrs)])[2],
    .groups = "drop"
  )

term_yr <- max(scores$year)
terminal <- scores |>
  filter(year %in% (term_yr - 2):term_yr) |>
  group_by(def, species) |>
  summarise(score_3yr = round(mean(score)), .groups = "drop")

comparison <- niche |>
  select(def, species, manager, tmin, tmax, width) |>
  inner_join(by_sp, by = c("def", "species")) |>
  left_join(terminal, by = c("def", "species")) |>
  pivot_wider(names_from = def, values_from = c(tmin, tmax, width, mean_baseline, mean_post,
                                                change_post, trend_per_decade, trend_p, score_3yr)) |>
  arrange(change_post_main)
write_csv(comparison, file.path(out_dir, "niche_season_comparison.csv"))


# -------------------------------------------------------------------
# 3. Figure 6
# -------------------------------------------------------------------

sp_levels <- species_label(comparison$species)

# (a) Niche ranges
pa <- niche |>
  filter(species %in% species_list) |>
  mutate(species = factor(species_label(species), levels = sp_levels),
         def = def_lab[def],
         y = as.numeric(species) + if_else(def == def_lab["main"], 0.18, -0.18)) |>
  ggplot() +
  geom_segment(aes(x = tmin, xend = tmax, y = y, yend = y, colour = def), linewidth = 1.6) +
  scale_y_continuous(breaks = seq_along(sp_levels), labels = sp_levels, expand = c(0.01, 0.01)) +
  scale_colour_manual(values = pal, name = "Niche estimated from") +
  labs(x = "Thermal niche (\u00B0C, 10th\u201390th percentile)", y = NULL, title = "(a)") +
  theme_minimal(base_size = 9) +
  theme(panel.grid.major.y = element_blank(), legend.position = "top")

# (b) Post-baseline change in suitability
pb <- by_sp |>
  mutate(species = factor(species_label(species), levels = sp_levels), def = def_lab[def]) |>
  ggplot(aes(change_post, species)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_line(aes(group = species), colour = "grey75") +
  geom_point(aes(colour = def), size = 2.2) +
  scale_colour_manual(values = pal, name = "Niche estimated from") +
  labs(x = paste0("Change in mean suitability, ", max(base_yrs) + 1, "\u2013", term_yr,
                  " vs ", min(base_yrs), "\u2013", max(base_yrs), " (percentage points)"),
       y = NULL, title = "(b)") +
  theme_minimal(base_size = 9) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_blank(), legend.position = "top")

fig6 <- (pa | pb) + plot_layout(guides = "collect") & theme(legend.position = "top")
ggsave(file.path(img_dir, "Fig6_niche_season.png"), fig6, width = 10, height = 9, dpi = 300, bg = "white")

# Supplementary: cross-species median suitability under both definitions
ps <- ind |>
  group_by(def, year) |>
  summarise(med = median(S), q25 = quantile(S, 0.25), q75 = quantile(S, 0.75), .groups = "drop") |>
  mutate(def = def_lab[def]) |>
  ggplot(aes(year, med, colour = def, fill = def)) +
  annotate("rect", xmin = min(base_yrs) - 0.5, xmax = max(base_yrs) + 0.5, ymin = -Inf, ymax = Inf, fill = "grey93") +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal, name = "Niche estimated from") +
  scale_fill_manual(values = pal, name = "Niche estimated from") +
  labs(x = NULL, y = "Suitable fall thermal habitat (%), median across species") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top")
ggsave(file.path(img_dir, "niche_season_median_timeseries.png"), ps, width = 9, height = 4.5, dpi = 300, bg = "white")


# -------------------------------------------------------------------
# 4. Console summary (numbers for Results 3.2)
# -------------------------------------------------------------------

cat("\n==== Niche definition comparison (", length(species_list), "species ) ====\n")

cat("\nNiche limits and widths (median across species):\n")
niche |> filter(species %in% species_list) |>
  group_by(def = def_lab[def]) |>
  summarise(median_tmin = round(median(tmin), 2), median_tmax = round(median(tmax), 2),
            median_width = round(median(width), 2), .groups = "drop") |> print()
cat("Fall-only minus spring+fall (median across species): tmin",
    round(median(comparison$tmin_fall - comparison$tmin_main), 2), "| tmax",
    round(median(comparison$tmax_fall - comparison$tmax_main), 2), "| width",
    round(median(comparison$width_fall - comparison$width_main), 2), "degC\n")
cat("Species with a warmer fall-only upper limit:", sum(comparison$tmax_fall > comparison$tmax_main), "\n")

cat("\nSuitability, post-baseline vs baseline:\n")
by_sp |>
  group_by(def = def_lab[def]) |>
  summarise(n_lower_post = sum(change_post < 0), n_higher_post = sum(change_post > 0),
            median_change = round(median(change_post), 1),
            n_sig_decline = sum(trend_p < 0.05 & trend_per_decade < 0),
            n_sig_increase = sum(trend_p < 0.05 & trend_per_decade > 0), .groups = "drop") |>
  print()
cat("Species whose direction of change differs between definitions:",
    sum(sign(comparison$change_post_main) != sign(comparison$change_post_fall)), "\n")

cat("\nNEFMC and jointly managed species:\n")
by_sp |>
  inner_join(distinct(niche, species, manager), by = "species") |>
  filter(manager %in% c("NEFMC", "JOINT")) |>
  group_by(def = def_lab[def]) |>
  summarise(n = n(), n_lower_post = sum(change_post < 0), median_change = round(median(change_post), 1),
            .groups = "drop") |>
  print()

cat("\nScores by period (% of species-years):\n")
scores |>
  filter(!is.na(score)) |>
  group_by(def = def_lab[def], period) |>
  summarise(pct_ge_plus2 = round(100 * mean(score >= 2), 1),
            pct_le_minus2 = round(100 * mean(score <= -2), 1),
            mean_score = round(mean(score), 2), .groups = "drop") |>
  print()

cat("\nTerminal three-year score (", term_yr - 2, "-", term_yr, "):\n", sep = "")
terminal |>
  group_by(def = def_lab[def]) |>
  summarise(positive = sum(score_3yr > 0), zero = sum(score_3yr == 0), negative = sum(score_3yr < 0),
            .groups = "drop") |>
  print()

cat("\nBy species:\n")
comparison |>
  select(species, width_main, width_fall, change_post_main, change_post_fall, score_3yr_main, score_3yr_fall) |>
  mutate(across(where(is.double), ~ round(.x, 1))) |>
  print(n = Inf, width = Inf)

message("\nOutputs: ", out_dir, " and ", img_dir)