# R/manuscript_results_summary.R
#
# Purpose: Collect the numbers needed for the manuscript Results from the
#          saved pipeline outputs. Re-runs nothing: run 00-03 (and
#          sensitivity_footprint.R, optional) first.
#
# Output (data/manuscript/):
#   TXT : results_summary.txt   (everything printed to the console)
#   CSV : table1_niches.csv, footprints.csv, indicator_by_species.csv,
#         scores_long.csv, scores_by_period.csv, scores_terminal.csv
#
# Dependencies: tidyverse, here

library(tidyverse)
library(here)

source(here::here("R/utils_config.R"))
source(here::here("R/utils_pipeline.R"))

out_dir <- ensure_dir(here::here("data/manuscript"))
options(width = 200, pillar.width = Inf)

section <- function(title) cat("\n\n", strrep("=", 78), "\n", title, "\n", strrep("=", 78), "\n", sep = "")
show <- function(x, n = Inf) print(as_tibble(x), n = n, width = Inf)

# If the script stops with an error, run sink() once to restore console output
sink(file.path(out_dir, "results_summary.txt"), split = TRUE)

# -------------------------------------------------------------------
# 0. Run information
# -------------------------------------------------------------------
section("0. RUN INFORMATION")
cat("Date:", format(Sys.time()), "\n")
cat("Git commit:", tryCatch(system("git rev-parse --short HEAD", intern = TRUE), error = function(e) "unknown"), "\n")
cat("Git branch:", tryCatch(system("git rev-parse --abbrev-ref HEAD", intern = TRUE), error = function(e) "unknown"), "\n")
cat("R:", R.version.string, "\n")
cat("Package versions: terra", as.character(packageVersion("terra")),
    "| exactextractr", as.character(packageVersion("exactextractr")),
    "| sf", as.character(packageVersion("sf")), "\n")
cat("\nKey parameters:\n")
str(params[intersect(names(params), c(
  "niche_seasons", "min_positive_tows", "min_stations_per_stratum_year",
  "min_pct_tows_in_footprint", "footprint_years", "erddap_last_year",
  "baseline_years", "min_baseline_sd", "low_sd_flag", "season_days"
))])

# -------------------------------------------------------------------
# 1. Thermal niches (Table 1)
# -------------------------------------------------------------------
section("1. THERMAL NICHES")
niche <- readRDS(paths$niche)
cat("Columns:", paste(names(niche), collapse = ", "), "\n\n")

cat("Species in niche table:", nrow(niche), "\n")
cat("Included (enough positive tows):", sum(niche$included, na.rm = TRUE), "\n")
cat("Excluded:\n")
show(filter(niche, !included))

cat("\nFull niche table:\n")
show(niche)
write_csv(niche, file.path(out_dir, "table1_niches.csv"))

# Niche width summary
lo_col <- grep("(p10|q10|lower|tmin|low)", names(niche), ignore.case = TRUE, value = TRUE)[1]
hi_col <- grep("(p90|q90|upper|tmax|high)", names(niche), ignore.case = TRUE, value = TRUE)[1]
if (!is.na(lo_col) && !is.na(hi_col)) {
  w <- niche |> filter(included) |> mutate(width = .data[[hi_col]] - .data[[lo_col]])
  cat("\nNiche width (", hi_col, " - ", lo_col, ") among included species:\n", sep = "")
  print(summary(w$width))
  cat("Narrowest:\n"); show(slice_min(w, width, n = 3) |> select(COMNAME, all_of(c(lo_col, hi_col)), width))
  cat("Widest:\n");    show(slice_max(w, width, n = 3) |> select(COMNAME, all_of(c(lo_col, hi_col)), width))
} else {
  cat("\nCould not identify niche limit columns; see full table above.\n")
}

# -------------------------------------------------------------------
# 2. Historic footprints
# -------------------------------------------------------------------
section("2. HISTORIC FOOTPRINTS")
footprints <- readRDS(paths$habitat)

# Keep every length-1 field of each footprint (area, strata, coverage, flags)
fp_tbl <- imap_dfr(footprints, function(fp, sp) {
  if (is.null(fp)) return(tibble(species = sp))
  scalars <- keep(fp, ~ is.atomic(.x) && length(.x) == 1)
  as_tibble(c(list(species = sp), scalars))
})
cat("Columns:", paste(names(fp_tbl), collapse = ", "), "\n\n")
show(fp_tbl)
write_csv(fp_tbl, file.path(out_dir, "footprints.csv"))

included_sp <- niche$COMNAME[niche$included]
adequate    <- names(keep(footprints, ~ isTRUE(.x$adequate_footprint)))
no_fp       <- setdiff(included_sp, names(keep(footprints, ~ !is.null(.x))))

cat("\nIncluded species:", length(included_sp), "\n")
cat("No footprint (no qualifying stratum):", length(no_fp), "-", paste(no_fp, collapse = ", "), "\n")
cat("Footprint but inadequate coverage:",
    paste(setdiff(intersect(included_sp, names(footprints)), c(adequate, no_fp)), collapse = ", "), "\n")
cat("Scored (adequate footprint):", length(adequate), "\n")

num_cols <- names(fp_tbl)[map_lgl(fp_tbl, is.numeric)]
if (length(num_cols) > 0) {
  cat("\nSummary of numeric footprint fields (scored species):\n")
  print(summary(filter(fp_tbl, species %in% adequate)[num_cols]))
}

cat("\nOther files in data/historic_habitat/:\n")
for (f in list.files(here::here("data/historic_habitat"), pattern = "\\.csv$", full.names = TRUE)) {
  cat("\n--", basename(f), "--\n"); show(read_csv(f, show_col_types = FALSE))
}

# -------------------------------------------------------------------
# 3. Sensitivity analyses
# -------------------------------------------------------------------
section("3. FOOTPRINT SENSITIVITY")
f_thr <- here::here("data/sensitivity/footprint_threshold.csv")
f_per <- here::here("data/sensitivity/footprint_period.csv")
if (file.exists(f_thr)) {
  thr <- read_csv(f_thr, show_col_types = FALSE)
  cat("Station threshold: median (10th-90th pct) across species\n")
  thr |>
    group_by(min_stations) |>
    summarise(across(c(rel_area, pct_tows_in_footprint),
                     list(med = ~ median(.x, na.rm = TRUE),
                          p10 = ~ quantile(.x, 0.1, na.rm = TRUE),
                          p90 = ~ quantile(.x, 0.9, na.rm = TRUE))), .groups = "drop") |>
    show()
} else cat("footprint_threshold.csv not found (run sensitivity_footprint.R)\n")
if (file.exists(f_per)) {
  cat("\nFull-series vs baseline-only footprints:\n")
  per <- read_csv(f_per, show_col_types = FALSE)
  show(per)
  cat("Median % of full-series area outside baseline-only footprint:",
      round(median(per$pct_area_only_outside_baseline, na.rm = TRUE), 1), "\n")
} else cat("footprint_period.csv not found\n")

# -------------------------------------------------------------------
# 4. Temperature domain coverage
# -------------------------------------------------------------------
section("4. TEMPERATURE-DOMAIN COVERAGE OF FOOTPRINTS")
f_dom <- here::here("data/indicators/footprint_temperature_domain.csv")
if (file.exists(f_dom)) {
  dom <- read_csv(f_dom, show_col_types = FALSE)
  show(dom)
  pct_col <- grep("pct|perc|frac", names(dom), ignore.case = TRUE, value = TRUE)[1]
  if (!is.na(pct_col)) { cat("\nSummary of", pct_col, ":\n"); print(summary(dom[[pct_col]])) }
} else cat("footprint_temperature_domain.csv not found\n")

# -------------------------------------------------------------------
# 5. Indicator (percent suitable habitat)
# -------------------------------------------------------------------
section("5. INDICATOR: PERCENT SUITABLE THERMAL HABITAT")
indicator <- readRDS(paths$indicator)
cat("Columns:", paste(names(indicator), collapse = ", "), "\n")

incomplete <- indicator |> filter(n_days < params$season_days) |> distinct(year, n_days)
cat("Incomplete falls (not scored):",
    if (nrow(incomplete)) paste0(incomplete$year, " (", incomplete$n_days, " d)", collapse = ", ") else "none", "\n")

ind <- indicator |>
  filter(species %in% adequate, n_days >= params$season_days, !is.na(perc_suitable))

base_yrs  <- params$baseline_years
post_yrs  <- (max(base_yrs) + 1):max(ind$year)
erd_last  <- params$erddap_last_year
cat("Years:", min(ind$year), "-", max(ind$year), "| baseline:", min(base_yrs), "-", max(base_yrs),
    "| post-baseline:", min(post_yrs), "-", max(post_yrs), "\n")

slope_decade <- function(y, x) {
  if (sum(!is.na(y)) < 5) return(c(slope = NA, p = NA))
  m <- summary(lm(y ~ x))$coefficients
  c(slope = 10 * m["x", "Estimate"], p = m["x", "Pr(>|t|)"])
}

ind_sp <- ind |>
  group_by(species) |>
  summarise(
    mean_all       = mean(perc_suitable),
    mean_pre1982   = mean(perc_suitable[year < min(base_yrs)]),
    mean_baseline  = mean(perc_suitable[year %in% base_yrs]),
    sd_baseline    = sd(perc_suitable[year %in% base_yrs]),
    mean_post      = mean(perc_suitable[year %in% post_yrs]),
    change_post    = mean_post - mean_baseline,
    mean_last5_erddap = mean(perc_suitable[year %in% (erd_last - 4):erd_last]),
    mean_glorys       = mean(perc_suitable[year > erd_last]),
    trend_1982_end_per_decade = slope_decade(perc_suitable[year >= min(base_yrs)], year[year >= min(base_yrs)])["slope"],
    trend_1982_end_p          = slope_decade(perc_suitable[year >= min(base_yrs)], year[year >= min(base_yrs)])["p"],
    .groups = "drop"
  ) |>
  arrange(change_post)

show(ind_sp)
write_csv(ind_sp, file.path(out_dir, "indicator_by_species.csv"))

cat("\nAcross species:\n")
cat("  Median baseline mean S:", round(median(ind_sp$mean_baseline), 1), "%\n")
cat("  Median change, post-baseline vs baseline:", round(median(ind_sp$change_post), 1), "pct points\n")
cat("  Species with lower S post-baseline:", sum(ind_sp$change_post < 0), "of", nrow(ind_sp), "\n")
cat("  Species with significant (p<0.05) 1982-end trend: declining",
    sum(ind_sp$trend_1982_end_p < 0.05 & ind_sp$trend_1982_end_per_decade < 0, na.rm = TRUE),
    "| increasing",
    sum(ind_sp$trend_1982_end_p < 0.05 & ind_sp$trend_1982_end_per_decade > 0, na.rm = TRUE), "\n")
cat("  Median change at product switch (GLORYS years minus last 5 ERDDAP years):",
    round(median(ind_sp$mean_glorys - ind_sp$mean_last5_erddap, na.rm = TRUE), 1), "pct points\n")

cat("\nCross-species median S by year:\n")
ind |> group_by(year) |>
  summarise(median_S = median(perc_suitable), q25 = quantile(perc_suitable, 0.25),
            q75 = quantile(perc_suitable, 0.75), n = n(), .groups = "drop") |>
  mutate(across(where(is.double), ~ round(.x, 1))) |>
  show()

# -------------------------------------------------------------------
# 6. Risk scores
# -------------------------------------------------------------------
section("6. RISK SCORES")

# Binning rule actually used (for Methods 2.4.2)
fallback_score <- function(z) -sign(z) * pmin(4, floor(abs(z) / 0.5))
score_fun <- if (exists("z_to_risk_score")) z_to_risk_score else fallback_score
cat("Scoring function:", if (exists("z_to_risk_score")) "z_to_risk_score() from utils_pipeline.R" else "FALLBACK (z_to_risk_score not found)", "\n")
cat("z -> score check:\n")
zz <- c(-2.6, -2, -1.99, -1.5, -1.49, -1, -0.99, -0.5, -0.49, 0, 0.49, 0.5, 0.99, 1, 1.5, 2, 2.6)
print(tibble(z = zz, score = score_fun(zz)), n = Inf)

scores <- ind |>
  group_by(species) |>
  mutate(
    base_mean = mean(perc_suitable[year %in% base_yrs]),
    base_sd   = sd(perc_suitable[year %in% base_yrs]),
    sd_used   = pmax(base_sd, params$min_baseline_sd),
    floored   = base_sd < params$min_baseline_sd,
    z         = (perc_suitable - base_mean) / sd_used,
    score     = score_fun(z),
    z_nofloor     = (perc_suitable - base_mean) / base_sd,
    score_nofloor = score_fun(z_nofloor),
    period = case_when(year < min(base_yrs) ~ "pre-baseline",
                       year %in% base_yrs   ~ "baseline",
                       TRUE                 ~ "post-baseline")
  ) |>
  ungroup()
write_csv(scores, file.path(out_dir, "scores_long.csv"))

cat("\nSpecies with SD floor applied:\n")
scores |> distinct(species, base_mean, base_sd, floored) |> filter(floored) |>
  mutate(across(where(is.double), ~ round(.x, 2))) |> show()

cat("\nScore distribution by period (% of species-years):\n")
by_period <- scores |>
  count(period, score) |>
  group_by(period) |> mutate(pct = round(100 * n / sum(n), 1)) |> ungroup()
by_period |> select(-n) |> pivot_wider(names_from = score, values_from = pct, values_fill = 0) |> show()
write_csv(by_period, file.path(out_dir, "scores_by_period.csv"))

cat("\nSummary by period:\n")
scores |> group_by(period) |>
  summarise(n_species_years = n(),
            pct_ge_plus2  = round(100 * mean(score >= 2), 1),
            pct_le_minus2 = round(100 * mean(score <= -2), 1),
            pct_plus4     = round(100 * mean(score == 4), 1),
            mean_score    = round(mean(score), 2), .groups = "drop") |> show()

cat("\nMean score and share of species at >= +2, by year:\n")
scores |> group_by(year) |>
  summarise(mean_score = round(mean(score), 2), n_ge_plus2 = sum(score >= 2),
            n_le_minus2 = sum(score <= -2), n = n(), .groups = "drop") |> show()

term_yr <- max(scores$year)
terminal <- scores |>
  group_by(species) |>
  summarise(
    score_terminal   = score[year == term_yr],
    S_terminal       = round(perc_suitable[year == term_yr], 1),
    mean_score_last3 = round(mean(score[year %in% (term_yr - 2):term_yr]), 2),
    score_terminal_nofloor = score_nofloor[year == term_yr],
    floored = first(floored),
    .groups = "drop"
  ) |>
  arrange(desc(score_terminal))
cat("\nTerminal year (", term_yr, ") scores:\n", sep = "")
show(terminal)
write_csv(terminal, file.path(out_dir, "scores_terminal.csv"))
cat("\nTerminal year: positive", sum(terminal$score_terminal > 0),
    "| zero", sum(terminal$score_terminal == 0),
    "| negative", sum(terminal$score_terminal < 0), "\n")
cat("3-year mean (", term_yr - 2, "-", term_yr, "): positive", sum(terminal$mean_score_last3 > 0),
    "| negative", sum(terminal$mean_score_last3 < 0), "\n", sep = "")

# Compare with 03's saved outputs
cat("\nFiles saved by 03 in data/scoring/ (for cross-checking):\n")
for (f in list.files(here::here("data/scoring"), pattern = "\\.csv$", full.names = TRUE)) {
  d <- read_csv(f, show_col_types = FALSE)
  cat(" -", basename(f), ":", nrow(d), "rows x", ncol(d), "cols\n")
}
f_diag <- here::here("data/scoring/baseline_diagnostics.csv")
if (file.exists(f_diag)) { cat("\nbaseline_diagnostics.csv:\n"); show(read_csv(f_diag, show_col_types = FALSE)) }

sink()