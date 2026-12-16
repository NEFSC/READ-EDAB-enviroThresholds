# R/plot_footprint_coverage.R
# Share of each species' positive fall tows inside its footprint,
# against the 75% threshold (supplementary figure for Section 2.2)

library(tidyverse)
library(here)

source(here::here("R/utils_config.R"))
source(here::here("R/utils_pipeline.R"))

hh <- read_csv(here::here("data/historic_habitat/historic_habitat_summary.csv"), show_col_types = FALSE) |>
  mutate(
    label  = fct_reorder(species_label(species), pct_tows_in_footprint),
    status = if_else(adequate_footprint, "Scored", "Not scored (poorly sampled)")
  )

p <- ggplot(hh, aes(pct_tows_in_footprint, label, colour = status)) +
  geom_vline(xintercept = params$min_pct_tows_in_footprint, linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = 0, xend = pct_tows_in_footprint, yend = label), linewidth = 0.4, alpha = 0.6) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c("Scored" = "#0072B2", "Not scored (poorly sampled)" = "#E69F00"),
                      name = NULL) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = c(0, 0)) +
  labs(x = "Positive fall tows inside the historic footprint (%)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())

ggsave(file.path(ensure_dir(paths$images_dir, "historic_habitat"), "footprint_coverage.png"),
       p, width = 7, height = 8, dpi = 300, bg = "white")