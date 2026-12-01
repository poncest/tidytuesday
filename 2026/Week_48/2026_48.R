## Challenge: #TidyTuesday 2026 week 48
## Data:      Documented Catholic Miracles (MiracleHunter.com via TidyTuesday)
## Author:    Steven Ponce
## Date:      2026-11-30

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details
## Checks behind the copy and the figure (counts, 1900 boundary, copy, title fit, export):
##            2026/Week_48/decisions/tt_2026_48_decision_record.R, section 4.

# 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext, scales, glue, ggview,
  here
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 10
fig_h    <- 7
fig_dpi  <- 320
out_file <- "2026/Week_48/2026_48.png"

### |- fonts ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
title_size   <- 30


## 2. READ IN THE DATA ----
## Every field as character, no NA tokens.
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"
miracles_raw <- read_csv(paste0(tt_url, "catholic_miracles.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


## 3. EXAMINING THE DATA ----
glimpse(miracles_raw)


## 4. TIDY DATA ----

### |- the two Marian source lists ----
marian <- miracles_raw |>
  filter(category == "Marian Apparition") |>
  mutate(list = if_else(approval_status == "Approved (traditional/episcopal)",
                        "traditional", "unapproved"))

n_marian      <- nrow(marian)
n_traditional <- sum(marian$list == "traditional")
n_unapproved  <- sum(marian$list == "unapproved")

### |- the 2 x 2 ----
# columns: before 1900 (1) / from 1900 (2); rows: approved (2) / unapproved (1)
cells <- tibble(
  col    = c(1, 2, 2, 1),
  row    = c(2, 1, 2, 1),
  filled = c(TRUE, TRUE, FALSE, FALSE),
  count  = c(comma(n_traditional), comma(n_unapproved), NA, NA),
  what   = c("records in this dataset",
             "records in this dataset",
             "Approved claims from 1900 are on\nMiracleHunter pages not collected",
             "No list of unapproved claims\nbefore 1900 found at the source"),
  tag    = c(NA, NA, "Not in this dataset", "Not in this dataset")
)

col_heads <- tibble(x = c(1, 2), y = 2.6, label = c("Before 1900", "From 1900"))
row_heads <- tibble(x = 0.42, y = c(2, 1), label = c("Listed as\napproved", "Listed as\nunapproved"))
tile_w <- 0.94


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    filled  = "#2C2825",
    missing = "#722F37",
    edge    = "#8C847C",
    ink     = "#2C2825",
    label   = "#72685F"
  )
)
col_filled  <- clrs$palette$filled
col_missing <- clrs$palette$missing
col_edge    <- clrs$palette$edge
col_ink     <- clrs$palette$ink
col_label   <- clrs$palette$label

### |- titles and caption ----
title_text <- "The record changes at 1900, not necessarily the Church"

subtitle_text <- glue(
  "Before 1900, this file draws on MiracleHunter's list of **traditionally approved** Marian apparition claims.<br>",
  "From 1900, it draws on MiracleHunter's list of **unapproved** claims.<br>",
  "Two lists with different rules for who gets in: the file cannot show whether approval rates changed."
)

caption_note <- glue(
  "Counts are records per source list ({comma(n_marian)} Marian apparition records in the TidyTuesday file). ",
  "Empty cells mean not collected, not zero events.<br>",
  "Inclusion depends on which MiracleHunter list a record came from, and the lists use different selection rules."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    tt_year = 2026,
    tt_week = 48,
    source_text = "MiracleHunter.com via TidyTuesday"
  )
)

### |- plot theme ----
base_theme <- create_base_theme(clrs)

weekly_theme <- extend_weekly_theme(
  base_theme,
  theme(
    plot.title = element_text(
      face = "bold", family = title_family, size = title_size,
      color = col_ink, margin = margin(b = 8)
    ),
    plot.subtitle = element_textbox_simple(
      family = fonts$subtitle, size = 12, color = col_ink,
      lineheight = 1.3, margin = margin(b = 10)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 6.6, color = col_label,
      lineheight = 1.35, margin = margin(t = 10)
    ),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    plot.margin = margin(14, 20, 8, 20)
  )
)

theme_set(weekly_theme)

### |- main plot ----
p <- ggplot() +
  # Geoms
  geom_tile(
    data = filter(cells, filled), aes(col, row),
    width = tile_w, height = tile_w, fill = col_filled
  ) +
  geom_tile(
    data = filter(cells, !filled), aes(col, row),
    width = tile_w, height = tile_w, fill = NA,
    color = col_edge, linetype = "dashed", linewidth = 0.55
  ) +
  geom_text(
    data = filter(cells, filled), aes(col, row + 0.08, label = count),
    family = fonts$title_1, fontface = "bold", size = 16, color = "white"
  ) +
  geom_text(
    data = filter(cells, filled), aes(col, row - 0.12, label = what),
    family = fonts$text, size = 4.3, color = "white", lineheight = 1.05
  ) +
  geom_text(
    data = filter(cells, !filled), aes(col, row + 0.2, label = tag),
    family = fonts$text, fontface = "bold", size = 4.6, color = col_missing
  ) +
  geom_text(
    data = filter(cells, !filled), aes(col, row - 0.08, label = what),
    family = fonts$text, size = 3.9, color = col_label, lineheight = 1.1
  ) +
  geom_text(
    data = col_heads, aes(x, y, label = label),
    family = fonts$text, fontface = "bold", size = 4.6, color = col_ink
  ) +
  geom_text(
    data = row_heads, aes(x, y, label = label),
    family = fonts$text, fontface = "bold", size = 4.6, color = col_ink, hjust = 1, lineheight = 1.05
  ) +
  # Scales
  coord_cartesian(xlim = c(-0.15, 2.5), ylim = c(0.48, 2.72), expand = FALSE) +
  # Labs
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

### |-  preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in", dpi = fig_dpi)


## 6. SAVE ----
save_ggplot(plot = p, file = out_file, width = fig_w, height = fig_h,
            units = "in", dpi = fig_dpi)


# 7. HELPER FUNCTIONS DOCUMENTATION ----

## ============================================================================ ##
##                     CUSTOM HELPER FUNCTIONS                                  ##
## ============================================================================ ##
#
# This analysis uses custom helper functions for consistent theming, fonts,
# and formatting across all my #TidyTuesday projects. The core analysis logic
# (data tidying and visualization) uses only standard tidyverse packages.
#
# -----------------------------------------------------------------------------
# FUNCTIONS USED IN THIS SCRIPT:
# -----------------------------------------------------------------------------
#
# R/utils/fonts.R
#    - setup_fonts()       - Initialize Google Fonts with showtext
#    - get_font_families() - Return standardized font family names
#
# R/utils/social_icons.R
#    - create_social_caption() - Generate formatted caption with social handles
#                                and #TidyTuesday attribution
#
# R/themes/base_theme.R
#    - create_base_theme()   - Create consistent base ggplot2 theme
#    - extend_weekly_theme() - Add weekly-specific theme customizations
#    - get_theme_colors()    - Get color palettes for highlight/text
#
# -----------------------------------------------------------------------------
# VIEW SOURCE CODE:
# -----------------------------------------------------------------------------
# All helper functions are open source on GitHub:
# https://github.com/poncest/tidytuesday/tree/main/R
#
## ============================================================================ ##


# 8. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ──────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/New_York
# date     2026-11-30
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ──────────────────────────────────────────────────────────────────────────────
# ! package      * version date (UTC) lib source
# base         * 4.6.1   2026-06-25 [?] local
# bit            4.6.0   2025-03-06 [1] CRAN (R 4.6.0)
# bit64          4.8.2   2026-05-19 [1] CRAN (R 4.6.0)
# cli            3.6.6   2026-04-09 [1] CRAN (R 4.6.0)
# commonmark     2.0.0   2025-07-07 [1] CRAN (R 4.6.0)
# P compiler       4.6.1   2026-06-25 [1] local
# crayon         1.5.3   2024-06-20 [1] CRAN (R 4.6.0)
# curl           7.1.0   2026-04-22 [1] CRAN (R 4.6.0)
# P datasets     * 4.6.1   2026-06-25 [1] local
# dplyr        * 1.2.1   2026-04-03 [1] CRAN (R 4.6.0)
# farver         2.1.2   2024-05-13 [1] CRAN (R 4.6.0)
# forcats      * 1.0.1   2025-09-25 [1] CRAN (R 4.6.0)
# generics       0.1.4   2025-05-09 [1] CRAN (R 4.6.0)
# ggplot2      * 4.0.3   2026-04-22 [1] CRAN (R 4.6.0)
# ggtext       * 0.2.0   2026-08-28 [1] CRAN (R 4.6.1)
# ggview       * 0.2.2   2025-07-05 [1] CRAN (R 4.6.0)
# glue         * 1.8.1   2026-04-17 [1] CRAN (R 4.6.0)
# P graphics     * 4.6.1   2026-06-25 [1] local
# P grDevices    * 4.6.1   2026-06-25 [1] local
# P grid           4.6.1   2026-06-25 [1] local
# gridtext       0.1.6   2026-02-19 [1] CRAN (R 4.6.0)
# gtable         0.3.6   2024-10-25 [1] CRAN (R 4.6.0)
# here         * 1.0.2   2025-09-15 [1] CRAN (R 4.6.0)
# hms            1.1.4   2025-10-17 [1] CRAN (R 4.6.0)
# jsonlite       2.0.0   2025-03-27 [1] CRAN (R 4.6.0)
# labeling       0.4.3   2023-08-29 [1] CRAN (R 4.6.0)
# lifecycle      1.0.5   2026-01-08 [1] CRAN (R 4.6.0)
# litedown       0.10    2026-07-11 [1] CRAN (R 4.6.1)
# lubridate    * 1.9.5   2026-02-04 [1] CRAN (R 4.6.0)
# magrittr       2.0.5   2026-04-04 [1] CRAN (R 4.6.0)
# markdown       2.0     2025-03-23 [1] CRAN (R 4.6.0)
# P methods      * 4.6.1   2026-06-25 [1] local
# pacman       * 0.5.1   2019-03-11 [1] CRAN (R 4.6.0)
# P parallel       4.6.1   2026-06-25 [1] local
# pillar         1.11.1  2025-09-17 [1] CRAN (R 4.6.0)
# pkgconfig      2.0.3   2019-09-22 [1] CRAN (R 4.6.0)
# purrr        * 1.2.2   2026-04-10 [1] CRAN (R 4.6.0)
# R6             2.6.1   2025-02-15 [1] CRAN (R 4.6.0)
# ragg           1.5.2   2026-03-23 [1] CRAN (R 4.6.0)
# RColorBrewer   1.1-3   2022-04-03 [1] CRAN (R 4.6.0)
# Rcpp           1.1.2   2026-07-05 [1] CRAN (R 4.6.1)
# readr        * 2.2.0   2026-02-19 [1] CRAN (R 4.6.0)
# rlang          1.3.0   2026-07-05 [1] CRAN (R 4.6.1)
# rprojroot      2.1.1   2025-08-26 [1] CRAN (R 4.6.0)
# rstudioapi     0.19.0  2026-06-11 [1] CRAN (R 4.6.0)
# S7             0.2.2   2026-04-22 [1] CRAN (R 4.6.0)
# scales       * 1.4.0   2025-04-24 [1] CRAN (R 4.6.0)
# sessioninfo    1.2.4   2026-06-04 [1] CRAN (R 4.6.0)
# showtext     * 0.9-8   2026-03-21 [1] CRAN (R 4.6.0)
# showtextdb   * 3.0     2020-06-04 [1] CRAN (R 4.6.0)
# P stats        * 4.6.1   2026-06-25 [1] local
# stringi        1.8.7   2025-03-27 [1] CRAN (R 4.6.0)
# stringr      * 1.6.0   2025-11-04 [1] CRAN (R 4.6.0)
# sysfonts     * 0.8.9   2024-03-02 [1] CRAN (R 4.6.0)
# systemfonts    1.3.2   2026-03-05 [1] CRAN (R 4.6.0)
# textshaping    1.0.5   2026-03-06 [1] CRAN (R 4.6.0)
# tibble       * 3.3.1   2026-01-11 [1] CRAN (R 4.6.0)
# tidyr        * 1.3.2   2025-12-19 [1] CRAN (R 4.6.0)
# tidyselect     1.2.1   2024-03-11 [1] CRAN (R 4.6.0)
# tidyverse    * 2.0.0   2023-02-22 [1] CRAN (R 4.6.0)
# timechange     0.4.0   2026-01-29 [1] CRAN (R 4.6.0)
# P tools          4.6.1   2026-06-25 [1] local
# tzdb           0.5.0   2025-03-15 [1] CRAN (R 4.6.0)
# P utils        * 4.6.1   2026-06-25 [1] local
# vctrs          0.7.3   2026-04-11 [1] CRAN (R 4.6.0)
# vroom          1.7.1   2026-03-31 [1] CRAN (R 4.6.0)
# withr          3.0.3   2026-06-19 [1] CRAN (R 4.6.0)
# xfun           0.60    2026-07-09 [1] CRAN (R 4.6.1)
# xml2           1.6.0   2026-06-22 [1] CRAN (R 4.6.1)
# 
# [1] /Library/Frameworks/R.framework/Versions/4.6/Resources/library
# 
# * ── Packages attached to the search path.
# P ── Loaded and on-disk path mismatch.
# 
# ─────────────────────────────────────────────────────────────────────────────────────────
# > 