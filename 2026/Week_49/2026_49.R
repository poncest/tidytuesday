## Challenge: #TidyTuesday 2026 week 49
## Data:      Shelter lifesaving by state in 2025
## Author:    Steven Ponce
## Date:      2026-12-07

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details
## Checks behind the copy and the figure (read, ties, alphabetical order, copy, title fit, export):
##            2026/Week_49/decisions/tt_2026_49_decision_record.R, section "HERO GUARDS".

# 1. LOAD PACKAGES & SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, ggtext, showtext,  
  scales, glue, ggview, here       
)

# Source utility functions
source(here::here("R/utils/fonts.R"))
source(here::here("R/utils/social_icons.R"))
source(here::here("R/themes/base_theme.R"))

### |- figure settings ----
fig_w    <- 10
fig_h    <- 11
fig_dpi  <- 320
out_file <- "2026/Week_49/2026_49.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
title_size   <- 30


## 2. READ IN THE DATA ----
## Every field as character, no NA tokens. Convert types in TIDY.
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/"
shelter_raw <- read_csv(paste0(tt_url, "shelter_lifesaving.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


## 3. EXAMINING THE DATA ----
glimpse(shelter_raw)


## 4. TIDY DATA ----

### |- one row per entry, with the kind of shared value ----
shelter <- shelter_raw |>
  mutate(
    rank  = as.integer(rank),
    gap   = as.integer(gap),
    bound = gap_is_upper_bound == "True"
  ) |>
  add_count(gap, name = "n_same") |>
  mutate(
    kind = case_when(
      gap == 0 ~ "zero", # every shelter in the state at 90% or above
      bound ~ "bound", # published as "<50": a shared bound, values may differ
      n_same > 1 ~ "equal", # the same published (rounded) estimate
      TRUE ~ "unique"
    ),
    gap_lab = if_else(bound, "<50", comma(gap)),
    initial = str_sub(state, 1, 1)
  ) |>
  arrange(rank)

### |- reader-facing counts ----
n_entries <- nrow(shelter)
n_values <- n_distinct(shelter$gap)
n_shared <- sum(shelter$kind != "unique")
n_unique <- n_entries - n_shared
n_groups <- n_distinct(shelter$gap[shelter$kind != "unique"])
n_shared_states <- sum(shelter$kind != "unique" & shelter$state != "District of Columbia")
n_groups_word <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")[n_groups]

### |- the eight shared groups, in published rank order ----
groups <- shelter |>
  filter(kind != "unique") |>
  mutate(g = dense_rank(gap)) |>
  group_by(g) |>
  mutate(i = row_number()) |>
  ungroup()

### |- lead example ----
lead <- groups |> filter(g == max(g))

### |- strip: 51 equal rank cells; tied ranks touch, a gap separates values ----
cell_w <- 90 / n_entries
strip <- shelter |>
  mutate(
    x0 = 5 + (rank - 1) * cell_w,
    x1 = x0 + cell_w,
    new_value = gap != lag(gap, default = -1L),
    x0 = if_else(new_value & rank > 1, x0 + 0.22, x0)
  )
bound_block <- strip |>
  filter(kind == "bound") |>
  summarise(x0 = min(x0), x1 = max(x1))
# faint dividers inside connected runs, so each rank position stays visible
dividers <- strip |>
  filter(!new_value) |>
  select(x = x0, kind)

### |- index of the unique entries (5 columns) ----
idx <- shelter |>
  filter(kind == "unique") |>
  mutate(
    k = row_number() - 1,
    col = k %/% 6,
    row = k %% 6,
    label = glue("{rank}  {state}  {gap_lab}")
  )


## 5. VISUALIZATION ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    accent  = "#722F37",
    context = "#C9C4BA",
    mark    = "#7A7068"
  )
)
col_ink <- clrs$title
col_label <- clrs$label
col_second <- clrs$caption
col_accent <- clrs$palette$accent
col_context <- clrs$palette$context
col_bg <- clrs$background
kind_col <- c(zero = col_ink, bound = col_ink, equal = col_accent, unique = col_context)

### |- layout (y runs 0-120 on the canvas) ----
panel_x <- c(5, 28, 51, 74)
panel_top <- c(93, 62)
line_h <- 4.4
groups <- groups |>
  mutate(
    px = panel_x[(g - 1) %% 4 + 1],
    hy = panel_top[(g - 1) %/% 4 + 1],
    y  = hy - if_else(hy == panel_top[1], 5.8, 3.4) - i * line_h
  )
heads <- groups |>
  distinct(g, px, hy, gap_lab, kind) |>
  mutate(head_lab = if_else(kind == "bound", "under 50", gap_lab))
bound_panel <- heads |> filter(kind == "bound")

### |- titles and caption ----
title_text <- "The alphabet in the shelter rankings"

subtitle_text <- glue(
  "In Wagopedia's compilation of Best Friends' 2025 U.S. state rankings,<br>all {n_groups_word} groups sharing a reported gap or upper bound are in alphabetical order.<br>",
  "<span style='color:{col_label}'>No-kill gap: how many more dogs and cats shelters would need to save ",
  "for every shelter in the state to reach a 90% save rate.</span>"
)

lead_note <- glue("both {lead$gap_lab[1]}")
lead_sub <- "additional dogs and cats to save, each"
group_head <- glue("The pattern repeats in all {n_groups_word} shared categories")
group_note <- "Each group is shown in its rank order, smallest gap first; the alphabetical order is already in the source list."
zero_note <- "every shelter at 90% or above"
bound_note <- "exact gaps unknown"
equal_note <- "burgundy: the same reported estimate"
strip_head <- glue("{n_shared} of {n_entries} entries share a reported gap or upper bound")
strip_note <- glue("Each rank has the same width, regardless of gap size. Connected cells share a reported gap or bound: {n_entries} ranks, {n_values} reported gap categories.")
index_head <- glue("The other {n_unique} entries have unique reported gaps")

caption_note <- glue(
  "A shared reported estimate or bound does not mean equal underlying gaps. {n_shared} entries = {n_shared_states} states and DC.<br>",
  "Ranks 1 to {n_entries} are Wagopedia's numbering of Best Friends' ordered list, smallest gap first. Best Friends names the four no-kill states separately.<br>",
  "Reported gaps are approximate; more than 80% of shelters have current data, the rest are estimated (Best Friends)."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    tt_year = 2026,
    tt_week = 49,
    source_text = "Best Friends Animal Society via Wagopedia and TidyTuesday"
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
      family = fonts$subtitle, size = 11.5, color = col_second,
      lineheight = 1.3, margin = margin(b = 6)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 6.6, color = col_second,
      lineheight = 1.35, margin = margin(t = 8)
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
  # Lead example
  annotate("text",
    x = 5, y = c(115.5, 107.5), hjust = 0,
    label = glue("{lead$rank}  {lead$state}"),
    family = fonts$title_1, fontface = "bold", size = 11, color = col_ink
  ) +
  annotate("segment", x = 46, xend = 46, y = 104.5, yend = 118.5, color = col_accent, linewidth = 0.9) +
  annotate("text",
    x = 48.5, y = 113, hjust = 0, label = lead_note,
    family = fonts$title_1, fontface = "bold", size = 9, color = col_accent
  ) +
  annotate("text",
    x = 48.7, y = 107.6, hjust = 0, label = lead_sub,
    family = fonts$text, size = 3.6, color = col_label
  ) +
  # Eight shared groups
  annotate("text",
    x = 5, y = 101.8, hjust = 0, label = group_head,
    family = fonts$text, fontface = "bold", size = 4.6, color = col_ink
  ) +
  annotate("text",
    x = 5, y = 98.4, hjust = 0, label = group_note,
    family = fonts$text, size = 3, color = col_second
  ) +
  annotate("text",
    x = 95, y = 101.8, hjust = 1, label = equal_note,
    family = fonts$text, size = 3.3, color = col_accent
  ) +
  annotate("rect",
    xmin = bound_panel$px - 1.2, xmax = bound_panel$px + 20.8,
    ymin = bound_panel$hy - 5.8 - 4.6 * line_h, ymax = bound_panel$hy + 3,
    fill = NA, color = col_ink, linetype = "22", linewidth = 0.35
  ) +
  geom_text(
    data = heads, aes(px, hy, label = head_lab, color = kind), hjust = 0,
    family = fonts$title_1, fontface = "bold", size = 7.5
  ) +
  geom_text(
    data = filter(heads, kind == "zero"), aes(px, hy - 3.6), label = zero_note, hjust = 0,
    family = fonts$text, size = 3, color = col_second
  ) +
  geom_text(
    data = filter(heads, kind == "bound"), aes(px, hy - 3.6), label = bound_note, hjust = 0,
    family = fonts$text, size = 3, color = col_second
  ) +
  geom_text(
    data = groups, aes(px + 1.7, y, label = initial, color = kind),
    family = fonts$title_1, fontface = "bold", size = 7.5
  ) +
  geom_text(
    data = groups, aes(px + 5, y, label = glue("{rank}  {state}")), hjust = 0,
    family = fonts$text, size = 3.6, color = col_ink
  ) +
  # Rank strip
  annotate("text",
    x = 5, y = 37.5, hjust = 0, label = strip_head,
    family = fonts$text, fontface = "bold", size = 4.6, color = col_ink
  ) +
  annotate("text",
    x = 5, y = 34.3, hjust = 0, label = strip_note,
    family = fonts$text, size = 3, color = col_second
  ) +
  annotate("rect",
    xmin = strip$x0, xmax = strip$x1, ymin = 26.5, ymax = 31.5,
    fill = if_else(strip$kind == "bound", col_bg, kind_col[strip$kind]), color = NA
  ) +
  annotate("rect",
    xmin = bound_block$x0, xmax = bound_block$x1, ymin = 26.5, ymax = 31.5,
    fill = NA, color = col_ink, linetype = "22", linewidth = 0.35
  ) +
  annotate("segment",
    x = dividers$x, xend = dividers$x, y = 26.5, yend = 31.5,
    color = if_else(dividers$kind == "bound", col_context, col_bg), alpha = 0.55, linewidth = 0.3
  ) +
  annotate("text",
    x = 5 + (c(1, 10, 20, 30, 40, n_entries) - 0.5) * cell_w, y = 24.7,
    label = c(1, 10, 20, 30, 40, n_entries), family = fonts$text, size = 2.8, color = col_second
  ) +
  # Index of unique entries
  annotate("text",
    x = 5, y = 20.6, hjust = 0, label = index_head,
    family = fonts$text, fontface = "bold", size = 3.6, color = col_ink
  ) +
  geom_text(
    data = idx, aes(5 + col * 18, 17.4 - row * 2.6, label = label), hjust = 0,
    family = fonts$text, size = 2.9, color = col_second
  ) +
  # Scales
  scale_color_manual(values = kind_col, guide = "none") +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 120), expand = FALSE, clip = "off") +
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

# ─ Session info ────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Tahoe 26.7.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/New_York
# date     2026-12-07
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ────────────────────────────────────────────────────────────────────────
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
# ───────────────────────────────────────────────────────────────────────────────────
# > 
