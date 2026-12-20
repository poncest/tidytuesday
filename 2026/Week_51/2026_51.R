## Challenge: #TidyTuesday 2026 week 51
## Data:      Reported Treasure Finds (DCMS via TidyTuesday)
## Author:    Steven Ponce
## Date:      2026-12-20

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details
## Checks behind the copy and the figure (source reconciliation, padded zeros, benchmark,
## sensitivity windows, Norfolk-excluded benchmark, copy, title fit, export):
##            2026/Week_51/decisions/tt_2026_51_decision_record.R, section "HERO GUARDS".

#### 1. Setup ----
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
fig_h    <- 6.0
fig_dpi  <- 320
out_file <- "2026/Week_51/2026_51.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
title_size   <- 26


#### 2. Load data ----
## Every field as character, no NA tokens. Convert types in TIDY.
## The TidyTuesday file pads unavailable cells with 0 (see the decision record, section 2);
## this chart uses only Norfolk (no unavailable cells 2012-2024) and yearly
## all-row totals, which reproduce DCMS Table 1a exactly.
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/"
treasure_raw <- read_csv(paste0(tt_url, "treasure.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


#### 3. Explore data ----
glimpse(treasure_raw)


#### 4. Tidy data ----
yrs_base <- 2012:2014
yrs_late <- 2022:2024

treasure <- treasure_raw |>
  mutate(Year = as.integer(Year), n = as.integer(n)) |>
  filter(Year %in% 2012:2024) # 2025 is provisional: not plotted

### |- national totals (all rows, incl. finds with no recorded area) ----
national <- treasure |>
  summarise(national = sum(n), .by = Year) |>
  arrange(Year)
nat_base <- mean(national$national[national$Year %in% yrs_base])
nat_late <- mean(national$national[national$Year %in% yrs_late])
nat_pct <- round(100 * (nat_late / nat_base - 1))

### |- Norfolk, and Norfolk if it had grown at the national rate ----
norfolk <- treasure |>
  filter(Area == "Norfolk") |>
  select(Year, n) |>
  arrange(Year)
nf_base <- mean(norfolk$n[norfolk$Year %in% yrs_base])
nf_late <- mean(norfolk$n[norfolk$Year %in% yrs_late])
plot_df <- norfolk |>
  left_join(national, by = "Year") |>
  mutate(at_national_rate = nf_base * national / nat_base)

### |- leader each year (Norfolk's standing) ----
leaders <- treasure |> slice_max(n, n = 1, by = Year, with_ties = FALSE)
n_years <- n_distinct(treasure$Year)
nf_led <- sum(leaders$Area == "Norfolk")

### |- end-of-line values ----
last_yr <- max(plot_df$Year)
nf_last <- plot_df$n[plot_df$Year == last_yr]
rate_last <- round(plot_df$at_national_rate[plot_df$Year == last_yr])
gap_last <- rate_last - nf_last # displayed values, so the label agrees with them
gap_word <- if_else(gap_last > 0, "fewer", "more")
bench_pct <- round(100 * (national$national[national$Year == last_yr] / nat_base - 1)) # the dashed line's own rise


#### 5. Chart parameters ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    accent = "#722F37",
    mark   = "#7A7068"
  )
)
col_ink <- clrs$title
col_label <- clrs$label
col_second <- clrs$caption
col_accent <- clrs$palette$accent
col_mark <- clrs$palette$mark

### |- titles and caption ----
title_text <- glue("Reported treasure finds rose by {nat_pct}%, but Norfolk didn't keep pace")

base_span <- glue("{min(yrs_base)}\u2013{str_sub(max(yrs_base), 3)}")
late_span <- glue("{min(yrs_late)}\u2013{str_sub(max(yrs_late), 3)}")
subtitle_text <- glue(
  "England, Wales, and Northern Ireland. The {nat_pct}% compares average finds a year in {base_span} and {late_span}.\n",
  "Solid line: Norfolk's reported finds each year. Norfolk had the most reported finds in {nf_led} of the {n_years} years shown.\n",
  "Dashed line: the national total's path, scaled to Norfolk's {base_span} average (where Norfolk would be at the national rate)."
)

avg_base_lab <- glue("{base_span} average: {round(nf_base)}\n(benchmark baseline)")
avg_late_lab <- glue("{late_span} average: {round(nf_late)}")
gap_lab <- glue("{abs(gap_last)} {gap_word} reported finds\nthan the benchmark")
nf_end_lab <- glue("Norfolk: {nf_last} in {last_yr}")
rate_end_lab <- glue("{last_yr} benchmark: {rate_last}\n(+{bench_pct}% vs. {base_span} average)")

caption_note <- glue(
  "Counts are reported finds, not all treasure in the ground. ",
  "National totals include finds with no recorded area; 2025 (provisional) not shown."
)

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    tt_year = 2026,
    tt_week = 51,
    source_text = "DCMS, Reported Treasure Finds, via TidyTuesday"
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
    plot.subtitle = element_text(
      family = fonts$subtitle, size = 10.5, color = col_second,
      lineheight = 1.3, margin = margin(b = 14)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 6.6, color = col_second,
      lineheight = 1.35, margin = margin(t = 12)
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E6E2DA", linewidth = 0.3),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(14, 20, 8, 20)
  )
)

theme_set(weekly_theme)


#### 6. Plot ----
p <- ggplot(plot_df, aes(Year)) +
  # Geoms
  geom_line(aes(y = at_national_rate), color = col_mark, linewidth = 0.7, linetype = "22") +
  geom_line(aes(y = n), color = col_accent, linewidth = 1.1) +
  geom_point(aes(y = n), color = col_accent, size = 1.9) +
  # Period averages: 2012-14 is where the dashed line starts 
  annotate("segment",
    x = mean(yrs_base), xend = mean(yrs_base), y = nf_base + 3, yend = nf_base + 24,
    color = col_label, linewidth = 0.35
  ) +
  annotate("text",
    x = mean(yrs_base), y = nf_base + 27, label = avg_base_lab,
    family = fonts$text, size = 3.0, color = col_label, vjust = 0, lineheight = 1.1
  ) +
  annotate("segment",
    x = min(yrs_late) - 0.15, xend = max(yrs_late) + 0.15, y = nf_late, yend = nf_late,
    color = col_label, linewidth = 0.5
  ) +
  annotate("text",
    x = last_yr + 0.25, y = nf_late - 4, label = avg_late_lab,
    family = fonts$text, size = 3.0, color = col_label, hjust = 0, vjust = 1
  ) +
  # 2024 gap bracket
  annotate("segment",
    x = last_yr + 0.12, xend = last_yr + 0.12, y = nf_last + 2, yend = rate_last - 2,
    color = col_label, linewidth = 0.4
  ) +
  annotate("segment",
    x = last_yr + 0.07, xend = last_yr + 0.17, y = c(nf_last + 2, rate_last - 2),
    yend = c(nf_last + 2, rate_last - 2), color = col_label, linewidth = 0.4
  ) +
  annotate("text",
    x = last_yr + 0.25, y = (nf_last + rate_last) / 2, label = gap_lab,
    family = fonts$text, size = 3.0, color = col_label, hjust = 0, lineheight = 1.1
  ) +
  # End labels
  annotate("text",
    x = last_yr + 0.25, y = rate_last + 1, label = rate_end_lab,
    family = fonts$text, size = 3.2, color = col_label, hjust = 0, vjust = 0, lineheight = 1.05
  ) +
  annotate("text",
    x = last_yr + 0.25, y = nf_last, label = nf_end_lab,
    family = fonts$text, size = 3.4, color = col_accent, fontface = "bold", hjust = 0
  ) +
  # Scales
  scale_x_continuous(breaks = seq(2012, 2024, 2), expand = expansion(mult = c(0.02, 0.24))) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 50), expand = expansion(mult = c(0, 0.02))) +
  coord_cartesian(clip = "off") +
  # Labs
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

### |-  preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in", dpi = fig_dpi)


#### 7. Save ----
save_ggplot(plot = p, file = out_file, width = fig_w, height = fig_h,
            units = "in", dpi = fig_dpi)


# 8. HELPER FUNCTIONS DOCUMENTATION ----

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


#### 9. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ───────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Golden Gate 27.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/Puerto_Rico
# date     2026-12-20
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ───────────────────────────────────────────────────────────────────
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
# digest         0.6.39  2025-11-19 [1] CRAN (R 4.6.0)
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
# R.cache        0.17.0  2025-05-02 [1] CRAN (R 4.6.0)
# R.methodsS3    1.8.2   2022-06-13 [1] CRAN (R 4.6.0)
# R.oo           1.27.1  2025-05-02 [1] CRAN (R 4.6.0)
# R.utils        2.13.0  2025-02-24 [1] CRAN (R 4.6.0)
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
# styler         1.11.0  2025-10-13 [1] CRAN (R 4.6.0)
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
# ──────────────────────────────────────────────────────────────────────────────
# > 
