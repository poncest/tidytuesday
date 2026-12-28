## Challenge: #TidyTuesday 2026 week 52
## Data:      Open Access Article Processing Charges (Butler et al. 2023, Zenodo, via TidyTuesday)
## Author:    Steven Ponce
## Date:      2026-12-28

## NOTE: This script uses custom helper functions for theming and formatting.
##       See "HELPER FUNCTIONS DOCUMENTATION" section at the end for details
## Checks behind the copy and the figure (two price records, conversion rate, counts,
## leave-one-out, journal matching across panels, copy, title fit, export):
##            2026/Week_52/decisions/tt_2026_52_decision_record.R, section "HERO GUARDS".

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
fig_w    <- 7.5
fig_h    <- 8.75
fig_dpi  <- 320
out_file <- "2026/Week_52/2026_52.png"

### |- fonts (before titles) ----
setup_fonts()
fonts <- get_font_families()
title_family <- fonts$title_1
title_size   <- 32


#### 2. Load data ----
## Every field as character, no NA tokens. Convert types in TIDY.
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/"
apc_raw <- read_csv(paste0(tt_url, "apc.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)


#### 3. Explore data ----
glimpse(apc_raw)


#### 4. Tidy data ----
## Where two sources disagree, the data keeps both: a lower and an upper price.
gbp_rate <- 1.3241 # dollars per pound in the 2016 records (Federal Reserve, June 30, 2016: 1.3242)

fees <- apc_raw |>
  rename_with(str_trim) |>
  rename(price_lower = `apc_ lower`) |>
  mutate(
    year  = as.integer(pub_year),
    n     = as.numeric(n_doi),
    lower = as.numeric(apc_lower_total) / n,
    upper = as.numeric(apc_upper_total) / n,
    price = parse_double(price_lower, na = unique(str_subset(price_lower, "[^0-9.]")))
  ) |>
  filter(oa_status == "gold", lower > 0, upper > 0)

### |- journals with a price in both years ----
journals <- inner_join(
  fees |> filter(year == 2016) |> select(source_id, source_title, parent_publisher, price, lower, upper),
  fees |> filter(year == 2015) |> select(source_id, fee_2015 = lower),
  by = "source_id"
) |>
  mutate(
    cut_lower  = lower / fee_2015 < 0.999,
    cut_upper  = upper / fee_2015 < 0.999,
    two_prices = abs(lower - upper) > 0.01,
    pounds     = price / gbp_rate,
    converted  = !is.na(price) & price %% 1 > 1e-6 & abs(round(pounds / 5) * 5 - pounds) < 0.01
  )

n_journals  <- nrow(journals)
n_two       <- sum(journals$two_prices)
n_cut_lower <- sum(journals$cut_lower)
n_cut_upper <- sum(journals$cut_upper)
n_converted <- sum(journals$cut_lower & journals$converted)
n_one_pub   <- journals |> filter(cut_lower, converted) |> count(parent_publisher) |> pull(n) |> max()

### |- the example: the most common converted case ----
example <- journals |>
  filter(converted) |>
  count(pounds = round(pounds), upper, fee_2015, sort = TRUE) |>
  slice_head(n = 1)
example_usd <- round(example$pounds * gbp_rate)
example_cut <- round(100 * (1 - example_usd / example$fee_2015))

### |- dot positions: one order, reused in both panels ----
n_col <- 26
dots <- journals |>
  arrange(desc(cut_upper), desc(cut_lower), source_id) |>
  mutate(i = row_number() - 1, col = i %% n_col, row = i %/% n_col) |>
  pivot_longer(c(cut_lower, cut_upper), names_to = "record", values_to = "cut") |>
  mutate(
    x = if_else(record == "cut_lower", 0, 55) + 0.9 + col * 1.7,
    y = 56.4 - row * 1.72
  )


#### 5. Chart parameters ----

### |- plot aesthetics ----
clrs <- get_theme_colors(
  palette = list(
    accent  = "#722F37",
    context = "#C9C4BA",
    outline = "#8C847C"
  )
)
col_ink     <- clrs$title
col_label   <- clrs$label
col_second  <- clrs$caption
col_accent  <- clrs$palette$accent
col_context <- clrs$palette$context
col_outline <- clrs$palette$outline

### |- number formats ----
usd <- label_dollar(accuracy = 1)
gbp <- label_dollar(prefix = "\u00a3", accuracy = 1)

### |- titles and caption ----
title_text <- glue("Did {n_cut_lower} journals cut their prices, or {n_cut_upper}?")

subtitle_text <- glue(
  "Same {n_journals} open access journals. Each has one recorded price for 2015,\n",
  "but most have two for 2016, and the answer depends on which you keep.\n",
  "These are list prices, not what authors paid."
)

publisher_note <- glue(
  "{n_one_pub} of the {n_converted} converted cuts are from a single publisher, out of five."
)

caption_note <- "Journals that charged a fee in both years. Any fall in the recorded price counts as a cut."

caption_text <- paste0(
  caption_note, "<br>",
  create_social_caption(
    tt_year = 2026,
    tt_week = 52,
    source_text = "Butler et al. (2023), Zenodo"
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
      family = fonts$subtitle, size = 14, color = col_second,
      lineheight = 1.25, margin = margin(b = 16)
    ),
    plot.caption = element_textbox_simple(
      family = fonts$caption, size = 7.2, color = col_second,
      lineheight = 1.35, margin = margin(t = 10)
    ),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    axis.ticks.length = unit(0, "pt"),
    plot.margin = margin(14, 20, 8, 20)
  )
)

theme_set(weekly_theme)


#### 6. Plot ----

### |- text helper: one place for family and size ----
add_text <- function(x, y, label, size = 12.5, color = col_label, face = "plain",
                     family = fonts$text, hjust = 0, vjust = 0.5) {
  annotate("text",
    x = x, y = y, label = label, size = size / .pt, color = color, fontface = face,
    family = family, hjust = hjust, vjust = vjust, lineheight = 1.15
  )
}

p <- ggplot(dots) +
  # Dot fields
  geom_point(
    aes(x, y, fill = cut, color = cut),
    shape = 21, size = 1.95, stroke = 0.3
  ) +
  # Panel headings
  add_text(0, 79.5, "Mostly converted pounds", 15.5, col_ink, "bold") +
  add_text(0, 75.8, "the lower of two prices") +
  add_text(55, 79.5, "Mostly listed dollars", 15.5, col_ink, "bold") +
  add_text(55, 75.8, "the higher of two prices") +
  # Counts
  add_text(0, 66, n_cut_lower, 66, col_accent, "bold", title_family) +
  add_text(19.5, 66, glue("of {n_journals} show a cut;\n{n_converted} involve prices\nconverted from pounds"), 12.5, col_ink) +
  add_text(55, 66, n_cut_upper, 66, col_accent, "bold", title_family) +
  add_text(65.5, 66, glue("of {n_journals}\nshow a cut"), 12.5, col_ink) +
  # Key
  annotate("point", x = 0.9, y = 31.4, shape = 21, size = 1.95, stroke = 0.3, fill = col_accent, color = col_accent) +
  add_text(2.8, 31.4, "cut") +
  annotate("point", x = 11.1, y = 31.4, shape = 21, size = 1.95, stroke = 0.3, fill = col_context, color = col_outline) +
  add_text(13, 31.4, "same or higher") +
  add_text(55, 31.4, "one dot = the same journal in both") +
  # Example: one price list, two records
  add_text(49.5, 25, glue("Most common case: {usd(example$fee_2015)} in 2015. The 2016 price list says"), hjust = 0.5) +
  add_text(49.5, 20.4, glue("{gbp(example$pounds)} or {usd(example$upper)}"), 27, col_ink, "bold", title_family, hjust = 0.5) +
  annotate("segment", x = c(49.5, 22, 22, 77), xend = c(49.5, 77, 22, 77), y = c(17.4, 16, 16, 16), yend = c(16, 16, 14.6, 14.6), color = col_outline, linewidth = 0.4) +
  add_text(22, 11.6, usd(example_usd), 27, col_accent, "bold", title_family, hjust = 0.5) +
  add_text(22, 7.2, glue("converted: looks like a {example_cut}% cut"), hjust = 0.5) +
  add_text(77, 11.6, usd(example$upper), 27, col_ink, "bold", title_family, hjust = 0.5) +
  add_text(77, 7.2, "listed: no change", hjust = 0.5) +
  # Publisher concentration
  add_text(0, 1.2, publisher_note) +
  # Scales
  scale_fill_manual(values = c(`TRUE` = col_accent, `FALSE` = col_context), guide = "none") +
  scale_color_manual(values = c(`TRUE` = col_accent, `FALSE` = col_outline), guide = "none") +
  coord_cartesian(xlim = c(0, 100), ylim = c(-0.8, 81.5), expand = FALSE, clip = "off") +
  # Labs
  labs(title = title_text, subtitle = subtitle_text, caption = caption_text)

### |-  preview ----
p + ggview::canvas(width = fig_w, height = fig_h, units = "in", dpi = fig_dpi)


#### 7. Save ----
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
# List only the functions this script actually calls.
#
# -----------------------------------------------------------------------------
# VIEW SOURCE CODE:
# -----------------------------------------------------------------------------
# All helper functions are open source on GitHub:
# https://github.com/poncest/tidytuesday/tree/main/R
#
## ============================================================================ ##


#### 8. SESSION INFO ----
sessioninfo::session_info(include_base = TRUE)

# ─ Session info ────────────────────────────────────────────────────────────────────────────────────
# setting  value
# version  R version 4.6.1 (2026-06-24)
# os       macOS Golden Gate 27.3
# system   aarch64, darwin23
# ui       RStudio
# language (EN)
# collate  en_US.UTF-8
# ctype    en_US.UTF-8
# tz       America/Puerto_Rico
# date     2026-12-28
# rstudio  2026.11.0+203 Montauk Daisy (desktop)
# pandoc   NA
# quarto   1.9.38 @ /usr/local/bin/quarto
# 
# ─ Packages ────────────────────────────────────────────────────────────────────────────────────────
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
# ───────────────────────────────────────────────────────────────────────────────────────────────────
# > 
