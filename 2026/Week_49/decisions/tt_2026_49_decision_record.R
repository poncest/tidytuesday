## Challenge: #TidyTuesday 2026 week 49
## Data:      Shelter lifesaving by state in 2025
## File:      2026/Week_49/decisions/tt_2026_49_decision_record.R
## Purpose:   build-only evidence behind the copy (Phase 0 first). Not the hero.
##            Every number the copy, the post or the archive cites is printed here,
##            from a run on Steven's machine.
## Author:    Steven Ponce
## Date:      2026-12-07

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, magick, ragg, showtext)
Sys.setlocale("LC_ALL", "en_US.UTF-8")


## 1. READ (every field character, no NA tokens) ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/"
shelter_raw <- read_csv(paste0(tt_url, "shelter_lifesaving.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)

### |- read guard ----
stopifnot(all(map_lgl(shelter_raw, is.character)), nrow(shelter_raw) == 51, n_distinct(shelter_raw$state) == 51)
literal_na <- map_int(shelter_raw, ~ sum(.x == "NA"))
print(literal_na)                                   # all 0
print(map_int(shelter_raw, ~ sum(.x == "")))        # save_rate, save_rate_source: 46 blank = not published


## 2. PHASE 0 (printed even when clean) ----
d <- shelter_raw |>
  mutate(rank = as.integer(rank), gap = as.integer(gap), bound = gap_is_upper_bound == "True",
         share = suppressWarnings(as.numeric(share_of_us_gap_pct)))

### |- (1) field arithmetic ----
stopifnot(identical(d$rank, 1:51), !is.unsorted(d$gap))
print(d |> filter(gap %% 100 != 0) |> select(state, gap, bound))        # only the four "<50" rows (stored as 50)
stopifnot(all((d$no_kill_statewide == "True") == (d$gap == 0)))         # no_kill_statewide = (gap == 0)
national_gap <- 396000                                                  # Best Friends' published national total
share_fail_pub <- d |> filter(!is.na(share), abs(round(gap / national_gap * 100, 1) - share) > 0.051)
share_fail_sum <- d |> filter(!is.na(share), abs(round(gap / sum(gap) * 100, 1) - share) > 0.051)
cat("shares failing vs 396,000:", nrow(share_fail_pub), "| vs column sum:", nrow(share_fail_sum), "\n")  # 0 | 4
stopifnot(nrow(share_fail_pub) == 0)                                    # shares are of the published total

### |- (2) NA meaning ----
print(d |> count(gap_is_upper_bound, no_kill_statewide))
print(d |> filter(save_rate != "") |> select(state, gap, save_rate, save_rate_source))   # 5 states

### |- (3) coverage ----
cat("published save rates:", sum(d$save_rate != ""), "of", nrow(d), "\n")             # 5 of 51

### |- (4) provenance (recorded, not computed) ----
## cleaning.py renames the pinned Wagopedia CSV and drops the published-text column ("<50", "1,200");
## the bound flag carries the same information (upstream compared 2026-12-07: same 51 rows, same order).
## Best Friends: any 12 consecutive months in the last 24 count as current; "2025" is not strictly calendar 2025.
## More than 80% of shelters have current data; the rest are estimated (rankings release, Apr 2, 2026).

### |- (5) tails and ties ----
cat("median", median(d$gap), "| max/median", round(max(d$gap) / median(d$gap), 1), "\n")   # 2000 | 39.4

### |- (6) reconciliation ----
top <- sort(d$gap, decreasing = TRUE)
for (n in c(3, 5, 10)) cat(glue("top {n}: {comma(sum(top[1:n]))} = {round(sum(top[1:n]) / national_gap * 100, 1)}%"), "\n")  # 43.0 / 53.4 / 69.9
cat("column sum:", comma(sum(d$gap)), "| with bounds at 0:", comma(sum(d$gap[!d$bound])), "| vs 396,000\n")  # 395,200 / 395,000
## Disclosure: state rows sum to 395,000-395,200 against the published 396,000 (rounding; not repaired).


## 3. CHECKS BEHIND THE FINDING ----

### |- killed candidate B: gap vs the shortfall the average rate implies (gate G1/G3 failed) ----
## Kept as evidence only. Inputs are published figures; NY/FL intake are Wagopedia-only, GA intake is derived.
implied <- tribble(
  ~unit,      ~gap,   ~sr,   ~sr_half, ~i_lo,          ~i_hi,
  "US",       396000, 0.825, 0.0005,   4735000,        4745000,
  "New York",   2200, 0.89,  0.005,     104000,         105000,
  "Florida",   20000, 0.85,  0.005,     282500,         283500,
  "Georgia",   19800, 0.798, 0.0005,  148750 / 0.7985, 148850 / 0.7975
) |>
  mutate(implied_mid = (0.90 - sr) * (i_lo + i_hi) / 2,
         implied_lo = (0.90 - (sr + sr_half)) * i_lo,
         implied_hi = (0.90 - (sr - sr_half)) * i_hi,
         ratio = gap / implied_mid)
print(implied |> mutate(across(starts_with("implied"), round)))   # US 1.11, NY 2.11, FL 1.41, GA 1.04

### |- the finding: ties, groups and the order inside them ----
ties <- d |> add_count(gap, name = "n_same") |> filter(n_same > 1) |>
  group_by(gap) |>
  summarise(n = n(), ranks = paste(rank, collapse = ","), entries = paste(state, collapse = " | "),
            alphabetical = identical(state, sort(state)), bound = all(bound), .groups = "drop")
print(ties, width = Inf)
n_values   <- n_distinct(d$gap)
n_shared   <- sum(ties$n)
n_groups   <- nrow(ties)
cat("values:", n_values, "| shared entries:", n_shared, "| groups:", n_groups,
    "| alphabetical:", sum(ties$alphabetical), "of", n_groups, "\n")       # 38 | 21 | 8 | 8 of 8
stopifnot(n_values == 38, n_shared == 21, n_groups == 8, all(ties$alphabetical))
cat("chance all 8 alphabetical if random: 1 in", prod(factorial(ties$n)), "\n")   # 110,592 -- evidence for wording, NOT copy
## Kinds: 0 (4, exact: every shelter at 90%+), <50 (4, shared bound), 6 groups of equal rounded estimates (13).
## Distinct values 100+ apart order cleanly at nearest-hundred rounding; the 30 unique entries are
## described as "unique published values", not as resolved underlying ranks (rounding rule undocumented).

### |- lead example, chosen by rule (declared before the build) ----
## Rule: the shared group furthest down the ranking -> 9,700 (39 Oklahoma, 40 Tennessee), an equal
## rounded estimate, so the lead needs no bound or zero qualifier.
stopifnot(identical(ties$gap[which.max(ties$gap)], 9700L))


## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
hero_file <- here::here("2026/Week_49/2026_49.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url", "shelter_raw", "shelter",
          "n_entries", "n_values", "n_shared", "n_unique", "n_groups", "n_shared_states", "n_groups_word", "groups", "lead",
          "title_text", "subtitle_text", "lead_note", "lead_sub", "group_head", "zero_note", "bound_note", "equal_note",
          "strip_head", "strip_note", "index_head", "caption_note", "group_note")
stopifnot(all(take %in% assigned))
h <- new.env()
h$col_label <- "#655C55"                     # subtitle_text names it inside a span
h$comma <- scales::comma
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read and counts ----
stopifnot(nrow(h$shelter_raw) == 51, is.character(h$shelter_raw$rank))
stopifnot(h$n_entries == 51, h$n_values == 38, h$n_shared == 21, h$n_unique == 30,
          h$n_groups == 8, h$n_shared_states == 20, h$n_groups_word == "eight")
stopifnot(identical(h$lead$state, c("Oklahoma", "Tennessee")), all(h$lead$gap == 9700))
stopifnot(all(tapply(h$groups$state, h$groups$gap, function(s) identical(s, sort(s)))))
stopifnot(identical(as.character(table(h$shelter$kind)[c("zero", "bound", "equal", "unique")]), c("4", "4", "13", "30")))

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_remove_all(paste(c(h$title_text, h$subtitle_text, h$lead_note, h$lead_sub, h$group_head, h$group_note,
  h$zero_note, h$bound_note, h$equal_note, h$strip_head, h$strip_note, h$index_head, h$caption_note),
  collapse = " "), "<[^>]+>"))
stopifnot(length(copy_all) == 1)
banned <- c("tie-break", "tiebreak", "broke the tie", "sorted by", "wrong", "error", "killed", "deaths",
            "worst", "best state", "21 states", "hidden", "resolved", "published", "not to scale")
required <- c("alphabetical", "90% save rate", "every shelter at 90% or above", "exact gaps unknown", "u.s.",
              "same reported estimate", "states and dc", "not mean equal underlying", "approximate",
              "upper bound", "each", "reported gap categories",
              "wagopedia's compilation", "wagopedia's numbering", "smallest gap first",
              "names the four no-kill states separately",
              "shown in its rank order", "already in the source list")
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(required))))

### |- title fits on the save device (Big Shoulders, measured) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- grid::convertWidth(grid::grobWidth(grid::textGrob(h$title_text,
  gp = grid::gpar(fontfamily = title_family, fontface = "bold", fontsize = h$title_size))), "in", valueOnly = TRUE)
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72
cat(sprintf("title width %.2f in of %.2f in available\n", title_w, available))
stopifnot(title_w <= available)

### |- saved PNG (judge the written file, not the preview) ----
png_path <- here::here(h$out_file)
png_info <- magick::image_info(magick::image_read(png_path))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(
  png_info$width == round(h$fig_w * h$fig_dpi),
  abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
  round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi
)

cat("hero guards: all passed\n")
