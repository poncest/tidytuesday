## Challenge: #TidyTuesday 2026 week 52
## Data:      Open Access Article Processing Charges (Butler et al. 2023, Zenodo)
## File:      2026/Week_52/decisions/tt_2026_52_decision_record.R
## Purpose:   build-only evidence behind the copy. Not the hero.
## Author:    Steven Ponce
## Date:      2026-12-28

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, magick, ragg, showtext)

## 1. READ (every field character, no NA tokens) ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/"
apc_raw <- read_csv(paste0(tt_url, "apc.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)
stopifnot(all(map_lgl(apc_raw, is.character)), nrow(apc_raw) == 18846)
literal_na <- map_int(apc_raw, ~ sum(.x == "NA")); print(literal_na[literal_na > 0]) # notes only

num <- function(x) suppressWarnings(as.numeric(x))
apc <- apc_raw |>
  rename_with(str_trim) |>
  rename(fee_l = `apc_ lower`, fee_u = `apc_ upper`) |>
  mutate(year = as.integer(pub_year), n = num(n_doi), low = num(apc_lower_total) / n, high = num(apc_upper_total) / n,
         fee_l = num(fee_l), fee_u = num(fee_u))
gold <- apc |> filter(oa_status == "gold", low > 0, high > 0)

## 2. PHASE 0 ----
### |- (6) reconciliation with the paper: $1.06B, 505,903 articles, gold $612.5M, hybrid $448.3M ----
print(apc |> summarise(usd_m = sum(low * n) / 1e6, articles = sum(n), .by = oa_status))
stopifnot(sum(apc$n) == 505903, round(sum(apc$low * apc$n) / 1e9, 2) == 1.06)

### |- paper Table 4, average paid gold fee: 2,217 / 1,864 / 1,884 / 2,040 (lower column); same with the upper column ----
avg <- gold |> summarise(lower = sum(low * n) / sum(n), upper = sum(high * n) / sum(n), .by = year) |> arrange(year)
print(avg)
stopifnot(all(round(avg$lower) == c(2217, 1864, 1884, 2040)))
chg <- avg |> filter(year <= 2016) |> summarise(across(c(lower, upper), ~ .x[2] / .x[1] - 1))
cat(sprintf("2015-16: lower %.1f%%, upper %.1f%%, share of the fall that disappears %.0f%%\n",
            100 * chg$lower, 100 * chg$upper, 100 * (1 - chg$upper / chg$lower)))

### |- conversion: 2016 non-integer gold fees = round pounds x 1.3241 (Fed H.10, June 30, 2016: 1.3242) ----
g16 <- apc |> filter(oa_status == "gold", year == 2016, fee_l > 0, fee_l %% 1 > 1e-6) |>
  mutate(gbp = fee_l / 1.3241, conv = abs(round(gbp / 5) * 5 - gbp) < .01)
print(count(g16, conv, apc_lower_source, sort = TRUE))
stopifnot(nrow(g16) == 215, sum(g16$conv) == 205)

### |- archived publisher price page (BMC, Feb 27, 2016): pounds and dollars for the same journals ----
page <- tribble(~k, ~gbp, ~usd,
  "aids research and therapy", 1470, 2300, "algorithms for molecular biology", 1370, 2145,
  "biology direct", 1370, 2145, "biology of sex differences", 1565, 2450,
  "biotechnology for biofuels", 1565, 2450, "bmc bioinformatics", 1370, 2145, "bmc biology", 1780, 2785)
chk <- apc |> filter(oa_status == "gold", year == 2016) |> mutate(k = str_to_lower(source_title)) |> inner_join(page, by = "k")
print(chk |> select(source_title, gbp, usd, fee_l, fee_u))
stopifnot(nrow(chk) == 7, all(abs(chk$fee_l - chk$gbp * 1.3241) < .02), all(chk$fee_u == chk$usd))

## 3. SCORECARD AND ROBUSTNESS ----
### |- killed candidates (hybrid, 2018): uniform prices, unchanged prices ----
hyb <- apc |> filter(oa_status == "hybrid", !is.na(fee_l))
pair <- function(x) { t <- table(x); sum(t * (t - 1)) / (length(x) * (length(x) - 1)) }
h18 <- hyb |> filter(year == 2018); pubs <- sort(unique(h18$parent_publisher))
cat("A. random pair shares a price:", round(pair(h18$fee_l), 3), "\n"); print(map_dbl(set_names(pubs), ~ round(pair(h18$fee_l[h18$parent_publisher != .x]), 3)))
flat <- hyb |> select(source_id, parent_publisher, year, fee_l) |> pivot_wider(names_from = year, values_from = fee_l, names_prefix = "y") |>
  drop_na() |> mutate(same = y2015 == y2018)
cat("B. unchanged 2015-18:", round(mean(flat$same), 3), "\n"); print(map_dbl(set_names(pubs), ~ round(mean(flat$same[flat$parent_publisher != .x]), 3)))

### |- fixed journals and 2015 article counts, 2015 = 100, with each publisher and the two megajournals left out ----
index <- function(d) {
  d |> filter(n_distinct(year) == 4, .by = source_id) |> mutate(q = n[year == 2015], .by = source_id) |>
    summarise(low = sum(low * q), high = sum(high * q), k = n(), .by = year) |> arrange(year) |>
    mutate(across(c(low, high), ~ round(100 * .x / .x[1], 1)))
}
all_j <- index(gold); print(all_j)
print(map(set_names(pubs), ~ index(filter(gold, parent_publisher != .x)) |> filter(year == 2016)) |> list_rbind(names_to = "left_out"))
print(index(filter(gold, !source_id %in% c("22509", "18108"))) |> filter(year == 2016))
stopifnot(all_j$low[2] == 87.6, all_j$high[2] == 101.1)

## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
hero_file <- here::here("2026/Week_52/2026_52.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]])[1] else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url", "apc_raw", "gbp_rate", "fees", "journals",
          "n_journals", "n_two", "n_cut_lower", "n_cut_upper", "n_converted", "n_one_pub", "example", "example_usd", "example_cut",
          "n_col", "dots", "title_text", "subtitle_text", "publisher_note", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- counts ----
j <- h$journals
stopifnot(
  h$n_journals == 338, !anyDuplicated(j$source_id), h$n_cut_lower == 215, h$n_cut_upper == 11,
  h$n_two == 216, h$n_two / h$n_journals > .5,                              # "most of them"
  sum(j$two_prices & j$converted) == 194, 194 / h$n_two > .5,                # "mostly converted pounds"
  h$n_converted == 193, h$n_one_pub == 191, n_distinct(h$fees$parent_publisher) == 5,
  all(j$cut_lower[j$cut_upper]),                                             # the 11 sit inside the 215
  h$example$pounds == 1370, h$example$upper == 2145, h$example$fee_2015 == 2145, h$example$n == 80,
  h$example_usd == 1814, h$example_cut == 15
)
### |- post, takeaway 1: converted journals whose listed dollar price stayed the same or rose ----
listed <- j |> filter(converted) |> summarise(same = sum(abs(upper / fee_2015 - 1) < .001), up = sum(upper / fee_2015 > 1.001), down = sum(upper / fee_2015 < .999))
print(listed)
stopifnot(listed$same == 122, listed$up == 64, listed$down == 8)
### |- "one recorded price for 2015" ----
d15 <- h$fees |> filter(year == 2015, source_id %in% j$source_id)
stopifnot(nrow(d15) == 338, all(abs(d15$lower - d15$upper) < .01))
### |- "mostly listed dollars": the upper record is a whole-dollar price unlike the converted one ----
stopifnot(mean(j$upper[j$two_prices] %% 1 < 1e-6) > .9)
### |- same journal, same spot, both panels ----
spots <- h$dots |> mutate(x0 = if_else(record == "cut_lower", x, x - 55)) |> summarise(spots = n_distinct(round(x0, 6), y), rows = n(), .by = source_id)
stopifnot(nrow(spots) == 338, all(spots$spots == 1), all(spots$rows == 2), !anyDuplicated(h$dots |> select(record, x, y)))

### |- copy ----
hero_text <- str_remove(paste(readLines(hero_file), collapse = " "), "#### 8\\. SESSION INFO.*$") # pasted session info is not ASCII
copy_all <- str_to_lower(str_squish(str_remove_all(paste(c(h$title_text, h$subtitle_text, h$publisher_note, h$caption_note), collapse = " "), "<[^>]+>")))
banned   <- c("springer", "elsevier", "wiley", "sage", "taylor", "biomed", "nature", "error", "mistake", "wrong", "brexit", "cheaper", "colour")
required <- c("list prices, not what authors paid", "193 converted cuts are from a single publisher", "one recorded price for 2015", "most have two for 2016")
stopifnot(length(copy_all) == 1, !any(str_detect(copy_all, fixed(banned))), all(str_detect(copy_all, fixed(required))),
          !str_detect(hero_text, "[^\\x01-\\x7F]"))

### |- title and subtitle fit on the save device (measured, real font) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families(),
          showtext::showtext_opts()$dpi == h$fig_dpi)
measure_in <- function(txt, family, size, face = "bold") {
  grid::convertWidth(grid::grobWidth(grid::textGrob(txt,
    gp = grid::gpar(fontfamily = family, fontface = face, fontsize = size))), "in", valueOnly = TRUE)
}
tmp <- tempfile(fileext = ".png")
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
title_w <- measure_in(h$title_text, title_family, h$title_size)
sub_w   <- map_dbl(str_split_1(h$subtitle_text, "\n"), measure_in, family = get_font_families()$subtitle, size = 14, face = "plain")
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72 # plot.margin l + r in pt -> keep in sync with the hero theme
cat(sprintf("title %.2f in, subtitle lines %s in, of %.2f in available\n", title_w, paste(sprintf("%.2f", sub_w), collapse = " / "), available))
stopifnot(all(title_w <= available))
stopifnot(all(sub_w <= available))

### |- saved PNG (judge the written file, not the preview) ----
png_path <- here::here(h$out_file)
img <- magick::image_read(png_path); png_info <- magick::image_info(img)
cat("PNG", png_info$width, "x", png_info$height, "| saved", format(file.info(png_path)$mtime), "| hero", format(file.info(hero_file)$mtime), "\n")
stopifnot(png_info$width == round(h$fig_w * h$fig_dpi), abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
          file.info(png_path)$mtime >= file.info(hero_file)$mtime)          # a stale PNG fails here
ink <- as.integer(magick::image_data(magick::image_convert(img, colorspace = "gray"), "gray"))[, , 1]
cols <- which(colSums(abs(ink - ink[1, 1]) > 20) > 0); margin_px <- 20 / 72 * h$fig_dpi
cat("ink extent", min(cols), "to", max(cols), "of", png_info$width, "\n")
stopifnot(min(cols) >= margin_px - 3, max(cols) <= png_info$width - margin_px + 3)

cat("hero guards: all passed\n")
