## Challenge: #TidyTuesday 2026 week 51
## Data:      Reported Treasure Finds (DCMS via TidyTuesday)
## File:      2026/Week_51/decisions/tt_2026_51_decision_record.R
## Purpose:   build-only evidence behind the copy (Phase 0 first). Not the hero.
##            Every number the copy, the post or the archive cites is printed here,
##            from a run on Steven's machine.
##            Exploratory simulations (Poisson bands, base-matched random groups, the
##            regional check) stay in the Python files beside this record
##            (tt_2026_51_checks_*.py); they are exploratory evidence, never copy.
## Author:    Steven Ponce
## Date:      2026-12-20

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, glue, scales, here, magick, ragg, showtext, readODS, readxl)
Sys.setlocale("LC_ALL", "en_US.UTF-8")

ods_path <- here::here("2026/Week_51/data/Reported_Treasure_Finds_2024_and_2025_Data_Tables.ods")
xls_path <- here::here("2026/Week_51/data/Summary_of_all_treasure_cases_1997_2008_by_geographic_area__2_.xls")
stopifnot(file.exists(ods_path), file.exists(xls_path))
read_sheet <- function(sheet) {
  readODS::read_ods(ods_path, sheet = sheet, col_names = FALSE, col_types = NA) |>
    mutate(across(everything(), as.character))
}


## 1. READ (every field character, no NA tokens) ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-22/"
treasure_raw <- read_csv(paste0(tt_url, "treasure.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)

### |- read guard ----
stopifnot(all(map_lgl(treasure_raw, is.character)), nrow(treasure_raw) == 2150)
literal_na <- map_int(treasure_raw, ~ sum(.x == "NA"))
print(literal_na)                         # all zero
stopifnot(all(literal_na == 0), all(map_int(treasure_raw, ~ sum(.x == "")) == 0))
tt <- treasure_raw |> mutate(Year = as.integer(Year), n = as.integer(n))
stopifnot(!anyDuplicated(tt[c("Country", "Area", "Year")]), all(tt$n >= 0))


## 2. PHASE 0 (printed even when clean) ----

### |- (4) provenance: the DCMS county tables (Tables 1b-1d), 'x' = unavailable ----
county_table <- function(sheet, country) {
  raw <- read_sheet(sheet)
  hdr <- which(raw[[1]] == "County")[1]
  stopifnot(!is.na(hdr))
  names(raw) <- as.character(unlist(raw[hdr, ]))
  raw[(hdr + 1):nrow(raw), ] |>
    filter(!is.na(County), County != "") |>
    rename(`2025` = `2025 (prov.)`) |>
    mutate(Area = str_remove_all(County, "\\s*(\\([^)]*\\)|\\[[^]]*\\])"), Country = country) |>
    pivot_longer(`2012`:`2025`, names_to = "Year", values_to = "raw") |>
    mutate(Year = as.integer(Year), available = raw != "x", n = suppressWarnings(as.integer(raw)))
}
wb <- bind_rows(county_table("Table_1b", "England"), county_table("Table_1c", "Wales"),
                county_table("Table_1d", "Northern Ireland"))
cat("\nworkbook county cells:", nrow(wb), "| 'x' cells:", sum(!wb$available), "\n")
print(wb |> filter(!available) |> select(Area, Year))
stopifnot(nrow(wb) == 1078, sum(!wb$available) == 3,
          setequal(wb$Year[!wb$available], 2012:2014), all(wb$Area[!wb$available] == "Rutland"))

### |- (6) reconciliation: TidyTuesday v DCMS, cell by cell ----
rec <- wb |> left_join(tt, by = c("Area", "Country", "Year"), suffix = c("_wb", "_tt"))
stopifnot(!any(is.na(rec$n_tt)))
cat("numeric cells:", sum(rec$available), "| mismatches:", sum(rec$available & rec$n_wb != rec$n_tt), "\n")
stopifnot(sum(rec$available) == 1075, sum(rec$available & rec$n_wb != rec$n_tt) == 0)

### |- (2) NA meaning: zeros in the TidyTuesday file that DCMS never reported ----
tt_c <- tt |> filter(Year >= 2012)
pad_c <- tt_c |> anti_join(wb, by = c("Area", "Country", "Year"))
x_to_0 <- rec |> filter(!available)
cat("2012-25 rows not in the workbook:", nrow(pad_c), "(all zero:", all(pad_c$n == 0), ") |",
    "'x' cells read as 0:", nrow(x_to_0), "| artificial zeros 2012-25:", nrow(pad_c) + nrow(x_to_0), "\n")
print(sort(unique(pad_c$Area)))
stopifnot(nrow(pad_c) == 126, all(pad_c$n == 0), all(x_to_0$n_tt == 0), nrow(pad_c) + nrow(x_to_0) == 129)
only_new <- tt |> filter(Year <= 2008) |> group_by(Country, Area) |> filter(all(n == 0)) |>
  ungroup() |> distinct(Country, Area)
cat("areas all-zero 1998-2008 (padding of areas that exist only in 2012-25):", nrow(only_new), "\n")
print(only_new$Area)
stopifnot(nrow(only_new) == 11)

### |- (6) national totals: Table 1a v TidyTuesday all-row sums ----
t1a <- read_sheet("Table_1a")
hdr <- which(t1a[[1]] == "Country")[1]
yrs <- as.character(unlist(t1a[hdr, -1]))
tot <- t1a[hdr + 1, -1] |> unlist() |> as.integer()
table_1a <- tibble(Year = as.integer(str_sub(yrs, 1, 4)), overall = tot)
nat_tt <- tt |> filter(Year >= 2012) |> summarise(tt_sum = sum(n), .by = Year)
nat_chk <- table_1a |> left_join(nat_tt, by = "Year")
print(nat_chk)
stopifnot(all(nat_chk$overall == nat_chk$tt_sum))

### |- (6) historical workbook: 2003 Wales detail v published total ----
hx <- read_excel(xls_path, col_names = FALSE, col_types = "text")
wales_rows <- which(hx[[1]] == "Bridgend"):(which(hx[[1]] == "Wales") - 1)
col_2003 <- 9                                     # columns: area, 1997(1), 1997(2), 1998 ... 2004 in row 3
stopifnot(hx[[col_2003]][3] == "2003")
wales_detail_2003 <- sum(as.integer(hx[[col_2003]][wales_rows]), na.rm = TRUE)
wales_pub_2003 <- as.integer(hx[[col_2003]][which(hx[[1]] == "Wales")])
total_pub_2003 <- as.integer(hx[[col_2003]][which(hx[[1]] == "Total")])
cat("2003: Wales detail", wales_detail_2003, "v published", wales_pub_2003, "| published total", total_pub_2003, "\n")
stopifnot(wales_detail_2003 == 26, wales_pub_2003 == 19, total_pub_2003 == 420)
## Routing: padded zeros and 'x' -> Constraint (no zero from the TT file is read as "no finds");
## 2003 -> quarantined from claims on reconciled totals; 1998-2008 context only.


## 3. EVIDENCE SCORECARD / ROBUSTNESS CHECKS (criteria declared in the evaluation file first) ----

### |- comparison population: source cells only, Unknown excluded, harmonized units ----
units <- wb |> filter(available, Area != "Unknown", Year <= 2025) |>
  mutate(unit = case_match(Area, "Rutland" ~ "Leicestershire", "Somerset" ~ "Gloucestershire", .default = Area)) |>
  summarise(n = sum(n), .by = c(Country, unit, Year))
nat <- table_1a |> rename(national = overall)
windows <- tribble(
  ~window,                  ~b,                ~l,
  "primary 12-14 v 22-24",  2012:2014,         2022:2024,
  "12-13 v 23-24",          2012:2013,         2023:2024,
  "12-14 v 21-23",          2012:2014,         2021:2023,
  "13-15 v 22-24",          2013:2015,         2022:2024,
  "12-14 v 23-25 (prov.)",  2012:2014,         2023:2025
)
win_tbl <- function(b, l) {
  units |> summarise(base = mean(n[Year %in% b]), late = mean(n[Year %in% l]), .by = c(Country, unit))
}
nat_ratio <- function(b, l) mean(nat$national[nat$Year %in% l]) / mean(nat$national[nat$Year %in% b])

### |- headline: national rise and Norfolk ----
wp <- win_tbl(2012:2014, 2022:2024)
nat_b <- mean(nat$national[nat$Year %in% 2012:2014]); nat_l <- mean(nat$national[nat$Year %in% 2022:2024])
R_nat <- nat_l / nat_b
nf <- wp |> filter(unit == "Norfolk")
cat(sprintf("\nnational %.1f -> %.1f (R %.4f, +%.1f%%); Norfolk %.1f -> %.1f (ratio %.3f)\n",
            nat_b, nat_l, R_nat, 100 * (R_nat - 1), nf$base, nf$late, nf$late / nf$base))
stopifnot(nat_b == 997, nat_l == 1419, round(100 * (R_nat - 1)) == 42,
          round(nf$base) == 116, round(nf$late) == 114)

### |- F2 Norfolk below the benchmark in every window, with and without Norfolk in it ----
f2 <- windows |> mutate(res = map2(b, l, \(b, l) {
  t <- win_tbl(b, l); n <- t |> filter(unit == "Norfolk")
  nfb <- mean(units$n[units$unit == "Norfolk" & units$Year %in% b])
  R <- nat_ratio(b, l)
  R_ex <- (mean(nat$national[nat$Year %in% l]) - n$late) / (mean(nat$national[nat$Year %in% b]) - n$base)
  hi95 <- qpois(0.975, n$late * length(l)) / length(l)              # exploratory scale
  tibble(norfolk_ratio = n$late / n$base, R = R, R_ex_norfolk = R_ex,
         expected = n$base * R, expected_ex = n$base * R_ex, actual = n$late, own_hi95 = hi95)
})) |> select(window, res) |> unnest(res)
print(f2, width = Inf)
stopifnot(all(f2$norfolk_ratio < f2$R), all(f2$R_ex_norfolk > f2$R), all(f2$own_hi95 < f2$expected))

### |- yearly counterfactual (the hero's dashed line) ----
cf <- nat |> filter(Year <= 2024) |>
  left_join(units |> filter(unit == "Norfolk") |> select(Year, norfolk = n), by = "Year") |>
  mutate(at_rate = nf$base * national / nat_b, at_rate_ex = nf$base * (national - norfolk) / (nat_b - nf$base))
print(cf |> mutate(across(starts_with("at_"), \(x) round(x, 1))))
stopifnot(cf$norfolk[cf$Year == 2024] == 138, round(cf$at_rate[cf$Year == 2024]) == 179)
cat("years Norfolk at/above the national-rate line:", cf$Year[cf$norfolk >= cf$at_rate], "\n")

### |- Norfolk led the county counts (whole series, margins printed) ----
lead <- tt |> filter(Year %in% 2012:2024) |> arrange(Year, desc(n)) |>
  summarise(leader = first(Area), top = first(n), runner = nth(Area, 2), second = nth(n, 2), .by = Year) |>
  mutate(margin = top - second)
print(lead)
stopifnot(sum(lead$leader == "Norfolk") == 12, all(lead$margin > 0), lead$leader[lead$Year == 2019] == "Hampshire")

### |- F1 where the growth went (worded as mixed) ----
f1 <- windows |> mutate(res = map2(b, l, \(b, l) {
  t <- win_tbl(b, l) |> mutate(diff = late - base) |> arrange(desc(diff)); net <- sum(t$diff)
  t2 <- t[-1, ]
  tibble(net = net, largest = t$unit[1], largest_share = 100 * t$diff[1] / net,
         top5_pct = 100 * sum(t$diff[1:5]) / net, rose_base5_pct = 100 * mean(t$diff[t$base >= 5] > 0),
         top5_wo_largest = 100 * sum(t2$diff[1:5]) / sum(t2$diff), rose_wo_largest = 100 * mean(t2$diff[t2$base >= 5] > 0))
})) |> select(window, res) |> unnest(res)
print(f1, width = Inf)
stopifnot(all(f1$largest == "Hampshire"), round(f1$top5_pct[1], 1) == 45.1, round(f1$rose_base5_pct[1]) == 80)

### |- S2 (optional exhibit) population and split, national benchmark ----
s2 <- wp |> filter(base >= 5) |> mutate(excess = late - base * R_nat)
cat(sprintf("S2: %d areas with base >= 5 (of %d with any finds in 2012-14); %.1f%% of national 2022-24 finds; above %d, below %d\n",
            nrow(s2), sum(wp$base > 0), 100 * sum(s2$late) / nat_l, sum(s2$excess > 0), sum(s2$excess < 0)))
print(s2 |> arrange(desc(abs(excess))) |> slice_head(n = 6))
stopifnot(nrow(s2) == 40, sum(wp$base > 0) == 66, round(100 * sum(s2$late) / nat_l, 1) == 93.5,
          sum(s2$excess > 0) == 20, sum(s2$excess < 0) == 20)

### |- shared-component check (why S2 plots late v base, not a ratio) ----
mid <- units |> filter(Year %in% 2015:2017) |> summarise(mid = mean(n), .by = c(Country, unit))
dep <- s2 |> left_join(mid, by = c("Country", "unit"))
cat(sprintf("corr(log base, log ratio) %.3f | corr(log 2015-17, log ratio) %.3f\n",
            cor(log(dep$base), log(dep$late / dep$base)), cor(log(dep$mid), log(dep$late / dep$base))))

### |- Wales (supporting finding, website only): descriptive ratios ----
wal <- windows |> mutate(res = map2(b, l, \(b, l) {
  t <- win_tbl(b, l); w <- t |> filter(Country == "Wales"); e <- t |> filter(Country == "England")
  top <- w |> mutate(d = late - base) |> slice_max(d, n = 1, with_ties = FALSE)
  w2 <- w |> filter(unit != top$unit)
  tibble(wales_ratio = sum(w$late) / sum(w$base), england_ratio = sum(e$late) / sum(e$base),
         largest = top$unit, wales_wo_largest = sum(w2$late) / sum(w2$base))
})) |> select(window, res) |> unnest(res)
print(wal)
stopifnot(all(wal$wales_ratio > wal$england_ratio), all(wal$wales_wo_largest > wal$england_ratio))


## 4. HERO GUARDS (run AFTER the hero has saved the PNG) ----
hero_file <- here::here("2026/Week_51/2026_51.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url",
          "yrs_base", "yrs_late", "treasure", "national", "nat_base", "nat_late", "nat_pct",
          "norfolk", "nf_base", "nf_late", "plot_df", "leaders", "n_years", "nf_led",
          "last_yr", "nf_last", "rate_last", "gap_last", "gap_word", "bench_pct", "col_accent",
          "base_span", "late_span", "title_text", "subtitle_text", "avg_base_lab", "avg_late_lab", "gap_lab",
          "nf_end_lab", "rate_end_lab", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
h$treasure_raw <- treasure_raw                     # same file (hero's tt_url asserted below)
h$col_accent <- "#722F37"
for (nm in setdiff(take, "col_accent")) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read and the hero's own numbers agree with this record ----
stopifnot(identical(h$tt_url, tt_url))
stopifnot(h$nat_base == nat_b, h$nat_late == nat_l, h$nat_pct == 42,
          h$nf_base == nf$base, h$nf_late == nf$late, h$nf_led == 12, h$n_years == 13,
          h$last_yr == 2024, h$nf_last == 138, h$rate_last == 179)
stopifnot(isTRUE(all.equal(h$plot_df$at_national_rate, cf$at_rate)))
stopifnot(!any(h$treasure$Year == 2025))

### |- 2024 gap bracket: conditional word, label agrees with the displayed end values ----
gap_raw <- cf$at_rate[cf$Year == 2024] - cf$norfolk[cf$Year == 2024]
cat(sprintf("2024 gap: %.2f unrounded; displayed %d - %d = %d (%s)\n", gap_raw, h$rate_last, h$nf_last, h$gap_last, h$gap_word))
stopifnot(h$gap_last == h$rate_last - h$nf_last, h$gap_last == round(gap_raw), h$gap_last == 41,
          h$gap_word == if_else(gap_raw > 0, "fewer", "more"), h$gap_word == "fewer")

### |- dashed-line endpoint: its own rise, from the national index and from the drawn line ----
bench_raw <- 100 * (nat$national[nat$Year == 2024] / nat_b - 1)
bench_line <- 100 * (cf$at_rate[cf$Year == 2024] / nf$base - 1)
cat(sprintf("2024 benchmark rise: %.2f%% (national index), %.2f%% (drawn line); label +%d%%\n", bench_raw, bench_line, h$bench_pct))
stopifnot(h$bench_pct == round(bench_raw), h$bench_pct == round(bench_line), h$bench_pct == 54,
          h$bench_pct > h$nat_pct)                       # the label explains why 179 exceeds 116 x 1.42

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_remove_all(
  paste(c(h$title_text, h$subtitle_text, h$avg_base_lab, h$avg_late_lab, h$gap_lab, h$nf_end_lab, h$rate_end_lab, h$caption_note),
        collapse = " "), "<[^>]+>"))
stopifnot(length(copy_all) == 1)
banned <- c("britain", "uk ", "united kingdom", "declin", "fell", "most treasure", "treasure found",
            "because", "caused", "lockdown", "significant", "unusual", "every area", "forecast", "predict",
            "missing", "lost", "shortfall", "should have", "burgundy",
            "norfolk reported", " \u2013 ", "colour", "centre", "favour", "organis", "licence", "programme")   # American English
required <- c("reported treasure finds rose by 42%", "didn't keep pace", "england, wales, and northern ireland",
              "compares average finds a year in 2012\u201314 and 2022\u201324",
              "norfolk had the most reported finds in 12 of the 13 years shown",
              "solid line: norfolk's reported finds each year",
              "dashed line: the national total's path, scaled to norfolk's 2012\u201314 average",
              "(where norfolk would be at the national rate)",
              "2012\u201314 average: 116", "2012\u201314 average: 116\n(benchmark baseline)", "2022\u201324 average: 114",
              "41 fewer reported finds\nthan the benchmark", "norfolk: 138 in 2024", "2024 benchmark: 179\n(+54% vs. 2012\u201314 average)",
              "reported finds, not all treasure in the ground", "no recorded area", "2025 (provisional) not shown")
hit_b <- banned[str_detect(copy_all, fixed(banned))]; miss_r <- required[!str_detect(copy_all, fixed(required))]
if (length(hit_b) || length(miss_r)) { print(hit_b); print(miss_r) }
stopifnot(!length(hit_b), !length(miss_r))

### |- rounding agreement: displayed averages reproduce, the 42% reproduces from the displayed base ----
stopifnot(round(h$nf_base) == 116, round(h$nf_late) == 114, round(100 * (h$nat_late / h$nat_base - 1)) == h$nat_pct)

### |- title fits on the save device (measured, real font) ----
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
title_w <- measure_in(h$title_text, family = title_family, size = h$title_size)
showtext::showtext_end(); dev.off(dev_id)
available <- h$fig_w - (20 + 20) / 72   # plot.margin l + r in pt (hero theme: margin(14, 20, 8, 20))
cat(sprintf("title line width %.2f in of %.2f in available\n", title_w, available))
stopifnot(all(title_w <= available))
## subtitle: plain element_text with explicit \n (it does not wrap): every line must fit
ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
dev_id <- dev.cur(); stopifnot(dev_id > 1)
grid::grid.newpage(); showtext::showtext_begin()
sub_w <- map_dbl(str_split_1(h$subtitle_text, "\n"), measure_in, family = get_font_families()$subtitle,
                 size = 10.5, face = "plain")
showtext::showtext_end(); dev.off(dev_id)
cat(sprintf("subtitle line widths %s in of %.2f in\n", paste(sprintf("%.2f", sub_w), collapse = " / "), available))
stopifnot(length(sub_w) == 3, all(sub_w <= available))

### |- saved PNG (judge the written file, not the preview) ----
png_path <- here::here(h$out_file)
png_info <- magick::image_info(magick::image_read(png_path))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(
  png_info$width == round(h$fig_w * h$fig_dpi),
  abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
  round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi
)

### |- labels fit: no ink in the outer plot margin (20 pt = 89 px at 320 dpi) on any side ----
px <- as.integer(magick::image_data(magick::image_read(png_path), "rgb"))      # height x width x 3
bg <- c(245, 243, 238)                                                         # get_theme_colors()$background #F5F3EE
ink <- abs(px[, , 1] - bg[1]) + abs(px[, , 2] - bg[2]) + abs(px[, , 3] - bg[3]) > 30
cols <- which(colSums(ink) > 0); rows <- which(rowSums(ink) > 0)
margin_px <- round(20 / 72 * h$fig_dpi)
cat(sprintf("ink extent: x %d-%d of %d, y %d-%d of %d; side margin %d px\n",
            min(cols), max(cols), png_info$width, min(rows), max(rows), png_info$height, margin_px))
stopifnot(min(cols) >= margin_px - 2, max(cols) <= png_info$width - margin_px + 2)

cat("hero guards: all passed\n")
