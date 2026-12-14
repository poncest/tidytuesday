## TT 2026 W50 -- decision record (Candidate C election lookup + Candidate A reconciliation)
## Runs top to bottom on clean_table.csv. Prints every number the scorecard cites.
## Matching rule: decisions/tt_2026_50_matching_rule.md (declared before the join).

Sys.setlocale("LC_ALL", "C.UTF-8")
suppressMessages({
  library(readr); library(dplyr); library(stringr); library(tidyr); library(purrr); library(tibble); library(glue)
})

## Default: the same raw TT URL the hero reads. Optional local path as the first arg.
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/"
args <- commandArgs(TRUE)
csv  <- if (length(args)) args[1] else paste0(tt_url, "clean_table.csv")

## 1. READ ----
poty <- read_csv(csv, col_types = cols(.default = col_character()), na = character()) |>
  mutate(yr = as.integer(year), tn = as.integer(times_named))
stopifnot(nrow(poty) == 106, n_distinct(poty$yr) == 100, all(1927:2026 %in% poty$yr))

## 2. EXTERNAL ENRICHMENT: election + term lookup (generator) ----
## Provenance: American Presidency Project, UCSB
##   elections: https://www.presidency.ucsb.edu/data/mandates.php   (read 2026-12-14)
##   terms:     https://www.presidency.ucsb.edu/presidents           (read 2026-12-14)
## Values typed from those pages as written; every name difference handled by
## an explicit alias below (no fuzzy matching).
elections <- tribble(
  ~election, ~winner_src,
  1928, "Herbert Hoover",            1932, "Franklin D. Roosevelt",
  1936, "Franklin D. Roosevelt",     1940, "Franklin D. Roosevelt",
  1944, "Franklin D. Roosevelt",     1948, "Harry S. Truman",
  1952, "Dwight D. Eisenhower",      1956, "Dwight D. Eisenhower",
  1960, "John F. Kennedy",           1964, "Lyndon B. Johnson",
  1968, "Richard Nixon",             1972, "Richard Nixon",
  1976, "Jimmy Carter",              1980, "Ronald Reagan",
  1984, "Ronald Reagan",             1988, "George Bush",
  1992, "William J. Clinton",        1996, "William J. Clinton",
  2000, "George W. Bush",            2004, "George W. Bush",
  2008, "Barack Obama",              2012, "Barack Obama",
  2016, "Donald J. Trump (First term)", 2020, "Joseph R. Biden, Jr.",
  2024, "Donald J. Trump (Second term)"
)
terms <- tribble(
  ~president_src, ~start, ~end,
  "Calvin Coolidge", 1923, 1929,   "Herbert Hoover", 1929, 1933,
  "Franklin D. Roosevelt", 1933, 1945, "Harry S Truman", 1945, 1953,
  "Dwight D. Eisenhower", 1953, 1961, "John F. Kennedy", 1961, 1963,
  "Lyndon B. Johnson", 1963, 1969, "Richard Nixon", 1969, 1974,
  "Gerald R. Ford", 1974, 1977, "Jimmy Carter", 1977, 1981,
  "Ronald Reagan", 1981, 1989, "George Bush", 1989, 1993,
  "William J. Clinton", 1993, 2001, "George W. Bush", 2001, 2009,
  "Barack Obama", 2009, 2017, "Donald J. Trump (1st Term)", 2017, 2021,
  "Joseph R. Biden, Jr.", 2021, 2025, "Donald J. Trump (2nd Term)", 2025, 2026
)
## Aliases: source spelling -> TT name. Reason for each in the comment.
aliases <- c(
  "George Bush"                   = "George H. W. Bush",   # UCSB omits H. W.
  "William J. Clinton"            = "Bill Clinton",        # TT uses common name
  "Donald J. Trump (First term)"  = "Donald Trump",        # term suffix
  "Donald J. Trump (Second term)" = "Donald Trump",
  "Donald J. Trump (1st Term)"    = "Donald Trump",
  "Donald J. Trump (2nd Term)"    = "Donald Trump",
  "Joseph R. Biden, Jr."          = "Joe Biden",           # TT uses common name
  "Harry S Truman"                = "Harry S. Truman",     # presidents page drops the period
  "Gerald R. Ford"                = "Gerald Ford",         # never in TT; kept for completeness
  "Calvin Coolidge"               = "Calvin Coolidge",
  "Herbert Hoover"                = "Herbert Hoover"
)
norm <- function(x) ifelse(x %in% names(aliases), aliases[x], x)
elections <- elections |> mutate(winner = norm(winner_src))
terms     <- terms     |> mutate(president = norm(president_src))

## Validation of the lookup
stopifnot(nrow(elections) == 25, all(elections$election == seq(1928, 2024, 4)),
          nrow(terms) == 18)  # 17 people, Trump twice
# every term year 1927-2026 covered by >= 1 president
yrs_cov <- unlist(map2(terms$start, terms$end, seq))
stopifnot(all(1927:2026 %in% yrs_cov))
# every election winner holds a term starting the next year (or is the incumbent)
chk <- elections |> rowwise() |> mutate(ok = any(terms$president == winner &
          terms$start <= election + 1 & terms$end >= election + 1)) |> ungroup()
stopifnot(all(chk$ok))
# each alias target that is a POTY must match exactly one TT name spelling
tt_names <- unique(poty$name)
used <- unique(c(elections$winner, terms$president))
cat("Lookup names found in TT:", sum(used %in% tt_names), "of", length(used), "\n")
unmatched <- setdiff(used, tt_names)
print(unmatched)
stopifnot(setequal(unmatched, c("Calvin Coolidge", "Herbert Hoover", "Gerald Ford")))  # expected, asserted

## 2b. WRITE THE GENERATED LOOKUP (the hero reads these files, never a typed table) ----
lookup_dir <- here::here("2026/Week_50/data")
dir.create(lookup_dir, showWarnings = FALSE, recursive = TRUE)
write_csv(elections |> select(election, winner, winner_src), file.path(lookup_dir, "tt_2026_50_elections.csv"))
write_csv(terms |> select(president, president_src, start, end), file.path(lookup_dir, "tt_2026_50_terms.csv"))
cat("lookup written:", list.files(lookup_dir, pattern = "^tt_2026_50_"), "\n")

## 3. MATCH TABLE: group rows excluded explicitly (rule: groups never match) ----
indiv <- poty |> filter(gender != "Group, idea or object")
stopifnot(nrow(indiv) == 86, !any(indiv$gender == "Group, idea or object"))
yr_rows <- poty |> summarise(n_rows = n(), names = paste(name, collapse = " + "), .by = yr)
first_named <- indiv |> summarise(first_yr = min(yr), .by = name)

## 4. ELECTION LEDGER (all 25) ----
ledger <- elections |>
  left_join(yr_rows, by = c("election" = "yr"), relationship = "one-to-one") |>
  left_join(first_named, by = c("winner" = "name"), relationship = "many-to-one") |>
  mutate(
    incumbent  = map2_lgl(winner, election, \(w, e) any(terms$president == w & terms$start <= e & terms$end >= e)),
    role       = if_else(incumbent, "incumbent", "president-elect"),
    match      = map2_lgl(winner, election, \(w, e) any(indiv$yr == e & indiv$name == w)),
    shared     = match & n_rows > 1,
    prior_poty = !is.na(first_yr) & first_yr < election,
    first_time = match & !prior_poty
  )
stopifnot(nrow(ledger) == 25, !anyNA(ledger$n_rows), sum(ledger$match) == 14,
          sum(ledger$shared) == 2)
cat("\n== 25-election ledger ==\n")
print(ledger |> select(election, winner, role, poty = names, match, shared, prior_poty),
      n = 25, width = 200)

## 5. ANNUAL RECOGNITION (groups excluded) ----
pres_in_year <- function(y) terms$president[terms$start <= y & terms$end >= y]
yr_tbl <- tibble(yr = 1927:2026) |>
  mutate(
    election_year = yr %in% elections$election,
    eligible   = map(yr, \(y) unique(c(pres_in_year(y), elections$winner[elections$election == y]))),
    recognized = map2_lgl(yr, eligible, \(y, el) any(indiv$name[indiv$yr == y] %in% el))
  )
stopifnot(nrow(yr_tbl) == 100, sum(yr_tbl$election_year) == 25)

## 5a. CHECK 3: election-winner match vs broad recognition in election years ----
cmp <- ledger |> select(election, winner_match = match) |>
  left_join(yr_tbl |> select(yr, broad = recognized), by = c("election" = "yr"))
cat("\n== Election years: winner match vs broad recognition ==\n")
cat("identical:", identical(cmp$winner_match, cmp$broad), "\n")
print(cmp |> filter(winner_match != broad))
stopifnot(identical(cmp$winner_match, cmp$broad))

## 6. BASE RATE ----
rate <- function(df, lo, hi) df |> filter(yr >= lo, yr <= hi) |>
  summarise(n = n(), k = sum(recognized), rate = round(mean(recognized), 3), .by = election_year)
cat("\n== Base rate split at 1976 (declared form: later period, one split) ==\n")
print(bind_rows(rate(yr_tbl, 1927, 1975) |> mutate(period = "1927-75"),
                rate(yr_tbl, 1976, 2026) |> mutate(period = "1976-2026")))

## 7. CUT-POINT SENSITIVITY (declared) ----
cuts <- c(1952, 1960, 1968, 1976, 1984, 1992, 2000)
variant <- function(lg, label) map_dfr(cuts, \(c) tibble(
  variant = label, cut = c,
  before = sprintf("%d/%d", sum(lg$hit[lg$election < c]), sum(lg$election < c)),
  after  = sprintf("%d/%d", sum(lg$hit[lg$election >= c]), sum(lg$election >= c)),
  later_higher = mean(lg$hit[lg$election >= c]) > mean(lg$hit[lg$election < c])))
sens <- bind_rows(
  variant(ledger |> transmute(election, hit = match), "all matches"),
  variant(ledger |> transmute(election, hit = match & !shared), "sole recipients"),
  variant(ledger |> filter(!prior_poty) |> transmute(election, hit = match), "(a) drop winners already POTY"),
  variant(ledger |> transmute(election, hit = first_time), "(b) first-time matches only"))
cat("\n== Cut-point sensitivity (declared) ==\n"); print(sens, n = 40)

## 7a. SURVIVAL CONDITIONS AS DECLARED (rule file) ----
br_1976 <- rate(yr_tbl, 1976, 2026)
cond <- c(
  later_higher_every_cut_all_variants = all(sens$later_higher),
  later_period_election_gt_non = br_1976$rate[br_1976$election_year] > br_1976$rate[!br_1976$election_year]
)
print(cond); stopifnot(all(cond))

## 7b. POST-RESULT CLARIFICATION (added 2026-12-14 after results were seen; logged, not backdated)
## The declared rule tests election > non-election "in the later period" (one split, all
## matches). Section 7's every-cut base-rate check and the variants below go beyond it.
br_cut <- map_dfr(cuts, \(c) yr_tbl |> filter(yr >= c) |>
  summarise(rate = mean(recognized), .by = election_year) |>
  pivot_wider(names_from = election_year, values_from = rate, names_prefix = "e_") |>
  transmute(cut = c, non_election = round(e_FALSE, 3), election = round(e_TRUE, 3)))
cat("\n== Post-result: later-period election vs non-election, every cut ==\n"); print(br_cut)

## 8. REVERSE DENOMINATOR: election-year recognitions / all recognition years ----
rev_den <- function(lo, hi) yr_tbl |> filter(yr >= lo, yr <= hi, recognized) |>
  summarise(recog_years = n(), in_election_years = sum(election_year),
            share_in_election = round(mean(election_year), 3))
cat("\n== Reverse denominator, by period ==\n")
print(bind_rows(rev_den(1927, 1975) |> mutate(period = "1927-75"),
                rev_den(1976, 2026) |> mutate(period = "1976-2026")))
cat("\n== Reverse denominator, cut sweep (before | after) ==\n")
print(map_dfr(cuts, \(c) bind_cols(cut = c,
  rev_den(1927, c - 1) |> rename_with(~ paste0("before_", .x)),
  rev_den(c, 2026) |> rename_with(~ paste0("after_", .x)))), width = 200)
cat("(base share of years that are election years: 25/100 = 0.25)\n")

## 9. ENDPOINT: Dec 2026 vs balanced 2024 ----
cat("\n== Endpoint 2024 (balanced: ends on an election year) ==\n")
print(bind_rows(rate(yr_tbl, 1927, 1975) |> mutate(period = "1927-75"),
                rate(yr_tbl, 1976, 2024) |> mutate(period = "1976-2024"),
                rate(yr_tbl, 2000, 2024) |> mutate(period = "2000-24"),
                rate(yr_tbl, 2000, 2026) |> mutate(period = "2000-26")))
print(bind_rows(rev_den(1976, 2024) |> mutate(period = "1976-2024"),
                rev_den(1976, 2026) |> mutate(period = "1976-2026")))
share_any <- function(lo, hi) yr_tbl |> filter(yr >= lo, yr <= hi) |>
  summarise(years = n(), share = round(mean(recognized), 3), recognized = sum(recognized))
cat("\n== Invariant: share of ALL years with presidential recognition ==\n")
print(bind_rows(share_any(1927, 1975) |> mutate(period = "1927-75"),
                share_any(1976, 2026) |> mutate(period = "1976-2026"),
                share_any(1976, 2024) |> mutate(period = "1976-2024")))

## 10. STREAKS ----
runs <- function(hit) { r <- rle(hit); e <- cumsum(r$lengths)
  tibble(len = r$lengths, to = ledger$election[e], from = ledger$election[e - r$lengths + 1]) |>
    filter(r$values) }
cat("\n== Runs, all matches ==\n"); print(runs(ledger$match))
cat("== Runs, sole recipients ==\n"); print(runs(ledger$match & !ledger$shared))

## 11. CANDIDATE A: counting definitions on identical windows ----
## LIMITATIONS (recorded): (1) TIME's 11 (covers kept, 1920-2019) is unreconciled: two of
## its years cannot be identified from public pages; (2) women_groups is our hand rule,
## not TIME's inclusion list; other group rows' membership is not coded.
win <- list(`1927-2019` = c(1927, 2019), `1927-2026` = c(1927, 2026))
women_groups <- c("American women", "The Whistleblowers", "The Silence Breakers")
stopifnot(all(women_groups %in% poty$name))
countA <- map_dfr(names(win), \(w) {
  lo <- win[[w]][1]; hi <- win[[w]][2]; p <- poty |> filter(yr >= lo, yr <= hi)
  tibble(window = w,
    D1_rows_gender_Woman = sum(p$gender == "Woman"),
    D2_years_woman_alone = p |> filter(gender == "Woman", !yr %in% p$yr[duplicated(p$yr)]) |> nrow(),
    D3_years_with_woman_row = n_distinct(p$yr[p$gender == "Woman"]),
    D4_D3_plus_women_groups = n_distinct(c(p$yr[p$gender == "Woman"], p$yr[p$name %in% women_groups])))
})
cat("\n== Candidate A: women counted four ways ==\n"); print(countA, width = 200)
repA <- map_dfr(list(c(1927, 1949), c(1950, 1974), c(1975, 1999), c(2000, 2026)), \(w) {
  p <- poty |> arrange(yr) |> mutate(rep_name = duplicated(name)) |> filter(yr >= w[1], yr <= w[2])
  tibble(window = paste(w, collapse = "-"), rows = nrow(p),
         R1_repeat_by_name = sum(p$rep_name), R2_times_named_gt1 = sum(p$tn > 1))
})
cat("\n== Candidate A: repeats counted two ways ==\n"); print(repA)


## 12. HERO GUARDS (run AFTER the hero has saved the PNG) ----
hero_file <- here::here("2026/Week_50/2026_50.R")   # promoted from 2026_50_hero.R on 2026-12-14
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url", "elections", "terms",
          "poty", "indiv", "pres_in_year", "years", "cells", "era_ev", "el_hit", "r", "run_end", "runs",
          "streak", "since", "n_other_since", "k_other_since",
          "title_text", "subtitle_text", "era_pct", "era_span", "era_def", "era_n", "era_el", "streak_lab", "since_lab", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
h$poty_raw <- poty                       # same file the record read (hero's tt_url asserted below)
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read, lookup and the hero's own recomputation agree with this record ----
stopifnot(identical(h$tt_url, tt_url))
stopifnot(identical(h$elections$winner, elections$winner), identical(h$terms$president, terms$president))
stopifnot(nrow(h$indiv) == 86, identical(h$years$recognized, yr_tbl$recognized))
stopifnot(nrow(h$cells) == 104, sum(h$cells$state == "outside") == 4,
          setequal(h$cells$yr[h$cells$state == "outside"], c(1924, 1925, 1926, 2027)))

### |- reader-facing numbers ----
stopifnot(identical(h$era_ev$n_yrs, c(49L, 51L)), identical(h$era_ev$n_rec, c(11L, 13L)),
          identical(h$era_ev$n_el, c(12L, 13L)), identical(h$era_ev$n_el_rec, c(4L, 10L)),
          all(h$era_ev$first == c(1927, 1976)), all(h$era_ev$last == c(1975, 2026)))
# rounding agreement: displayed % reproduces from the displayed counts
stopifnot(identical(h$era_ev$pct, round(100 * h$era_ev$n_rec / h$era_ev$n_yrs)), identical(h$era_ev$pct, c(22, 25)))
stopifnot(h$streak$len == 7, h$streak$from == 2000, h$streak$to == 2024)
stopifnot(h$k_other_since == 0, h$n_other_since == 20)
## Shared selections that count (for the website methodology; no longer named on the image)
shared_counted <- indiv |> add_count(yr, name = "n_in_year") |>
  filter(n_in_year > 1, yr %in% yr_tbl$yr[yr_tbl$recognized]) |>
  summarise(who = paste(name, collapse = " with "), .by = yr)
cat("\nShared selections counted:\n"); print(shared_counted)
stopifnot(all(shared_counted$yr == c(1972, 1983, 1998, 2020)))

### |- copy: banned words AND required content, markup stripped, ONE string ----
copy_all <- str_to_lower(str_remove_all(paste(c(h$title_text, h$subtitle_text, h$era_pct, h$era_span, h$era_def, h$era_n,
  h$era_el, h$streak_lab, h$since_lab, h$caption_note), collapse = " "), "<[^>]+>"))
stopifnot(length(copy_all) == 1)
banned <- c("identical", "same rate", "same share", "bias", "because", "media", "favor", "always", "every year",
            "more presidents", "fewer presidents", "trend",
            "kissinger", "andropov", "starr", "harris")              # shared names live in the record, not the image
required <- c("about one year in four", "since 2000", "only happened in election years", "alone or shared",
              "group selections are not counted", "outside the 1927\u20132026 record", "american presidency project",
              "percentages are rounded", "7 in a row", "0 of 20", "11 of 49", "13 of 51", "4 of 12", "10 of 13",
              "of years had a president named", "sitting u.s. president", "election winner",
              "presidential election cycles", "1927\u20131975", "1976\u20132026")
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(required))))

### |- title and subtitle lines fit on the save device (measured) ----
measure_in <- function(txt, family, face, size) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = h$fig_w, height = h$fig_h, units = "in", res = h$fig_dpi)
  dev_id <- dev.cur(); stopifnot(dev_id > 1)
  grid::grid.newpage()
  if (use_showtext) showtext::showtext_begin()
  w <- map_dbl(txt, \(t) grid::convertWidth(grid::grobWidth(grid::textGrob(t,
         gp = grid::gpar(fontfamily = family, fontface = face, fontsize = size))), "in", valueOnly = TRUE))
  if (use_showtext) showtext::showtext_end()
  dev.off(dev_id); w
}
use_showtext <- requireNamespace("showtext", quietly = TRUE)
if (use_showtext) {
  source(here::here("R/utils/fonts.R")); setup_fonts()
  ff <- get_font_families()
  stopifnot(ff$title_1 %in% sysfonts::font_families(), showtext::showtext_opts()$dpi == h$fig_dpi)
} else {
  ff <- list(title_1 = "title_1", subtitle = "subtitle")   # sandbox: same faces registered via systemfonts
}
available <- h$fig_w - (20 + 20) / 72
title_w <- measure_in(str_split_1(h$title_text, "\n"), ff$title_1, "bold", h$title_size)
sub_w   <- measure_in(str_split_1(h$subtitle_text, "\n"), ff$subtitle, "plain", 10.5)
cat(sprintf("title lines %s in; subtitle lines %s in; available %.2f in\n",
            paste(sprintf("%.2f", title_w), collapse = "/"), paste(sprintf("%.2f", sub_w), collapse = "/"), available))
stopifnot(all(title_w <= available), all(sub_w <= available))

### |- saved PNG (judge the written file, not the preview) ----
png_info <- magick::image_info(magick::image_read(here::here(h$out_file)))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(png_info$width == round(h$fig_w * h$fig_dpi), abs(png_info$height - h$fig_h * h$fig_dpi) <= 1)
if (use_showtext) stopifnot(round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi)

cat("hero guards: all passed\n")
cat("\ndecision record: all assertions passed\n")
