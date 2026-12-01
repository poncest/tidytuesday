## Challenge: #TidyTuesday 2026 week 48
## Data:      Documented Catholic Miracles
## File:      2026/Week_48/decisions/tt_2026_48_decision_record.R
## Purpose:   build-only evidence behind the copy (Phase 0 first). Not the hero.
## Author:    Steven Ponce
## Date:      2026-11-30

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse)

## 1. READ (every field character, no NA tokens) ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"
raw <- read_csv(paste0(tt_url, "catholic_miracles.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)

na_tokens <- raw |> summarise(across(everything(), ~ sum(.x == "NA"))) |> unlist()
print(na_tokens)
stopifnot(nrow(raw) == 1990, n_distinct(raw$event_id) == 1990)

d <- raw |>
  mutate(
    across(everything(), ~ na_if(.x, "NA")),
    across(c(year, century), as.numeric),
    id_n = as.integer(str_sub(event_id, 5))
  )

## 2. PHASE 0 ----

### |- (1) field arithmetic ----
# century is floor(year / 100) + 1 in cleaning.R (1200 -> 13), NOT ceiling(year / 100);
# a ceiling() test flags every year divisible by 100 as a false mismatch
stopifnot(all(d$century == floor(d$year / 100) + 1))
cat("years divisible by 100 (a ceiling() check would flag these):", sum(d$year %% 100 == 0), "\n")

# Marian rows come from two scraped tables, in bind order:
#   ids 1-679   = approved/traditional pages (status hard-coded)
#   ids 680-1479 = since-1900 index (status scraped)
marian <- d |>
  filter(category == "Marian Apparition") |>
  mutate(table = if_else(approval_status %in% "Approved (traditional/episcopal)",
    "approved pages", "since-1900 index"
  ))

marian |>
  summarise(n = n(), id_min = min(id_n), id_max = max(id_n),
            year_min = min(year), year_max = max(year), .by = table) |>
  print()

# year = first digit run of the raw date (str_extract("\\d{1,4}")): day numbers leak in
bad_year_modern <- marian |> filter(table == "since-1900 index", year < 1900)
cat("since-1900 index rows with year < 1900:", nrow(bad_year_modern), "of",
    sum(marian$table == "since-1900 index"), "\n")
print(range(bad_year_modern$year))
stopifnot(nrow(bad_year_modern) == 245, max(bad_year_modern$year) == 31)

# the same fault elsewhere: stigmata pages start at 1200
d |>
  summarise(n = n(), under_1000 = sum(year < 1000), under_100 = sum(year < 100), .by = category) |>
  print()

### |- (2) NA meaning ----
d |> summarise(across(c(city, country, person_involved, title, details, approval_status),
                      ~ sum(is.na(.x))), .by = category) |> print(width = Inf)
# approval_status NA = stigmata + images, hard-coded NA in cleaning.R (the source column was not scraped)

### |- (3) coverage ----
d |> count(category, sort = TRUE) |> print()
d |> count(source_reference, category) |> print()

### |- (4) provenance: is the status a field, or a function of the source page? ----
d |>
  summarise(statuses = n_distinct(approval_status, na.rm = TRUE),
            top = names(which.max(table(approval_status, useNA = "ifany"))),
            .by = c(source_reference, category)) |>
  print(width = Inf)
# only the since-1900 Marian index varies; every other category has one value or NA

### |- (5) tails ----
d |> slice_min(year, n = 8, with_ties = FALSE) |> select(event_id, category, year, city, country) |> print()
d |> slice_max(year, n = 5, with_ties = FALSE) |> select(event_id, category, year, city, country) |> print()

### |- (6) reconciliation against the readme ----
lourdes <- d |> filter(category == "Lourdes Healing")
cat("Lourdes rows:", nrow(lourdes), "(readme and sanctuary: 72)\n")
lourdes |> count(year) |> print(n = Inf)
# year is the RECOGNITION year (1862 relabelled 1858), not the cure year
stopifnot(nrow(lourdes) == 56, sum(lourdes$year == 1908) == 16)

modern <- marian |> filter(table == "since-1900 index")
cat("since-1900 index rows:", nrow(modern), "(readme: 808)\n")

# EXPLORATORY coarse classes for the free-text rulings -- not a recode for copy
modern_cls <- modern |>
  mutate(
    s = str_to_lower(str_squish(approval_status)),
    status_class = case_when(
      is.na(s) ~ "NA",
      str_detect(s, "not established|established as not|negative|non constat") ~ "negative",
      str_detect(s, "no deci|no investig|uninvestig|not investig|no official") ~ "no decision / uninvestigated",
      str_detect(s, "under (investig|review)") ~ "under investigation",
      TRUE ~ "positive act or other (read by hand)"
    )
  )
modern_cls |> count(status_class, sort = TRUE) |> mutate(share = n / sum(n)) |> print()
modern_cls |> filter(status_class == "positive act or other (read by hand)") |>
  count(approval_status, sort = TRUE) |> print(n = Inf, width = Inf)
cat("distinct raw status strings in the since-1900 index:", n_distinct(modern$approval_status), "\n")


## 3. EVIDENCE SCORECARD CHECKS (criteria declared in decisions/tt_2026_48_evaluation.md first) ----
# Reads F01 and F02 outputs; every figure the scorecard cites comes from this section.
pacman::p_load(here)
dec_dir <- here::here("2026/Week_48/decisions")
stopifnot(dir.exists(dec_dir))
dates <- read_csv(file.path(dec_dir, "tt_2026_48_dates_reconstructed.csv"),
  col_types = cols(.default = col_character()), na = "", show_col_types = FALSE
) |>
  mutate(across(c(year_original, year_corrected, year_min, year_max, century_tt, century_conventional), as.numeric))
dict <- read_csv(file.path(dec_dir, "tt_2026_48_status_dictionary.csv"), show_col_types = FALSE)
stopifnot(nrow(dates) == 1990, nrow(dict) == 113, all(dict$classification_final == dict$proposed_class))
rescraped <- c("marian_approved", "marian_modern", "euch_mh", "stigmata", "images")

### |- A: date distortion ----
cohort <- dates |> filter(source_table %in% rescraped, !is.na(century_conventional))
a1 <- cohort |> summarise(n = n(), before = sum(ceiling(year_original / 100) == 1), after = sum(century_conventional == 1))
cat("A1 fixed cohort, conventional centuries:\n"); print(a1)
stopifnot(a1$n == 1773, a1$before == 492, a1$after == 4)

# A2 unresolved-left-unrepaired scenario: every row outside the cohort keeps its ORIGINAL year
a2 <- dates |> filter(source_table %in% rescraped) |>
  mutate(after_worst = coalesce(century_conventional, ceiling(year_original / 100))) |>
  summarise(n = n(), before = sum(ceiling(year_original / 100) == 1), after_worst = sum(after_worst == 1))
cat("A2 unresolved-left-unrepaired scenario (all re-scraped rows):\n"); print(a2)
# A2b absolute upper bound: every row outside the cohort counted as first century
a2b <- a1$after + sum(dates$source_table %in% rescraped & is.na(dates$century_conventional))
cat("A2b absolute upper bound on repaired first-century rows:", a2b, "\n")
stopifnot(a2b == 32)

# A3 multiple dates: last year instead of first
a3 <- cohort |> mutate(c_last = if_else(!is.na(year_max), ceiling(year_max / 100), century_conventional)) |>
  summarise(after_with_last_year = sum(c_last == 1))
cat("A3 first-century count using the last year of ranges / alternatives:", a3$after_with_last_year, "\n")

# A4 the TT file's own century rule
a4 <- cohort |> summarise(before_tt = sum(floor(year_original / 100) + 1 == 1), after_tt = sum(century_tt == 1))
cat("A4 TT convention (floor + 1):\n"); print(a4)

### |- B: two source populations (instrument baseline first) ----
marian <- dates |> filter(source_table %in% c("marian_approved", "marian_modern")) |>
  left_join(d |> select(event_id, approval_status), by = "event_id")

# B1 identity: the status is a function of the table
b1 <- marian |>
  mutate(says_approved = str_detect(str_to_lower(coalesce(approval_status, "")), "approv")) |>
  count(source_table, says_approved)
cat("B1 status text containing 'approv' by source table:\n"); print(b1)

# B2 boundary: reconstructed years crossing 1900
b2 <- marian |> filter(!is.na(year_corrected)) |>
  summarise(n = n(), min = min(year_corrected), max = max(year_corrected),
            crossing = sum((source_table == "marian_approved" & year_corrected >= 1900) |
                           (source_table == "marian_modern" & year_corrected < 1900)), .by = source_table)
cat("B2 boundary:\n"); print(b2)
stopifnot(all(b2$crossing == 0))

# B3 approved 20th-century apparitions on MiracleHunter's "Complete List of Approved 20th Century
#    Apparitions" (approved_apparitions/index2.html, read 2026-11-30): any in TT as an approved Marian row?
approved_20c <- tribble(
  ~site, ~pattern, ~year,
  "Dong Lu", "dong ?lu", 1900, "Fatima", "f[aá]tima", 1917, "Beauraing", "beauraing", 1932,
  "Banneux", "banneux", 1933, "Amsterdam", "amsterdam", 1945, "Zeitun", "zeit[uo]u?n", 1968,
  "Akita", "akita", 1973, "Betania", "betania", 1976, "Cuapa", "cuapa", 1980,
  "Kibeho", "kibeho", 1981, "San Nicolas", "san nicol[aá]s", 1983, "Assiut", "assiut", 2000
)
txt <- d |> mutate(t = str_to_lower(paste(city, country, details, title)))
b3 <- approved_20c |> mutate(
  tt_rows_any = map_int(pattern, ~ sum(str_detect(txt$t, .x))),
  tt_marian_approved_1900_on = map_int(pattern, ~ sum(str_detect(txt$t, .x) & txt$category == "Marian Apparition" &
    str_detect(str_to_lower(coalesce(txt$approval_status, "")), "approv") & txt$year >= 1900))
)
cat("B3 approved 20th-century apparitions in TT (text search):\n"); print(b3, n = Inf)

# B3b (amended): inspect every MARIAN record matching a site with text hits, using REPAIRED years and
#     source membership -- a mention of a site is not a record of that apparition
b3b <- marian |>
  left_join(txt |> select(event_id, t, city, details), by = "event_id") |>
  mutate(site = map_chr(t, function(x) {
    hit <- approved_20c$site[str_detect(x, approved_20c$pattern)]
    if (length(hit)) paste(hit, collapse = "+") else NA_character_
  })) |>
  filter(!is.na(site)) |>
  select(site, event_id, source_table, year_original, year_corrected, city, approval_status, details) |>
  arrange(site, year_corrected)
cat("B3b Marian records matching an approved 20th-century site:\n")
print(b3b |> mutate(across(c(approval_status, details), ~ str_trunc(str_squish(.x), 60))), n = Inf, width = Inf)
cat("B3b rows in the traditional table dated 1900+ (repaired):",
    sum(b3b$source_table == "marian_approved" & b3b$year_corrected >= 1900, na.rm = TRUE), "\n")

# B4 (amended): a deliberately NAIVE text proxy -- the share of status strings containing "approv" --
#    on ONE cohort (rows with a repaired century) and ONE convention (conventional). Not an approval rate.
b4 <- marian |>
  filter(!is.na(century_conventional)) |>
  mutate(approval_wording = str_detect(str_to_lower(coalesce(approval_status, "")), "approv"),
         c_published = ceiling(year_original / 100), c_repaired = century_conventional) |>
  pivot_longer(c(c_published, c_repaired), names_to = "version", values_to = "century") |>
  summarise(n = n(), share_approval_wording = mean(approval_wording), .by = c(version, century)) |>
  pivot_wider(names_from = version, values_from = c(n, share_approval_wording), values_fill = list(n = 0)) |>
  arrange(century)
cat("B4 naive approval-wording share by century, same cohort, conventional centuries:\n"); print(b4, n = Inf, width = Inf)

### |- C: recorded statuses in the unapproved index ----
modern <- d |> filter(category == "Marian Apparition", approval_status != "Approved (traditional/episcopal)")
c1 <- sum(str_squish(modern$approval_status) == "No decision")
cat("C1 literal 'No decision':", c1, "of", nrow(modern), sprintf("(%.1f%%)", 100 * c1 / nrow(modern)), "\n")
stopifnot(c1 == 581)

cls <- modern |> left_join(dict |> select(approval_status_raw, classification_final), by = c("approval_status" = "approval_status_raw"))
stopifnot(!anyNA(cls$classification_final))
c2 <- cls |> count(classification_final) |> mutate(share = n / sum(n))
cat("C2 locked classes:\n"); print(c2)
negative <- c("established_not_supernatural", "negative_unspecified") # recorded negative rulings
# not_established (non constat) = insufficient evidence, NOT a definitive rejection -> counted apart
contradictory <- c("Negative - Uninvestigated", "Negative decision - Uninvestigated")
c3 <- tibble(
  no_decision_class = sum(cls$classification_final == "no_decision"),
  no_decision_or_uninvestigated = sum(cls$classification_final %in% c("no_decision", "uninvestigated")),
  recorded_negative = sum(cls$classification_final %in% negative),
  not_established = sum(cls$classification_final == "not_established"),
  negative_or_not_established = sum(cls$classification_final %in% c(negative, "not_established")),
  plus_contradictory = sum(cls$classification_final %in% c(negative, "not_established") |
                           str_squish(cls$approval_status) %in% contradictory),
  permission_without_verdict = sum(cls$classification_final == "permission_no_verdict"),
  any_recorded_devotional_act = sum(cls$approval_status %in% dict$approval_status_raw[dict$recorded_devotional_act])
) |> mutate(across(everything(), list(pct = ~ round(100 * .x / nrow(modern), 1))))
cat("C3 sensitivity (readme: 'a rejection rate over 96%'):\n"); print(c3, width = Inf)


## 4. HERO GUARDS (moved from the build copy; run AFTER 2026_48.R has saved the PNG) ----
# Copy, counts and figure settings are read out of the hero script itself with parse(),
# so these guards check exactly the published text -- they cannot drift from it.
pacman::p_load(magick, ragg, showtext, glue, scales)
hero_file <- here::here("2026/Week_48/2026_48.R")
stopifnot(file.exists(hero_file))
hero <- parse(hero_file)
assigned <- map_chr(as.list(hero), ~ if (is.call(.x) && identical(.x[[1]], as.name("<-"))) deparse(.x[[2]]) else NA_character_)
take <- c("fig_w", "fig_h", "fig_dpi", "out_file", "title_size", "tt_url", "miracles_raw", "marian",
          "n_marian", "n_traditional", "n_unapproved", "cells", "title_text", "subtitle_text", "caption_note")
stopifnot(all(take %in% assigned))
h <- new.env()
for (nm in take) eval(hero[[which(assigned == nm)[1]]], envir = h)

### |- read and counts ----
stopifnot(nrow(h$miracles_raw) == 1990, is.character(h$miracles_raw$event_id))
stopifnot(h$n_marian == 1479, h$n_traditional == 679, h$n_unapproved == 800,
          h$n_traditional + h$n_unapproved == h$n_marian)

### |- the two lists meet at 1900 and never cross (repaired years, F01) ----
stopifnot(all(b2$crossing == 0)) # section 3, B2

### |- copy: banned words AND required content, markup stripped, one string ----
copy_all <- str_to_lower(str_remove_all(paste(c(h$title_text, h$subtitle_text, h$caption_note,
  h$cells$what, na.omit(h$cells$tag)), collapse = " "), "<[^>]+>"))
banned <- c("rejected", "rejection", "declined", "decline", "fewer", "19th century", "20th century",
            "miracles happened", "status is set by", "approved marian apparitions.")
stopifnot(!any(str_detect(copy_all, fixed(banned))))
stopifnot(all(str_detect(copy_all, fixed(c("traditionally approved", "unapproved", "not in this dataset",
                                            "not zero events", "1900", "cannot show", "apparition claims")))))

### |- title fits on the save device (Big Shoulders, measured) ----
source(here::here("R/utils/fonts.R"))
setup_fonts()
title_family <- get_font_families()$title_1
stopifnot(!is.null(title_family), title_family %in% sysfonts::font_families())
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

### |- saved PNG ----
png_path <- here::here(h$out_file)
png_info <- magick::image_info(magick::image_read(png_path))
cat("PNG", png_info$width, "x", png_info$height, "\n")
stopifnot(png_info$width == h$fig_w * h$fig_dpi, abs(png_info$height - h$fig_h * h$fig_dpi) <= 1,
          round(png_info$width / h$fig_w) == showtext::showtext_opts()$dpi)
cat("hero guards: all passed\n")
