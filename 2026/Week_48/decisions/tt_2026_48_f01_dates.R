## Challenge: #TidyTuesday 2026 week 48
## File:      2026/Week_48/decisions/tt_2026_48_f01_dates.R
## Purpose:   F01 -- reconstruct the raw date strings behind `year` and test a candidate parser.
##            Never overwrites `year`: writes year_original, date_raw, year_corrected,
##            correction_reason and match_status for all 1,990 rows.
## Note:      the 'marian_modern' page is MiracleHunter's "Unapproved Apparitions Since 1900".
## Inputs:    TT catholic_miracles.csv; a live re-scrape of the miraclehunter.com pages that
##            cleaning.R used (cached to 2026/Week_48/decisions/tt_2026_48_f01_scrape.rds on first run).
## Stopping rule (Steven, 2026-11-30):
##   - dates reliably reconstructed  -> temporal analysis stays an option
##   - not reliable                   -> no temporal claims; work on status and admission rule
##   - status not harmonisable (F02)  -> no comparative approval-rate claims

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, rvest, here)

dec_dir <- here::here("2026/Week_48/decisions")
stopifnot(dir.exists(here::here("2026/Week_48"))) # wrong project root -> stop, never build a new tree
dir.create(dec_dir, showWarnings = FALSE)
cache_file <- file.path(dec_dir, "tt_2026_48_f01_scrape.rds")

## 1. READ THE TT FILE ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"
tt <- read_csv(paste0(tt_url, "catholic_miracles.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
) |>
  mutate(across(everything(), ~ na_if(.x, "NA")), year = as.numeric(year))
stopifnot(nrow(tt) == 1990)

tt <- tt |>
  mutate(source_table = case_when(
    category == "Marian Apparition" & approval_status %in% "Approved (traditional/episcopal)" ~ "marian_approved",
    category == "Marian Apparition" ~ "marian_modern",
    category == "Eucharistic Miracle" & source_reference == "miraclehunter.com" ~ "euch_mh",
    category == "Eucharistic Miracle" ~ "euch_acutis",
    category == "Stigmata" ~ "stigmata",
    category == "Miraculous Image" ~ "images",
    category == "Incorrupt Body" ~ "incorrupt",
    category == "Lourdes Healing" ~ "lourdes"
  ))
stopifnot(!anyNA(tt$source_table))
rescraped_tables <- c("marian_approved", "marian_modern", "euch_mh", "stigmata", "images")

## 2. CANDIDATE PARSER + TESTS (runs before any scrape) ----
months <- "jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec"

parse_year_candidate <- function(x) {
  x <- str_squish(x)
  map_dfr(x, function(s) {
    if (is.na(s) || s == "") return(tibble(year_corrected = NA_real_, parse_note = "empty"))
    # an 8-digit run is two years written together ("19921994") -> split it
    s8 <- str_replace_all(s, "(?<!\\d)(1\\d{3})(1\\d{3})(?!\\d)", "\\1 \\2")
    y34 <- str_extract_all(s8, "(?<!\\d)\\d{3,4}(?!\\d)")[[1]]
    if (length(y34) == 1) return(tibble(year_corrected = as.numeric(y34), parse_note = "one 3-4 digit year"))
    if (length(y34) > 1) {
      return(tibble(
        year_corrected = as.numeric(y34[1]),
        parse_note = if (n_distinct(y34) == 1) "one year, repeated" else "range or list: first year taken"
      ))
    }
    low <- str_to_lower(s)
    if (str_detect(low, "centur|\\b[ivx]+(th)?\\s*(c\\.|cent|sec)|\\b\\d{1,2}(st|nd|rd|th)?\\s*c\\.")) {
      return(tibble(year_corrected = NA_real_, parse_note = "century only"))
    }
    if (str_detect(low, months)) return(tibble(year_corrected = NA_real_, parse_note = "day/month, no year"))
    y12 <- str_extract_all(s, "(?<!\\d)\\d{1,2}(?!\\d)")[[1]]
    if (length(y12) == 1) return(tibble(year_corrected = as.numeric(y12), parse_note = "1-2 digit year (early)"))
    tibble(year_corrected = NA_real_, parse_note = "unparsed")
  })
}

parser_tests <- tribble(
  ~input, ~expect, ~note,
  "Aug 15, 1900", 1900, "one 3-4 digit year",
  "1900", 1900, "one 3-4 digit year",
  "Sept 9, 1909", 1909, "one 3-4 digit year",
  "April 12, 1907", 1907, "one 3-4 digit year",
  "1981-1985", 1981, "range or list: first year taken",
  "1956, 1971", 1956, "range or list: first year taken",
  "May 1917", 1917, "one 3-4 digit year",
  "c. 1050", 1050, "one 3-4 digit year",
  "352", 352, "one 3-4 digit year",
  "40", 40, "1-2 digit year (early)",
  "48 AD", 48, "1-2 digit year (early)",
  "13 May", NA, "day/month, no year",
  "11th century", NA, "century only",
  "XI cent.", NA, "century only",
  "6th c.", NA, "century only", # MAR_0041
  "End of 16 c.", NA, "century only", # MAR_0383
  "11th c.", NA, "century only", # EUC_1484, STG_1627
  "20th c.", NA, "century only", # STG_1642
  "19921994 1996", 1992, "range or list: first year taken", # EUC_1580
  "684 or 700", 684, "range or list: first year taken", # MAR_0040
  "unknown", NA, "unparsed"
)
got <- parse_year_candidate(parser_tests$input)
print(bind_cols(parser_tests, got))
stopifnot(identical(got$year_corrected, as.numeric(parser_tests$expect)), identical(got$parse_note, parser_tests$note))

## 3. RE-SCRAPE (same URLs and table index as cleaning.R; cached) ----
scrape_mh_pages <- function(base_url, pages, sleep = 0.5) {
  map_dfr(pages, function(p) {
    Sys.sleep(sleep)
    page <- tryCatch(read_html(paste0(base_url, p)), error = function(e) NULL)
    if (is.null(page)) return(tibble())
    tables <- page |> html_elements("table")
    if (length(tables) < 9) return(tibble())
    tbl <- tryCatch(html_table(tables[[9]], fill = TRUE), error = function(e) NULL)
    if (is.null(tbl) || nrow(tbl) < 2) return(tibble())
    tbl |> mutate(across(everything(), as.character), source_page = p)
  })
}

scrape_all <- function() {
  mh <- "https://www.miraclehunter.com/"
  list(
    marian_approved = scrape_mh_pages(paste0(mh, "marian_apparitions/approved_apparitions/"),
      c("apparitions_0040-0999.html", sprintf("apparitions_%d-%d.html", seq(1000, 1800, 100), seq(1099, 1899, 100)))),
    marian_modern = {
      tb <- read_html(paste0(mh, "marian_apparitions/approved_apparitions/index.html")) |> html_elements("table")
      html_table(tb[[9]], fill = TRUE) |> mutate(across(everything(), as.character), source_page = "unapproved_index")
    },
    euch_mh = scrape_mh_pages(paste0(mh, "eucharistic-miracles/"),
      c("100-1000.html", sprintf("%d-%d.html", seq(1000, 1900, 100), seq(1100, 2000, 100)), "2000.html")),
    stigmata = scrape_mh_pages(paste0(mh, "stigmata/"), sprintf("%d-%d.html", seq(1200, 1900, 100), seq(1300, 2000, 100))),
    images = scrape_mh_pages(paste0(mh, "miraculous_images/"),
      c("icons_0040-0999.html", sprintf("icons_%d-%d.html", seq(1000, 1800, 100), seq(1099, 1899, 100))))
  )
}

if (file.exists(cache_file)) {
  scraped <- read_rds(cache_file)
} else {
  scraped <- scrape_all()
  scraped$scraped_on <- Sys.Date()
  write_rds(scraped, cache_file)
}
cat("scrape date:", format(scraped$scraped_on), "\n")
print(map_int(scraped[rescraped_tables], nrow))

## 4. REBUILD EACH TABLE AS cleaning.R DID, KEEPING THE RAW DATE ----
old_year <- function(x) as.integer(str_extract(x, "\\d{1,4}")) # cleaning.R's own rule
city_of <- function(place) {
  case_when(
    str_detect(place, "\\(") ~ str_trim(str_extract(place, "^[^(]+")),
    str_detect(place, ",") ~ str_trim(str_extract(place, "^[^,]+")),
    TRUE ~ place
  )
}
rebuild <- function(df, table, drop_header = FALSE) {
  if (drop_header) df <- df[-1, ]
  df |>
    transmute(source_table = table, date_raw = .data[[names(df)[1]]],
              place = .data[[names(df)[2]]], details = .data[[names(df)[3]]], source_page) |>
    filter(nchar(place) > 1, !str_detect(date_raw, "^Date$|^$")) |>
    mutate(year_original = old_year(date_raw), city = city_of(place), scrape_row = row_number()) |>
    filter(!is.na(year_original))
}
rebuilt <- bind_rows(
  rebuild(scraped$marian_approved, "marian_approved"),
  rebuild(scraped$marian_modern, "marian_modern", drop_header = TRUE),
  rebuild(scraped$euch_mh, "euch_mh"),
  rebuild(scraped$stigmata, "stigmata"),
  rebuild(scraped$images, "images")
) |>
  mutate(key = paste(source_table, year_original, str_squish(city), str_squish(details), sep = " | "))

## 5. MATCH ON CONTENT, NOT ORDER ----
tt_key <- tt |>
  filter(source_table %in% rescraped_tables) |>
  mutate(key = paste(source_table, year, str_squish(city), str_squish(details), sep = " | "))

cand <- tt_key |>
  select(event_id, key) |>
  left_join(rebuilt |> select(key, date_raw, scrape_row, source_page), by = "key", relationship = "many-to-many")

matched <- cand |>
  summarise(
    n_candidates = sum(!is.na(date_raw)),
    n_dates = n_distinct(str_squish(date_raw[!is.na(date_raw)])),
    date_raw = first(date_raw), scrape_row = first(scrape_row), source_page = first(source_page),
    .by = event_id
  ) |>
  mutate(match_status = case_when(
    n_candidates == 0 ~ "unmatched",
    n_candidates == 1 ~ "matched",
    n_dates == 1 ~ "matched (duplicate source rows, same date)",
    TRUE ~ "ambiguous (several source rows, different dates)"
  ))

# independent alignment check: matched rows should keep their relative order within a table
order_check <- tt_key |>
  select(event_id, source_table) |>
  inner_join(matched |> filter(str_starts(match_status, "matched")), by = "event_id") |>
  mutate(id_n = as.integer(str_sub(event_id, 5))) |>
  arrange(source_table, id_n) |>
  mutate(inversion = scrape_row < lag(scrape_row), .by = source_table) |>
  summarise(matched = n(), order_inversions = sum(inversion, na.rm = TRUE), .by = source_table)
print(order_check)

## 6. CANDIDATE CORRECTION (original year preserved) ----
out <- tt |>
  select(event_id, category, source_table, year_original = year) |>
  left_join(matched |> select(event_id, match_status, date_raw, source_page), by = "event_id") |>
  mutate(match_status = if_else(source_table %in% rescraped_tables, match_status, "not re-scraped (no fault found)"))

parsed <- parse_year_candidate(out$date_raw)
out <- bind_cols(out, parsed) |>
  mutate(
    year_corrected = if_else(str_starts(match_status, "matched"), year_corrected, NA_real_),
    correction_class = case_when(
      match_status == "not re-scraped (no fault found)" ~ "not re-scraped",
      match_status == "unmatched" ~ "unmatched",
      str_starts(match_status, "ambiguous") ~ "ambiguous",
      is.na(year_corrected) ~ "ambiguous",
      year_corrected == year_original ~ "unchanged",
      TRUE ~ "corrected"
    ),
    correction_reason = case_when(
      correction_class %in% c("not re-scraped", "unmatched") ~ match_status,
      correction_class == "ambiguous" & str_starts(match_status, "ambiguous") ~ match_status,
      TRUE ~ parse_note
    )
  )

## 7. RECONCILIATION ----
out |> count(source_table, correction_class) |>
  pivot_wider(names_from = correction_class, values_from = n, values_fill = 0) |> print(width = Inf)
out |> filter(correction_class != "not re-scraped") |> count(correction_class, correction_reason) |> print(n = Inf)

# the since-1900 table must land at 1900+ after correction (any exception is printed, not hidden)
modern_low <- out |> filter(source_table == "marian_modern", correction_class %in% c("unchanged", "corrected"), year_corrected < 1900)
cat("since-1900 rows still below 1900 after correction:", nrow(modern_low), "\n")
print(modern_low |> select(event_id, date_raw, year_original, year_corrected), n = Inf)

## 8. AUDITS ----
set.seed(48)
cat("\n-- audit: 25 random UNCHANGED rows (plausible is not correct -- read each date_raw) --\n")
out |> filter(correction_class == "unchanged") |> slice_sample(n = 25) |>
  select(event_id, source_table, date_raw, year_original, year_corrected) |> print(n = Inf)
cat("\n-- every correction of an original year >= 100 (unexpected) --\n")
out |> filter(correction_class == "corrected", year_original >= 100) |>
  select(event_id, source_table, date_raw, year_original, year_corrected) |> print(n = Inf)
cat("\n-- every ambiguous and unmatched row --\n")
out |> filter(correction_class %in% c("ambiguous", "unmatched")) |>
  select(event_id, source_table, date_raw, year_original, correction_reason) |> print(n = Inf, width = Inf)

## 9. DISTRIBUTION BEFORE vs AFTER (by century, re-scraped tables) ----
out |>
  filter(source_table %in% rescraped_tables) |>
  transmute(source_table,
            before = floor(year_original / 100) + 1,
            after = if_else(correction_class %in% c("unchanged", "corrected"), floor(year_corrected / 100) + 1, NA_real_)) |>
  pivot_longer(c(before, after), names_to = "version", values_to = "century") |>
  count(source_table, version, century) |>
  pivot_wider(names_from = version, values_from = n, values_fill = 0) |>
  arrange(source_table, century) |>
  print(n = Inf)

## 10. DATE PRECISION AND CENTURY (two conventions, never mixed) ----
# century_tt           = floor(year / 100) + 1, the TT file's own rule (1900 -> 20)
# century_conventional = ceiling(year / 100), conventional CE numbering (1900 -> 19)
# A century-only date keeps its stated century in both columns and no year.
roman <- c(i = 1, v = 5, x = 10)
roman_to_int <- function(r) {
  v <- roman[strsplit(r, "")[[1]]]
  sum(ifelse(c(v[-1], 0) > v, -v, v))
}
stated_century <- function(x) {
  low <- str_to_lower(str_squish(x))
  arabic <- as.numeric(str_match(low, "(\\d{1,2})(st|nd|rd|th)?\\s*(centur|c\\.)")[, 2])
  rom <- str_match(low, "\\b([ivx]+)(th)?\\s*(c\\.|cent|sec)")[, 2]
  coalesce(arabic, map_dbl(rom, ~ if (is.na(.x)) NA_real_ else roman_to_int(.x)))
}
out <- out |>
  mutate(
    date_precision = case_when(
      correction_class %in% c("not re-scraped", "unmatched") ~ NA_character_,
      str_starts(match_status, "ambiguous") ~ "unresolved",
      parse_note == "century only" ~ "century only",
      parse_note %in% c("range or list: first year taken") ~ "multiple years",
      parse_note == "1-2 digit year (early)" ~ "early year (1-2 digits)",
      is.na(year_corrected) ~ "unresolved",
      str_detect(str_to_lower(date_raw), "\\bc\\.|\\bca\\.|circa|about|approx|early|late|mid|\\?") ~ "approximate year",
      TRUE ~ "exact year"
    ),
    # ranges and alternatives kept explicitly: every year in the string, and its kind
    date_years = map_chr(date_raw, function(x) {
      if (is.na(x)) return(NA_character_)
      x8 <- str_replace_all(str_squish(x), "(?<!\\d)(1\\d{3})(1\\d{3})(?!\\d)", "\\1 \\2")
      y <- unique(str_extract_all(x8, "(?<!\\d)\\d{3,4}(?!\\d)")[[1]])
      if (length(y) < 2) NA_character_ else paste(y, collapse = "|")
    }),
    multi_type = case_when(
      date_precision != "multiple years" ~ NA_character_,
      str_detect(str_squish(date_raw), "(?<!\\d)1\\d{7}(?!\\d)") ~ "concatenated (source formatting)",
      str_detect(str_to_lower(date_raw), "\\bor\\b|/|some sources") ~ "alternative dates",
      str_detect(date_raw, "\\d\\s*[-–]\\s*\\d") ~ "range",
      TRUE ~ "list"
    ),
    year_min = map_dbl(date_years, ~ if (is.na(.x)) NA_real_ else min(as.numeric(str_split_1(.x, "\\|")))),
    year_max = map_dbl(date_years, ~ if (is.na(.x)) NA_real_ else max(as.numeric(str_split_1(.x, "\\|")))),
    century_tt = case_when(
      date_precision == "century only" ~ stated_century(date_raw),
      !is.na(year_corrected) ~ floor(year_corrected / 100) + 1
    ),
    century_conventional = case_when(
      date_precision == "century only" ~ stated_century(date_raw),
      !is.na(year_corrected) ~ ceiling(year_corrected / 100)
    )
  )
out |> filter(source_table %in% rescraped_tables) |> count(source_table, date_precision) |>
  pivot_wider(names_from = date_precision, values_from = n, values_fill = 0) |> print(width = Inf)

## 11. AUDIT FOLLOW-UPS (review of 2026-11-30) ----
cat("\n-- Y01: every range / list date (first year taken) --\n")
out |> filter(date_precision == "multiple years") |>
  select(event_id, source_table, date_raw, multi_type, date_years, year_corrected, year_min, year_max) |> print(n = Inf, width = Inf)

cat("\n-- Y02: EUC_1580 raw string, unsquished --\n")
cat(out$date_raw[out$event_id == "EUC_1580"], "\n")

cat("\n-- Y03: rows still before year 100 after correction, every table --\n")
out |> filter(!is.na(year_corrected), year_corrected < 100) |>
  select(event_id, source_table, date_raw, year_original, year_corrected, source_page) |> print(n = Inf, width = Inf)

cat("\n-- Y04: century-only rows (century kept, no year invented) --\n")
out |> filter(date_precision == "century only") |>
  select(event_id, date_raw, century_tt, century_conventional) |> print(n = Inf)
stopifnot(!anyNA(out$century_conventional[out$date_precision %in% "century only"]))

cat("\n-- Y05: is any source row assigned to more than one TT row? --\n")
reuse <- cand |> filter(!is.na(scrape_row)) |>
  distinct(event_id, key, scrape_row) |>
  count(key, scrape_row, name = "tt_rows") |> filter(tt_rows > 1)
cat("source rows matched to 2+ TT rows:", nrow(reuse), "\n")
print(reuse, n = Inf, width = Inf)
cat("TT rows matched to duplicate source rows:", sum(out$match_status %in% "matched (duplicate source rows, same date)"), "\n")

cat("\n-- Marian tables: corrected year range and overlap --\n")
out |> filter(source_table %in% c("marian_approved", "marian_modern"), !is.na(year_corrected)) |>
  summarise(n = n(), min_year = min(year_corrected), max_year = max(year_corrected),
            n_1900_on = sum(year_corrected >= 1900), n_before_1900 = sum(year_corrected < 1900),
            .by = source_table) |> print()

cat("\n-- matched cohort: century before vs after (conventional numbering); unresolved listed apart --\n")
cohort <- out |> filter(source_table %in% rescraped_tables, !is.na(century_conventional))
cohort |>
  transmute(source_table, before = ceiling(year_original / 100), after = century_conventional) |>
  pivot_longer(c(before, after), names_to = "version", values_to = "century") |>
  count(source_table, version, century) |>
  pivot_wider(names_from = version, values_from = n, values_fill = 0) |>
  arrange(source_table, century) |> print(n = Inf)
out |> filter(source_table %in% rescraped_tables, is.na(century_conventional)) |>
  count(source_table, correction_class, name = "not in cohort") |> print()

cat("\n-- first-century rows on ONE fixed cohort (rows with a reconstructed century) --\n")
cohort |>
  summarise(n = n(), first_c_before = sum(ceiling(year_original / 100) == 1),
            first_c_after = sum(century_conventional == 1), .by = source_table) |>
  bind_rows(cohort |> summarise(source_table = "ALL", n = n(),
            first_c_before = sum(ceiling(year_original / 100) == 1),
            first_c_after = sum(century_conventional == 1))) |>
  print()
cat("rows outside the cohort (no reconstructed century), by table and class: see table above\n")

cat("\n-- F04: live table rows vs TT rows, per re-scraped table --\n")
tibble(source_table = rescraped_tables,
       live_rows = map_int(rescraped_tables, ~ nrow(scraped[[.x]])) - (rescraped_tables == "marian_modern"),
       rebuilt_rows = map_int(rescraped_tables, ~ sum(rebuilt$source_table == .x)),
       tt_rows = map_int(rescraped_tables, ~ sum(tt$source_table == .x))) |> print()
# marian_modern's first row is the header; cleaning.R also drops short places, NA years and deduplicates

## 12. WRITE ----
out |>
  select(event_id, category, source_table, year_original, date_raw, year_corrected,
         date_precision, multi_type, date_years, year_min, year_max, century_tt, century_conventional,
         correction_class, correction_reason, match_status, source_page) |>
  write_csv(file.path(dec_dir, "tt_2026_48_dates_reconstructed.csv"), na = "")
cat("written:", file.path(dec_dir, "tt_2026_48_dates_reconstructed.csv"), "\n")
