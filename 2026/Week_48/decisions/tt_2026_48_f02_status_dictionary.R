## Challenge: #TidyTuesday 2026 week 48
## File:      2026/Week_48/decisions/tt_2026_48_f02_status_dictionary.R
## Purpose:   F02 -- generator for the status classification dictionary.
## Population: MiracleHunter's "Unapproved Apparitions Since 1900" page (the TT 'since-1900' rows).
##            Approved 20th-century apparitions are on other pages and are NOT in this file,
##            so no class share here describes all claims since 1900.
##            Writes 2026/Week_48/decisions/tt_2026_48_status_dictionary.csv.
##            Prints NO class shares: rules are fixed from meaning, before any distribution.
## Status:    LOCKED 2026-11-30 (Steven, after review): classifications describe what MiracleHunter
##            RECORDS, not independently verified current ecclesiastical rulings.
##            classification_final = proposed_class; any later change goes through the overrides.

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, here)

## 1. CLASS DEFINITIONS (declared before any rule ran) ----
# One mutually exclusive class per string = the status of the CLAIM'S SUPERNATURAL CHARACTER,
# plus two independent flags for acts that are not verdicts.
#   recognised_supernatural      an authority states the events are supernatural
#   established_not_supernatural constat de non supernaturalitate: established as NOT supernatural
#   not_established              non constat de supernaturalitate: not established as supernatural
#                                (a weaker verdict than the one above -- kept separate)
#   negative_unspecified         "Negative decision/judgment" with no wording saying which of the two
#   permission_no_verdict        devotion, worship or publication permitted, with no verdict stated
#   under_investigation          review explicitly open
#   uninvestigated               the record says no investigation took place
#   no_decision                  no decision recorded
#   non_catholic_authority       the ruling body is not the Catholic Church
#   other_ambiguous              cannot be classified with confidence
# Flags describe RECORDED ACTS only; they assign no further ecclesiastical meaning
# and do not change the class:
#   recorded_devotional_act    the string records an act such as faith expression approved, a shrine,
#                              chapel or church built or consecrated, pilgrimage, Mass at the site,
#                              a cult approved, a statue blessed or crowned
#   recorded_writings_approval the string records an imprimatur, nihil obstat, or approval of
#                              messages or publication (not the same as recognising the apparition)
#   investigation_reopened     a later investigation is recorded after the stated verdict
# Absence of a positive class is NOT evidence that no recognition occurred: approved apparitions
# since 1900 are simply not in this population.

## 2. PRECEDENCE (declared before any rule ran) ----
# P1 a verdict on supernatural character outranks a permission or a process status
# P2 when a string records verdicts at different times, the LATEST verdict is the class;
#    earlier acts go to the flags and the reason
# P3 the source's own leading label (No decision / Negative / Not established / Under
#    investigation) is kept unless the string itself contradicts it -> review_required
# P4 "uninvestigated" outranks the bare "no decision" it implies
# P5 anything compound, contradictory, or resting on an unstated object -> review_required

## 3. READ ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"
raw <- read_csv(paste0(tt_url, "catholic_miracles.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
)
modern <- raw |>
  filter(category == "Marian Apparition", approval_status != "Approved (traditional/episcopal)")
stopifnot(nrow(modern) == 800, !any(modern$approval_status == "NA"))

dict <- modern |>
  count(approval_status_raw = approval_status, name = "n_records") |>
  mutate(s = str_to_lower(str_squish(approval_status_raw)))
stopifnot(nrow(dict) == 113)

## 4. RULES (applied in this order) ----
dict <- dict |>
  mutate(
    proposed_class = case_when(
      str_detect(s, "orthodox") ~ "non_catholic_authority",
      str_detect(s, "(?<!not )established as supernatural|(?<!no )recognition of supernaturality") ~ "recognised_supernatural",
      str_detect(s, "established as not supernatural|constat de non") ~ "established_not_supernatural",
      str_detect(s, "not established as supern|non constat") ~ "not_established",
      str_detect(s, "^negative") ~ "negative_unspecified",
      str_detect(s, "under investigation|under review|commission to discern") ~ "under_investigation",
      str_detect(s, "uninvestigated|not investigated|no investigation") ~ "uninvestigated",
      str_detect(s, "^no (deci|official decision)") ~ "no_decision",
      str_detect(s, "faith expression|pilgrimage|place of prayer|shrine|chapel|consecrated|cult|devotion|imprimatur|nihil obstat|messages were approved|veneration") ~ "permission_no_verdict",
      TRUE ~ "other_ambiguous"
    ),
    rule = case_when(
      proposed_class == "non_catholic_authority" ~ "ruling body named as Orthodox",
      proposed_class == "recognised_supernatural" ~ "wording: established as / recognition of supernatural",
      proposed_class == "established_not_supernatural" ~ "wording: established as not supernatural",
      proposed_class == "not_established" ~ "wording: not established as supernatural (non constat)",
      proposed_class == "negative_unspecified" ~ "source label 'Negative', which verdict not stated",
      proposed_class == "under_investigation" ~ "wording: under investigation / review / commission",
      proposed_class == "uninvestigated" ~ "wording: not investigated (outranks 'no decision', P4)",
      proposed_class == "no_decision" ~ "source label 'No decision'",
      proposed_class == "permission_no_verdict" ~ "an act of permission, no verdict stated",
      TRUE ~ "no rule matched"
    ),
    devotion_permitted = str_detect(s, "faith expression|pilgrimage|place of prayer|shrine|chapel|consecrat|cult of|devotion (encouraged|authorized|for)|public devotion|veneration of mary permitted|allowed (mass|priests)|celebration of the mass|blessed|crowned|decree of worship|construction of"),
    writings_approved = str_detect(s, "imprimatur|nihil obstat|nihl obstat|approved the message|messages were approved|approval of publication"),
    investigation_reopened = FALSE,
    review_required = FALSE
  )

## 5. HAND DECISIONS (each matched to exactly one string; reason recorded) ----
overrides <- tribble(
  ~pattern, ~class, ~devotion, ~reopened, ~review, ~reason,
  "decree of worship", "negative_unspecified", TRUE, FALSE, TRUE,
    "P2: 2010 decree of worship, then 2017 negative judgment -- latest verdict is negative",
  "veneration of mary permitted", "established_not_supernatural", TRUE, FALSE, TRUE,
    "P2: veneration permitted (archdiocese), then established as not supernatural (Vatican 2010)",
  "prohibited devotion", "permission_no_verdict", TRUE, FALSE, TRUE,
    "P2: 1951 devotion prohibited; 1998 place of prayer with 'no comment on supernatural character'",
  "currently under vatican investigation", "not_established", FALSE, TRUE, TRUE,
    "P1: verdict 1991 (not established) kept; Vatican investigation recorded 2010 -> investigation_reopened; ambiguous for any claim about CURRENT status",
  "negative - uninvestigated", "other_ambiguous", FALSE, FALSE, TRUE,
    "P5: 'Negative' and 'uninvestigated' contradict each other -- not counted as a negative ruling",
  "negative decision - uninvestigated", "other_ambiguous", FALSE, FALSE, TRUE,
    "P5: 'Negative decision' and 'uninvestigated' contradict each other -- not counted as a negative ruling",
  "authorities are negative", "no_decision", FALSE, FALSE, TRUE,
    "P3: no official decision; informal negative stance noted, not a verdict",
  "presumed appearance", "other_ambiguous", FALSE, FALSE, TRUE,
    "P5: label 'Negative decision', but the quoted diocese calls it a 'presumed appearance' -- pending source review",
  "positive investigation of filomena", "no_decision", FALSE, FALSE, TRUE,
    "string states 'no formal approval of apparition'",
  "requested documentation", "no_decision", FALSE, FALSE, TRUE,
    "P3: 'No decision'; documents submitted to the CDF -- possibly under review",
  "approval by syrian catholic church", "other_ambiguous", FALSE, FALSE, TRUE,
    "approval of an unstated object (Syrian Catholic: Eastern Catholic, in communion with Rome)",
  "officially recognized by the bishop of leiria", "other_ambiguous", FALSE, FALSE, TRUE,
    "P5: 'officially recognized' -- object of recognition not stated; secondary source (Hierzenberger)",
  "statement from cardinal sin", "other_ambiguous", FALSE, FALSE, TRUE,
    "a statement acknowledging the apparition, not a decree",
  "bleeding statue", "other_ambiguous", FALSE, FALSE, TRUE,
    "P5: recognition concerns a bleeding statue, a different phenomenon from the apparition",
  "nossa senhora das gra", "other_ambiguous", FALSE, FALSE, TRUE,
    "a devotional title sits in the status column -- likely a scraped column shift",
  "june 2000 comission", "other_ambiguous", FALSE, FALSE, TRUE,
    "commission finding with 'no bishop statement' -- ambiguous as a formal Church determination",
  "no devotion", "not_established", FALSE, FALSE, FALSE,
    "'Negative - Not established ... / No devotion': verdict is non constat; devotion refused"
)

hits <- map_int(overrides$pattern, ~ sum(str_detect(dict$s, fixed(.x))))
if (any(hits != 1)) print(overrides$pattern[hits != 1])
stopifnot(all(hits == 1))

for (i in seq_len(nrow(overrides))) {
  idx <- str_detect(dict$s, fixed(overrides$pattern[i]))
  dict$proposed_class[idx] <- overrides$class[i]
  dict$devotion_permitted[idx] <- overrides$devotion[i]
  dict$investigation_reopened[idx] <- overrides$reopened[i]
  dict$review_required[idx] <- overrides$review[i]
  dict$rule[idx] <- paste0("HAND: ", overrides$reason[i])
}

# anything still unmatched by a rule must have been decided by hand
stopifnot(!any(dict$rule == "no rule matched"))

## 6. WRITE (no shares printed) ----
dict_out <- dict |>
  transmute(
    approval_status_raw, n_records, proposed_class,
    recorded_devotional_act = devotion_permitted,
    recorded_writings_approval = writings_approved,
    investigation_reopened,
    classification_reason = rule, review_required,
    classification_final = proposed_class,
    locked = "2026-11-30"
  ) |>
  arrange(proposed_class, desc(n_records))

dec_dir <- here::here("2026/Week_48/decisions")
stopifnot(dir.exists(here::here("2026/Week_48"))) # wrong project root -> stop, never build a new tree
dir.create(dec_dir, showWarnings = FALSE)
write_csv(dict_out, file.path(dec_dir, "tt_2026_48_status_dictionary.csv"), na = "")
cat("strings:", nrow(dict_out), "| review_required:", sum(dict_out$review_required), "\n")
dict_out |> select(proposed_class, review_required, approval_status_raw) |>
  mutate(approval_status_raw = str_trunc(str_squish(approval_status_raw), 70)) |>
  print(n = Inf, width = Inf)
