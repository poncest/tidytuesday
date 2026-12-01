## Challenge: #TidyTuesday 2026 week 48
## File:      2026/Week_48/decisions/tt_2026_48_cheap_render.R
## Purpose:   DISPOSABLE cheap renders of the Step 5 finalists (W2a, W2b, S3, T2) on identical
##            scaffolding. Rule frozen in tt_2026_48_evaluation.md section 12 before this ran.
##            No house theme, no polish: plain ggplot2, same canvas, same text sizes, one export path.

## 0. SETUP ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, ragg, magick, here)

dec_dir <- here::here("2026/Week_48/decisions")
stopifnot(dir.exists(dec_dir))
out_dir <- file.path(dec_dir, "cheap_render")
dir.create(out_dir, showWarnings = FALSE)

fig_w <- 10
fig_h <- 7
fig_dpi <- 320

col_ink <- "#2C2825"
col_accent <- "#722F37"
col_dark <- "#6E6760"
col_mid <- "#A9A097"
col_light <- "#D3CDC4"
col_paper <- "#F5F3EE"

## 1. DATA ----
tt_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/"
raw <- read_csv(paste0(tt_url, "catholic_miracles.csv"),
  col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE
) |> mutate(across(everything(), ~ na_if(.x, "NA")))
dict <- read_csv(file.path(dec_dir, "tt_2026_48_status_dictionary.csv"), show_col_types = FALSE)
dates <- read_csv(file.path(dec_dir, "tt_2026_48_dates_reconstructed.csv"),
  col_types = cols(.default = col_character()), na = "", show_col_types = FALSE
) |> mutate(across(c(year_original, century_conventional), as.numeric))

marian <- raw |> filter(category == "Marian Apparition")
n_trad <- sum(marian$approval_status %in% "Approved (traditional/episcopal)")
modern <- marian |> filter(!approval_status %in% "Approved (traditional/episcopal)")
n_modern <- nrow(modern)
stopifnot(n_trad == 679, n_modern == 800)

# S3 tiers: literal "No decision" first (independent of the dictionary), then dictionary classes
status_tiers <- modern |>
  left_join(dict |> select(approval_status_raw, classification_final), by = c("approval_status" = "approval_status_raw")) |>
  mutate(tier = case_when(
    str_squish(approval_status) == "No decision" ~ "No decision",
    classification_final %in% c("established_not_supernatural", "negative_unspecified") ~ "Negative ruling",
    classification_final == "not_established" ~ "Not established as supernatural",
    TRUE ~ "Other recorded status"
  )) |>
  mutate(tier = factor(tier, levels = c("No decision", "Negative ruling", "Not established as supernatural", "Other recorded status")))
tier_n <- count(status_tiers, tier)
print(tier_n)
stopifnot(tier_n$n[tier_n$tier == "No decision"] == 581, sum(tier_n$n) == 800)
tier_cols <- c("No decision" = col_accent, "Negative ruling" = col_dark,
               "Not established as supernatural" = col_mid, "Other recorded status" = col_light)

# T2: records published in the 1st century, by repaired century (fixed cohort)
cohort <- dates |> filter(!is.na(century_conventional), ceiling(year_original / 100) == 1)
moves <- cohort |> count(century_conventional, name = "n")
stopifnot(sum(moves$n) == 492, moves$n[moves$century_conventional == 1] == 4)
print(moves, n = Inf)

## 2. SHARED SCAFFOLD ----
scaffold <- function(p, title, subtitle, caption) {
  p + labs(title = title, subtitle = subtitle, caption = caption) +
    theme_void(base_size = 13) +
    theme(
      plot.background = element_rect(fill = col_paper, color = NA),
      plot.title = element_text(face = "bold", size = rel(1.6), color = col_ink, margin = margin(b = 6)),
      plot.subtitle = element_text(size = rel(0.95), color = col_dark, lineheight = 1.1, margin = margin(b = 14)),
      plot.caption = element_text(size = rel(0.7), color = col_dark, hjust = 0, lineheight = 1.1, margin = margin(t = 12)),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.margin = margin(20, 24, 14, 24), legend.position = "none"
    )
}
save_both <- function(p, name) {
  f <- file.path(out_dir, paste0(name, ".png"))
  ggsave(f, p, width = fig_w, height = fig_h, units = "in", dpi = fig_dpi, device = ragg::agg_png)
  info <- image_info(image_read(f))
  stopifnot(info$width == fig_w * fig_dpi, abs(info$height - fig_h * fig_dpi) <= 1)
  image_write(image_resize(image_read(f), "400"), file.path(out_dir, paste0(name, "_400px.png")))
  cat("saved", f, info$width, "x", info$height, "\n")
}
cap_marian <- "Marian apparition records in the TidyTuesday 2026 week 48 file (1,479). Source: MiracleHunter.com."

## 3. W2a -- 2x2 with counts ----
cells <- tribble(
  ~col, ~row, ~filled, ~label,
  1, 2, TRUE, paste0(n_trad, " claims\ntraditionally approved\n\nin this dataset"),
  2, 1, TRUE, paste0(n_modern, " claims MiracleHunter\nlists as unapproved\n\nin this dataset"),
  2, 2, FALSE, "Not in this dataset\n\nApproved claims from 1900\nare on MiracleHunter pages\nthe file did not collect",
  1, 1, FALSE, "Not in this dataset\n\nNo list of unapproved claims\nbefore 1900 was found\nat the source"
)
axis_lab <- tibble(
  x = c(1, 2, 0.38, 0.38), y = c(2.62, 2.62, 2, 1),
  label = c("Before 1900", "From 1900", "Approved", "Unapproved"), hjust = c(0.5, 0.5, 1, 1)
)
w2_base <- ggplot() +
  geom_tile(data = filter(cells, filled), aes(col, row), width = 0.96, height = 0.96, fill = col_ink) +
  geom_tile(data = filter(cells, !filled), aes(col, row), width = 0.96, height = 0.96,
            fill = NA, color = col_mid, linetype = "dashed", linewidth = 0.6) +
  geom_text(data = axis_lab, aes(x, y, label = label, hjust = hjust), fontface = "bold", color = col_ink, size = 4.6) +
  coord_cartesian(xlim = c(-0.2, 2.5), ylim = c(0.45, 2.75), expand = FALSE)

w2a <- w2_base +
  geom_text(data = cells, aes(col, row, label = label, color = filled), size = 4.2, lineheight = 1.05) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = col_dark))
w2a <- scaffold(w2a, "The record changes at 1900, not necessarily the Church",
  "Before 1900 the dataset holds only traditionally approved Marian apparition claims; from 1900, only unapproved ones.\nAn approval rate across 1900 would compare two different lists.",
  paste(cap_marian, "Empty cells mean not collected, not zero events."))
save_both(w2a, "W2a_matrix_counts")

## 4. W2b -- 2x2 with unit marks (unapproved cell coloured by recorded status) ----
unit_grid <- function(n, cx, cy, ncol, size = 0.86) {
  i <- seq_len(n) - 1
  nrow <- ceiling(n / ncol)
  tibble(x = cx - size / 2 + (i %% ncol + 0.5) * size / ncol,
         y = cy + size / 2 - (i %/% ncol + 0.5) * size / nrow)
}
trad_pts <- unit_grid(n_trad, 1, 2.05, ncol = 27, size = 0.74)
mod_pts <- unit_grid(n_modern, 2, 1.05, ncol = 29, size = 0.74) |> mutate(tier = sort(status_tiers$tier))
w2b <- ggplot() +
  geom_tile(data = filter(cells, !filled), aes(col, row), width = 0.96, height = 0.96,
            fill = NA, color = col_mid, linetype = "dashed", linewidth = 0.6) +
  geom_point(data = trad_pts, aes(x, y), shape = 15, size = 1.1, color = col_ink) +
  geom_point(data = mod_pts, aes(x, y, color = tier), shape = 15, size = 1.1) +
  geom_text(data = filter(cells, !filled), aes(col, row, label = label), size = 4.2, color = col_dark, lineheight = 1.05) +
  geom_text(data = axis_lab, aes(x, y, label = label, hjust = hjust), fontface = "bold", color = col_ink, size = 4.6) +
  annotate("text", x = 1, y = 1.58, label = paste0(n_trad, " traditionally approved, in this dataset"), size = 3.6, color = col_ink) +
  annotate("text", x = 2, y = 0.55, label = paste0(n_modern, " listed as unapproved, in this dataset\n581 say \"No decision\" (accent colour)"), size = 3.6, color = col_ink, lineheight = 1.05) +
  scale_color_manual(values = tier_cols) +
  coord_cartesian(xlim = c(-0.2, 2.5), ylim = c(0.45, 2.75), expand = FALSE)
w2b <- scaffold(w2b, "The record changes at 1900, not necessarily the Church",
  "Before 1900 the dataset holds only traditionally approved Marian apparition claims; from 1900, only unapproved ones.\nAn approval rate across 1900 would compare two different lists. Each square is one record.",
  paste(cap_marian, "Empty cells mean not collected, not zero events."))
save_both(w2b, "W2b_matrix_units")

## 5. S3 -- unit field of the 800 ----
s3_pts <- tibble(i = 0:799, tier = sort(status_tiers$tier)) |>
  mutate(x = i %% 40, y = -(i %/% 40))
s3_lab <- s3_pts |> summarise(x = first(x), y = first(y), n = n(), .by = tier) |>
  mutate(label = paste0(tier, ": ", n))
s3 <- ggplot(s3_pts, aes(x, y)) +
  geom_point(aes(color = tier), shape = 15, size = 4.2) +
  geom_point(data = s3_lab, aes(x = 41, y = y, color = tier), shape = 15, size = 4.2) +
  geom_text(data = s3_lab, aes(x = 42.2, y = y, label = label), hjust = 0, size = 4, fontface = "bold", color = col_ink) +
  scale_color_manual(values = tier_cols) +
  coord_cartesian(xlim = c(-1, 58), clip = "off")
s3 <- scaffold(s3, "Unapproved does not mean rejected",
  "Of the 800 Marian apparition claims MiracleHunter lists as unapproved since 1900,\n581 are recorded simply as \"No decision\". Each square is one claim.",
  "Statuses as recorded by MiracleHunter's \"Unapproved Apparitions Since 1900\" list, via the TidyTuesday 2026 week 48 file;\nnot independently verified rulings. \"Not established as supernatural\" is not a rejection.")
save_both(s3, "S3_unit_field")

## 6. T2 -- count-weighted displacement ----
ord <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]))
t2_axis <- tibble(century = c(1, 5, 10, 15, 20, 21))
t2 <- ggplot(moves) +
  geom_segment(aes(x = 0, y = 1, xend = 1, yend = century_conventional, linewidth = n),
               color = col_accent, alpha = 0.55, lineend = "round") +
  geom_point(aes(x = 1, y = century_conventional, size = n), color = col_accent) +
  annotate("point", x = 0, y = 1, size = 6, color = col_ink) +
  geom_text(data = filter(moves, n >= 20 | century_conventional == 1),
            aes(x = 1.04, y = century_conventional,
                label = if_else(century_conventional == 1, paste0("1st century: ", n, " remain"),
                                paste0(ord(century_conventional), " century: ", n))),
            hjust = 0, size = 3.8, color = col_ink) +
  geom_text(data = t2_axis, aes(x = -0.04, y = century, label = ord(century)), hjust = 1, size = 3.6, color = col_dark) +
  annotate("text", x = 0, y = 22.6, label = "As published", fontface = "bold", size = 4.4, color = col_ink) +
  annotate("text", x = 1, y = 22.6, label = "Read again from the source", fontface = "bold", size = 4.4, color = col_ink) +
  annotate("text", x = 0.03, y = 0.2, label = "492 records dated to the 1st century", hjust = 0, size = 3.8, color = col_ink) +
  scale_linewidth(range = c(0.3, 9)) + scale_size(range = c(0.8, 5)) +
  coord_cartesian(xlim = c(-0.25, 1.45), ylim = c(-0.5, 23.2), clip = "off")
t2 <- scaffold(t2, "Hundreds of records were placed in the wrong century",
  "492 of 1,773 re-checked records were dated to the 1st century. Read again from their source pages, 4 keep a 1st-century date;\nthe rest are corrections to the record, not events that moved.",
  "Records from five MiracleHunter tables in the TidyTuesday 2026 week 48 file whose dates could be re-read (1,773 of 1,801). Line width = records.")
save_both(t2, "T2_displacement")

## 7. TIE-BREAK COUNT (rule: fewest words on the image outside title, subtitle and caption) ----
# Convention, applied identically to every render: every whitespace-separated token in every text
# layer of the panel (geom_text / annotate text), numbers and tick labels included.
panel_words <- function(p) {
  b <- ggplot_build(p)
  sum(map_int(seq_along(p$layers), function(i) {
    if (!inherits(p$layers[[i]]$geom, "GeomText")) return(0L)
    lab <- b$data[[i]]$label
    if (is.null(lab)) 0L else sum(str_count(as.character(lab), "\\S+"))
  }))
}
tie_break <- tibble(render = c("W2a", "W2b", "S3", "T2"),
                    panel_words = map_int(list(w2a, w2b, s3, t2), panel_words)) |> arrange(panel_words)
print(tie_break)
write_csv(tie_break, file.path(out_dir, "tie_break_word_counts.csv"))
