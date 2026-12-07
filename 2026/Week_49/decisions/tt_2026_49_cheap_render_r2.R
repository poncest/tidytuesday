# TT 2026 W49 -- cheap render ROUND 2 (disposable). G4 prevalence-first vs G5
# example-first, identical scaffolding. Rule frozen in tt_2026_49_evaluation.md.
Sys.setlocale("LC_ALL", "C.UTF-8")
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(ggplot2)
  library(stringr); library(glue); library(magick)
})
args <- commandArgs(trailingOnly = TRUE); csv <- args[1]; out_dir <- args[2]

raw <- read_csv(csv, col_types = cols(.default = col_character()), na = character())
d <- raw |>
  mutate(rank = as.integer(rank), gap = as.integer(gap), bound = gap_is_upper_bound == "True") |>
  add_count(gap, name = "n_same") |>
  mutate(kind = case_when(gap == 0 ~ "zero", bound ~ "bound", n_same > 1 ~ "equal", TRUE ~ "unique"),
         gap_lab = if_else(bound, "<50", format(gap, big.mark = ",", trim = TRUE)),
         initial = str_sub(state, 1, 1)) |>
  arrange(rank)
stopifnot(nrow(d) == 51, n_distinct(d$gap) == 38, sum(d$kind != "unique") == 21)

# ---- identical scaffolding ----
fig_w <- 10; fig_h <- 9; dpi <- 320
ink <- "#2C2825"; accent <- "#722F37"; soft <- "#72685F"; quiet <- "#C9C4BA"; edge <- "#8C847C"; bg <- "#F5F3EE"
kcol <- c(zero = ink, bound = ink, equal = accent, unique = quiet)
ttl <- "Working title: different ranks, the same published gap"
sub <- paste0("Gap = additional dogs and cats shelters would need to save for every shelter to reach a 90% save rate, 2025.\n",
              "Within each shared value, entries are listed alphabetically. Shared rounded estimates and shared bounds need not mean equal underlying values.")
cap <- "Cheap render, round 2 -- not final. Data: Best Friends Animal Society 2025 state rankings via Wagopedia / TidyTuesday 2026 W49."
base <- function() {
  ggplot() + coord_cartesian(xlim = c(0, 100), ylim = c(0, 100), expand = FALSE, clip = "off") +
    labs(title = ttl, subtitle = sub, caption = cap) +
    theme_void(base_family = "DM Sans") +
    theme(plot.background = element_rect(fill = bg, color = NA),
          plot.margin = margin(18, 26, 12, 26),
          plot.title = element_text(face = "bold", size = 16, color = ink, margin = margin(b = 4)),
          plot.subtitle = element_text(size = 9.2, color = soft, lineheight = 1.15, margin = margin(b = 8)),
          plot.caption = element_text(size = 7, color = soft, hjust = 0))
}
T <- function(...) annotate("text", family = "DM Sans", ...)

# shared rank strip: 51 equal cells; tied ranks touch, a gap separates different values
strip_layer <- function(y0, h) {
  w <- 90 / 51
  s <- d |> mutate(x0 = 5 + (rank - 1) * w, x1 = x0 + w,
                   new_val = gap != lag(gap, default = -1),
                   x0 = if_else(new_val & rank > 1, x0 + 0.18, x0))
  list(
    annotate("rect", xmin = s$x0, xmax = s$x1, ymin = y0, ymax = y0 + h,
             fill = if_else(s$kind == "bound", bg, kcol[s$kind]),
             color = if_else(s$kind == "bound", ink, NA_character_),
             linetype = if_else(s$kind == "bound", "22", "solid"), linewidth = 0.35),
    T(x = 5 + (c(1, 10, 20, 30, 40, 51) - 0.5) * w, y = y0 - 1.6,
      label = c(1, 10, 20, 30, 40, 51), size = 2.4, color = soft),
    T(x = 5, y = y0 + h + 2, hjust = 0, size = 2.6, color = ink,
      label = "Published ranks 1-51, equal-width cells (not gap size). Touching cells share a published value: 51 ranks, 38 values")
  )
}

# shared index of the 30 unique entries
index_layer <- function(y_top) {
  u <- d |> filter(kind == "unique") |> mutate(t = glue("{rank} {state} {gap_lab}"))
  txt <- str_wrap(paste0("Unique published values (30):  ", paste(u$t, collapse = "  \u00b7  ")), width = 205)
  T(x = 5, y = y_top, hjust = 0, vjust = 1, label = txt, size = 2.25, color = soft, lineheight = 1.15)
}

# group panels (shared by both; G5 adds large initials)
groups <- d |> filter(kind != "unique") |> group_by(gap) |>
  mutate(g = cur_group_id(), i = row_number()) |> ungroup()
panel_xy <- tibble(g = 1:8, px = rep(c(5, 28, 51, 74), 2), py = rep(c(1, 0), each = 4))
groups <- groups |> left_join(panel_xy, by = "g")
desc <- c(zero = "every shelter at 90% or above", bound = "shared bound: fewer than 50",
          equal = "equal rounded estimate")
panel_layer <- function(y_top, row_h, line_h, initials) {
  hdr <- groups |> distinct(g, px, py, gap_lab, kind)
  rows <- groups |> mutate(y = y_top - (1 - py) * row_h - 4.2 - i * line_h)
  hdr <- hdr |> mutate(y = y_top - (1 - py) * row_h)
  name_x <- if (initials) 4.8 else 0
  out <- list(
    T(x = hdr$px, y = hdr$y, hjust = 0, label = hdr$gap_lab, size = 4.2, fontface = "bold",
      color = if_else(hdr$kind == "equal", accent, ink)),
    T(x = hdr$px, y = hdr$y - 2.4, hjust = 0, label = desc[hdr$kind], size = 2.3, color = soft),
    T(x = rows$px + name_x, y = rows$y, hjust = 0, label = glue("{rows$rank}  {rows$state}"), size = 2.9, color = ink)
  )
  if (initials) out <- c(out, list(
    T(x = rows$px + 1.6, y = rows$y, label = rows$initial, size = 5.2, fontface = "bold",
      color = if_else(rows$kind == "equal", accent, ink))))
  b <- groups |> filter(kind == "bound") |> distinct(px, py)
  out <- c(out, list(annotate("rect", xmin = b$px - 1, xmax = b$px + 21,
                              ymin = y_top - (1 - b$py) * row_h - 4.2 - 4.6 * line_h, ymax = y_top - (1 - b$py) * row_h + 2,
                              fill = NA, color = ink, linetype = "22", linewidth = 0.3)))
  out
}

save <- function(p, f) {
  ggsave(file.path(out_dir, f), p, width = fig_w, height = fig_h, dpi = dpi, bg = bg)
  img <- image_read(file.path(out_dir, f)); info <- image_info(img)
  stopifnot(info$width == fig_w * dpi, abs(info$height - fig_h * dpi) <= 1)
  image_write(image_resize(img, "400x"), file.path(out_dir, sub("\\.png$", "_400.png", f)))
  cat(f, info$width, "x", info$height, "\n")
}

# ---- G4: prevalence-first ----
p4 <- base() +
  T(x = 5, y = 96, hjust = 0, vjust = 1, label = "21 of 51", size = 13, fontface = "bold", color = accent) +
  T(x = 30, y = 93.2, hjust = 0, label = "entries share a published gap with at least one other entry\n(20 states and DC, in eight groups)",
    size = 3.2, color = ink, lineheight = 1.1) +
  strip_layer(y0 = 76, h = 5) +
  T(x = 5, y = 66, hjust = 0, label = "The eight shared groups, in published rank order", size = 3.4, fontface = "bold", color = ink) +
  panel_layer(y_top = 60, row_h = 25, line_h = 3.6, initials = FALSE) +
  index_layer(y_top = 9)
save(p4, "r2_g4_prevalence_first.png")

# ---- G5: example-first ----
ok <- d |> filter(gap == 9700)
p5 <- base() +
  T(x = 5, y = 97, hjust = 0, label = glue("{ok$rank[1]}  {ok$state[1]}"), size = 7, fontface = "bold", color = ink) +
  T(x = 5, y = 90.5, hjust = 0, label = glue("{ok$rank[2]}  {ok$state[2]}"), size = 7, fontface = "bold", color = ink) +
  annotate("segment", x = 33, xend = 33, y = 88.5, yend = 99, color = accent, linewidth = 0.8) +
  T(x = 35, y = 93.8, hjust = 0, label = "both 9,700 -- what separates rank 39 from rank 40?", size = 4, color = accent) +
  T(x = 5, y = 83, hjust = 0, label = "The same happens in all eight shared groups -- read the initials", size = 3.4, fontface = "bold", color = ink) +
  panel_layer(y_top = 77, row_h = 27, line_h = 3.9, initials = TRUE) +
  strip_layer(y0 = 15.5, h = 4.5) +
  index_layer(y_top = 9)
save(p5, "r2_g5_example_first.png")
