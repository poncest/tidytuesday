## TT 2026 W50 -- cheap render (Step 5): T1a, T1b, W3. Disposable; rule in tt_2026_50_evaluation.md
## Shared scaffolding: same title, evidence labels, caption, canvas, fonts, palette, export.
Sys.setlocale("LC_ALL", "C.UTF-8")
suppressMessages({
  library(dplyr); library(tidyr); library(purrr); library(ggplot2); library(patchwork)
  library(glue); library(stringr); library(readr); library(tibble)
})
args <- commandArgs(TRUE)
rec  <- args[1]                      # decision record path
csv  <- args[2]                      # clean_table.csv (or URL)
out  <- args[3]                      # output folder
invisible(capture.output({ commandArgs <- function(...) csv; source(rec, local = FALSE) }))
rm(commandArgs)

## Palette (brand v1.0 on #F5F3EE; contrasts in archive TOOLING NOTES)
col_bg <- "#F5F3EE"; col_ink <- "#2C2825"; col_text <- "#655C55"; col_cap <- "#72685F"
col_acc <- "#722F37"   # president named, election year
col_stn <- "#7A7068"   # president named, other year
col_out <- "#8C847C"   # observed year, no president (outline, 3.32:1)
col_unk <- "#B5AEA4"   # outside the record (dotted)
fam <- "DM Sans"; fam_t <- "Oswald"
fig_w <- 10; fig_h <- 11; dpi <- 320

## Cells: 26 election-first cycles (1924-2024), 4 positions
cells <- expand_grid(cycle = seq(1924, 2024, 4), pos = 0:3) |>
  mutate(yr = cycle + pos) |>
  left_join(yr_tbl |> select(yr, election_year, recognized), by = "yr") |>
  mutate(state = case_when(
    yr < 1927 | yr > 2026          ~ "outside",
    recognized & election_year     ~ "pres_elec",
    recognized & !election_year    ~ "pres_other",
    TRUE                           ~ "none"),
    era = if_else(cycle < 1976, 1L, 2L))
stopifnot(nrow(cells) == 104, sum(cells$state == "outside") == 4,
          sum(cells$state != "outside") == 100)

## Shared evidence numbers (glue from data)
ev <- cells |> filter(state != "outside") |>
  summarise(n_yrs = n(), n_rec = sum(state %in% c("pres_elec", "pres_other")),
            n_el = sum(pos == 0), n_el_rec = sum(state == "pres_elec"), .by = era)
stopifnot(identical(ev$n_yrs, c(49L, 51L)), identical(ev$n_rec, c(11L, 13L)),
          identical(ev$n_el, c(12L, 13L)), identical(ev$n_el_rec, c(4L, 10L)))
streak <- runs(ledger$match) |> slice_max(len, n = 1, with_ties = FALSE)
stopifnot(streak$len == 7, streak$from == 2000, streak$to == 2024)
era_lab <- c("1927\u20131975", "1976\u20132026")
lab_tot <- glue("A president named in {ev$n_rec} of {ev$n_yrs} years")
lab_el  <- glue("Election years: {ev$n_el_rec} of {ev$n_el}")
lab_str <- glue("Every election, {streak$from}\u2013{streak$to} ({streak$len})")

title <- "Time still names a president about one year in four.\nNow it is almost always the year they win."
caption <- paste0(
  "A president = the sitting U.S. president or that year's election winner, named Person of the Year alone or shared. ",
  "Group selections (e.g. American women, 1975) are not counted.\n",
  "Elections and terms: American Presidency Project (UCSB). Source: Wikipedia via #TidyTuesday 2026 W50 \u00b7 cheap render, not final")

fills <- c(pres_elec = col_acc, pres_other = col_stn, none = col_bg, outside = NA)
th <- theme_void(base_family = fam) + theme(
  plot.background = element_rect(fill = col_bg, color = NA),
  plot.title = element_text(family = fam_t, face = "bold", size = 25, color = col_ink,
                            lineheight = 1.05, margin = margin(b = 10)),
  plot.subtitle = element_text(size = 11.5, color = col_cap, lineheight = 1.25, margin = margin(b = 14)),
  plot.caption = element_text(size = 7.8, color = col_cap, hjust = 0, lineheight = 1.25, margin = margin(t = 14)),
  plot.title.position = "plot", plot.caption.position = "plot",
  plot.margin = margin(24, 28, 18, 28), legend.position = "none")

key_w3 <- "Filled: a president named \u2014 dark in an election year, grey in another year. Open: no president named."
key_text <- "Filled: a president named \u2014 dark in an election year, grey in another year. Open: no president named. Dotted: outside the record."

## ---- T1 matrix (continuous or era-separated) ----
matrix_plot <- function(gap) {
  cw <- 1.5; ch <- 0.82                      # cell width / height in data units
  d <- cells |> mutate(row = (cycle - 1924) / 4,
                       y = -(row + if_else(era == 2L, gap, 0)),
                       x = pos * (cw + 0.12))
  row_lab <- d |> distinct(cycle, y)
  era_y <- d |> summarise(top = max(y) + 0.5, bot = min(y) - 0.5, .by = era)
  xr <- max(d$x) + cw / 2
  sk <- d |> filter(pos == 0, cycle >= streak$from)
  p <- ggplot(d) +
    geom_tile(data = filter(d, state != "outside"),
              aes(x, y, fill = state), width = cw, height = ch, color = col_out, linewidth = 0.3) +
    geom_tile(data = filter(d, state == "outside"), aes(x, y), width = cw * 0.92, height = ch * 0.8,
              fill = NA, color = col_unk, linetype = "22", linewidth = 0.35) +
    annotate("text", x = d$x[1:4], y = max(d$y) + 0.95,
             label = c("Election year", "Year after", "2 years after", "3 years after"),
             family = fam, size = 3.4, color = col_text, fontface = c("bold", "plain", "plain", "plain")) +
    geom_text(data = row_lab, aes(x = -cw / 2 - 0.15, y = y, label = cycle), hjust = 1,
              family = fam, size = 2.9, color = col_text) +
    geom_text(data = filter(d, state == "outside"), aes(x, y, label = paste0(yr, ": not in record")),
              family = fam, size = 2.4, color = col_unk) +
    ## streak bracket left of election column
    annotate("segment", x = -cw / 2 - 0.75, xend = -cw / 2 - 0.75, y = max(sk$y) + 0.4, yend = min(sk$y) - 0.4,
             color = col_acc, linewidth = 0.6) +
    annotate("text", x = -cw / 2 - 0.9, y = mean(sk$y), label = str_wrap(lab_str, 12), hjust = 1,
             family = fam, size = 3, color = col_acc, fontface = "bold", lineheight = 1) +
    scale_fill_manual(values = fills) +
    coord_cartesian(xlim = c(-cw / 2 - 2.6, xr + 3.6), clip = "off") +
    labs(title = title,
         subtitle = paste0("Each box is one year, 1927\u20132026, in four-year rows that start with a U.S. presidential election.\n", key_text),
         caption = caption) + th
  ## era evidence at right of the rows (same text in both variants)
  for (e in 1:2) {
    ey <- era_y[era_y$era == e, ]
    p <- p +
      annotate("segment", x = xr + 0.25, xend = xr + 0.25, y = ey$top - 0.1, yend = ey$bot + 0.1,
               color = col_text, linewidth = 0.4) +
      annotate("text", x = xr + 0.45, y = (ey$top + ey$bot) / 2,
               label = paste0(era_lab[e], "\n", lab_tot[e], "\n", lab_el[e]),
               hjust = 0, family = fam, size = 3.3, color = col_ink, lineheight = 1.2,
               fontface = "plain")
  }
  if (gap > 0) {
    for (e in 1:2) p <- p + annotate("text", x = -cw / 2, y = era_y$top[e] + 0.15 + if_else(e == 1, 1.15, 0),
                                     label = era_lab[e], hjust = 0, vjust = 0, family = fam_t,
                                     size = 4.6, color = col_ink, fontface = "bold")
  }
  p
}

## ---- W3 twin waffles + election sequence strip ----
waffle_plot <- function() {
  ncol <- 10
  w <- cells |> filter(state != "outside") |> arrange(yr) |>
    mutate(i = row_number() - 1, .by = era) |>
    mutate(x = i %% ncol + if_else(era == 2L, ncol + 2.2, 0), y = -(i %/% ncol))
  hdr <- tibble(era = 1:2, x = c(-0.5, ncol + 1.7))
  p1 <- ggplot(w) +
    geom_tile(aes(x, y, fill = state), width = 0.86, height = 0.86, color = col_out, linewidth = 0.3) +
    geom_text(data = w |> filter(i %% ncol == 0), aes(x = x - 0.7, y = y, label = yr),
              hjust = 1, family = fam, size = 2.5, color = col_text) +
    annotate("text", x = hdr$x, y = 1.9, label = era_lab, hjust = 0, family = fam_t, size = 4.6,
             fontface = "bold", color = col_ink) +
    annotate("text", x = hdr$x, y = 1.05, label = paste0(lab_tot, "  \u00b7  ", lab_el), hjust = 0,
             family = fam, size = 3.1, color = col_ink) +
    scale_fill_manual(values = fills) +
    coord_equal(clip = "off") + theme_void() + theme(legend.position = "none")
  s <- ledger |> mutate(x = row_number() - 1, st = if_else(match, "pres_elec", "none"))
  sk <- s |> filter(election >= streak$from)
  p2 <- ggplot(s) +
    geom_tile(aes(x, 0, fill = st), width = 0.86, height = 0.86, color = col_out, linewidth = 0.3) +
    geom_text(data = s |> filter(election %% 8 == 0 | election == 2024),
              aes(x, -0.85, label = election), family = fam, size = 2.5, color = col_text) +
    annotate("segment", x = min(sk$x) - 0.4, xend = max(sk$x) + 0.4, y = 0.75, yend = 0.75,
             color = col_acc, linewidth = 0.6) +
    annotate("text", x = mean(sk$x), y = 1.25, label = lab_str, family = fam, size = 3,
             color = col_acc, fontface = "bold") +
    annotate("text", x = -0.5, y = 1.25, label = "The 25 elections, 1928\u20132024: winner named that year?",
             hjust = 0, family = fam, size = 3.1, color = col_ink) +
    scale_fill_manual(values = fills) + coord_equal(clip = "off") + theme_void() +
    theme(legend.position = "none")
  (p1 / p2) + plot_layout(heights = c(6, 1.6)) +
    plot_annotation(title = title,
      subtitle = paste0("Each square is one year, 1927\u20132026, in order, ten to a row; bottom strip: one square per presidential election.\n", key_w3),
      caption = caption, theme = th)
}

dir.create(out, showWarnings = FALSE, recursive = TRUE)
save <- function(p, f) {
  ggsave(file.path(out, f), p, width = fig_w, height = fig_h, dpi = dpi, bg = col_bg, device = ragg::agg_png)
  img <- magick::image_read(file.path(out, f))
  magick::image_write(magick::image_resize(img, "400x"), file.path(out, sub(".png", "_400.png", f)))
  cat(f, magick::image_info(img)$width, "x", magick::image_info(img)$height, "\n")
}
save(matrix_plot(0),   "tt_2026_50_T1a.png")
save(matrix_plot(1.6), "tt_2026_50_T1b.png")
save(waffle_plot(),    "tt_2026_50_W3.png")
