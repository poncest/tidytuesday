# TT 2026 W49 -- cheap render (disposable). Three geometries of ONE finding,
# identical scaffolding. Rule frozen in tt_2026_49_evaluation.md before this ran.
Sys.setlocale("LC_ALL", "C.UTF-8")
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(ggplot2)
  library(stringr); library(glue); library(magick)
})

args <- commandArgs(trailingOnly = TRUE)
csv  <- args[1]; out_dir <- args[2]

raw <- read_csv(csv, col_types = cols(.default = col_character()), na = character())
stopifnot(nrow(raw) == 51, n_distinct(raw$state) == 51)

abbr <- c(state.abb, "DC"); names(abbr) <- c(state.name, "District of Columbia")

d <- raw |>
  mutate(rank = as.integer(rank), gap = as.integer(gap),
         bound = gap_is_upper_bound == "True",
         abb = unname(abbr[state])) |>
  add_count(gap, name = "n_same") |>
  mutate(kind = case_when(gap == 0 ~ "Exact zero",
                          bound ~ "Shared bound (<50)",
                          n_same > 1 ~ "Equal rounded estimate",
                          TRUE ~ "Unique published value"),
         kind = factor(kind, levels = c("Exact zero", "Shared bound (<50)",
                                        "Equal rounded estimate", "Unique published value")),
         value_pos = dense_rank(gap),
         gap_lab = if_else(bound, "<50", format(gap, big.mark = ",", trim = TRUE)))
stopifnot(!anyNA(d$abb), max(d$value_pos) == 38, sum(d$n_same > 1) == 21)
# alphabetical within every shared group
chk <- d |> filter(n_same > 1) |> arrange(rank) |> group_by(gap) |>
  summarise(alpha = identical(state, sort(state)), .groups = "drop")
stopifnot(all(chk$alpha), nrow(chk) == 8)

# ---- identical scaffolding ----
fig_w <- 10; fig_h <- 9; dpi <- 320
ink <- "#2C2825"; accent <- "#722F37"; stone <- "#8C847C"; bg <- "#F5F3EE"
kind_col <- c("Exact zero" = ink, "Shared bound (<50)" = ink,
              "Equal rounded estimate" = accent, "Unique published value" = stone)
kind_fill <- c("Exact zero" = ink, "Shared bound (<50)" = bg,
               "Equal rounded estimate" = accent, "Unique published value" = stone)
kind_lty <- c("Exact zero" = "solid", "Shared bound (<50)" = "22",
              "Equal rounded estimate" = "solid", "Unique published value" = "solid")
ttl <- "Working title: 51 ranks, 38 published values"
sub <- glue("Gap = additional dogs and cats shelters would need to save for every shelter to reach a 90% save rate, 2025.\n",
            "21 entries (20 states and DC) share a published value; within each shared value they are listed alphabetically.")
cap <- "Cheap render -- not final. Data: Best Friends Animal Society 2025 state rankings via Wagopedia / TidyTuesday 2026 W49."
scaffold <- list(
  scale_color_manual(values = kind_col, name = NULL, drop = FALSE),
  scale_fill_manual(values = kind_fill, name = NULL, drop = FALSE),
  labs(title = ttl, subtitle = sub, caption = cap),
  theme_void(base_family = "DM Sans", base_size = 11),
  theme(plot.background = element_rect(fill = bg, color = NA),
        plot.margin = margin(18, 24, 12, 24),
        plot.title = element_text(face = "bold", size = 16, color = ink, margin = margin(b = 4)),
        plot.subtitle = element_text(size = 9.5, color = "#72685F", lineheight = 1.15, margin = margin(b = 10)),
        plot.caption = element_text(size = 7, color = "#72685F", hjust = 0),
        legend.position = "top", legend.justification = "left",
        legend.text = element_text(size = 8.5, color = ink))
)
zero_note <- "every shelter at 90% or above"
save <- function(p, f) {
  ggsave(file.path(out_dir, f), p, width = fig_w, height = fig_h, dpi = dpi, bg = bg)
  img <- image_read(file.path(out_dir, f)); info <- image_info(img)
  stopifnot(info$width == fig_w * dpi, abs(info$height - fig_h * dpi) <= 1)
  image_write(image_resize(img, "400x"), file.path(out_dir, sub("\\.png$", "_400.png", f)))
  cat(f, info$width, "x", info$height, "\n")
}

# ---- G1: rank slots -> value positions ----
n_r <- 51; n_v <- 38
g1 <- d |> mutate(y_r = rank, y_v = 1 + (value_pos - 1) * (n_r - 1) / (n_v - 1))
vals <- g1 |> distinct(value_pos, y_v, gap_lab, kind)
p1 <- ggplot(g1) +
  geom_segment(aes(x = 0, xend = 1, y = y_r, yend = y_v, color = kind, linetype = kind),
               linewidth = 0.45, show.legend = FALSE) +
  geom_point(aes(x = 0, y = y_r, color = kind, fill = kind), shape = 21, size = 1.8, stroke = 0.5) +
  geom_point(data = vals, aes(x = 1, y = y_v, color = kind, fill = kind), shape = 22, size = 2.3, stroke = 0.6) +
  geom_text(aes(x = -0.02, y = y_r, label = glue("{rank}  {state}")), hjust = 1, size = 2.5,
            family = "DM Sans", color = ink) +
  geom_text(data = vals, aes(x = 1.03, y = y_v, label = gap_lab), hjust = 0, size = 2.5,
            family = "DM Sans", color = ink) +
  annotate("text", x = 1.12, y = 1, label = zero_note, hjust = 0, size = 2.5, family = "DM Sans", color = ink) +
  annotate("text", x = 0, y = -1.2, label = "51 published ranks", fontface = "bold", size = 3, family = "DM Sans", color = ink) +
  annotate("text", x = 1, y = -1.2, label = "38 published values (in order, not to scale)", fontface = "bold", size = 3, family = "DM Sans", color = ink) +
  scale_linetype_manual(values = kind_lty) +
  scale_y_reverse() + coord_cartesian(xlim = c(-0.45, 1.45), clip = "off") + scaffold
save(p1, "g1_rank_to_value.png")

# ---- G2: value strip, shared groups stacked (ordered categories) ----
# v2 14:20 ET: no coord_fixed (letterbox), text colour outside aes(), full names (rule C4)
g2 <- d |> group_by(gap) |> arrange(state, .by_group = TRUE) |> mutate(stack = row_number()) |> ungroup() |>
  mutate(txt = if_else(kind == "Shared bound (<50)", ink, "white"))
p2 <- ggplot(g2, aes(x = value_pos, y = stack)) +
  geom_tile(aes(fill = kind, color = kind, linetype = kind), width = 0.88, height = 0.94, linewidth = 0.5) +
  geom_text(aes(label = state), color = g2$txt, angle = 90, size = 2.25, family = "DM Sans") +
  geom_text(data = distinct(g2, value_pos, gap_lab), aes(x = value_pos, y = 0.42, label = gap_lab),
            angle = 90, hjust = 1, size = 2.4, family = "DM Sans", color = ink) +
  annotate("text", x = 0.55, y = 4.62, label = zero_note, hjust = 0, size = 2.5, family = "DM Sans", color = ink) +
  annotate("text", x = 19.5, y = -0.35, label = "38 published values, in order (not to scale); stacked entries share a value, listed alphabetically bottom to top",
           size = 2.8, family = "DM Sans", color = ink) +
  scale_linetype_manual(values = kind_lty, guide = "none") +
  scale_y_continuous(limits = c(-0.45, 4.7), expand = c(0, 0)) +
  coord_cartesian(clip = "off") + scaffold
save(p2, "g2_value_strip.png")

# ---- G3: tie-bracketed ranked table ----
g3 <- d |> mutate(y = rank)
br <- g3 |> filter(n_same > 1) |> group_by(gap, kind, gap_lab) |>
  summarise(y0 = min(y), y1 = max(y), .groups = "drop")
p3 <- ggplot(g3) +
  geom_point(aes(x = 0.02, y = y, color = kind, fill = kind), shape = 21, size = 1.8, stroke = 0.5) +
  geom_text(aes(x = 0.06, y = y, label = rank), hjust = 1, size = 2.5, family = "DM Sans", color = ink, nudge_x = 0.05) +
  geom_text(aes(x = 0.16, y = y, label = state), hjust = 0, size = 2.5, family = "DM Sans", color = ink) +
  geom_text(aes(x = 0.62, y = y, label = gap_lab), hjust = 1, size = 2.5, family = "DM Sans", color = ink) +
  geom_segment(data = br, aes(x = 0.66, xend = 0.66, y = y0 - 0.35, yend = y1 + 0.35, color = kind, linetype = kind), linewidth = 0.7, show.legend = FALSE) +
  geom_text(data = br, aes(x = 0.69, y = (y0 + y1) / 2,
                           label = if_else(gap == 0, glue("same value: 0 ({zero_note})"), glue("same published value: {gap_lab}"))),
            hjust = 0, size = 2.4, family = "DM Sans", color = ink) +
  annotate("text", x = c(0.06, 0.16, 0.62), y = -0.8, label = c("Rank", "Entry", "Gap"), hjust = c(1, 0, 1) ,
           fontface = "bold", size = 2.8, family = "DM Sans", color = ink) +
  scale_linetype_manual(values = kind_lty) +
  scale_y_reverse() + coord_cartesian(xlim = c(-0.05, 1.2), clip = "off") + scaffold
save(p3, "g3_bracketed_table.png")

# comparison sheet of thumbnails (diagnostic only)
th <- image_append(image_read(file.path(out_dir, c("g1_rank_to_value_400.png", "g2_value_strip_400.png", "g3_bracketed_table_400.png"))))
image_write(th, file.path(out_dir, "thumbnails_400.png"))
