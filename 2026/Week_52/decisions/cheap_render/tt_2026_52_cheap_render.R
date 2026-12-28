# TT 2026 W52 - cheap render, three finalists on one scaffold (disposable)
library(ggplot2); library(dplyr); library(tidyr); library(readr); library(stringr); library(glue)
args <- commandArgs(trailingOnly = TRUE); data_path <- args[1]; out <- args[2]; fdir <- args[3]
reg <- function(n, r, b = r) systemfonts::register_font(n, plain = file.path(fdir, r), bold = file.path(fdir, b))
reg("title_1", "bs800.ttf"); reg("text", "dm400.ttf", "dm700.ttf"); reg("caption", "jb400.ttf")
bg <- "#F5F3EE"; ink <- "#2C2825"; lab <- "#655C55"; sec <- "#72685F"; stone <- "#C9C4BA"; stone_d <- "#7A7068"; burg <- "#722F37"

apc <- read_csv(data_path, col_types = cols(.default = col_character()), na = character()) |>
  rename_with(str_trim) |> rename(fee_l = `apc_ lower`, fee_u = `apc_ upper`) |>
  mutate(year = as.integer(pub_year), n = as.numeric(n_doi), low = as.numeric(apc_lower_total) / n, high = as.numeric(apc_upper_total) / n,
         f_l = suppressWarnings(as.numeric(fee_l)))
gold <- apc |> filter(oa_status == "gold", low > 0, high > 0)

## 338 journals priced in both years
b15 <- gold |> filter(year == 2015) |> select(source_id, base = low)
j <- gold |> filter(year == 2016) |> inner_join(b15, by = "source_id") |>
  mutate(cut_low = low / base - 1 < -.001, cut_high = high / base - 1 < -.001,
         gbp = round(f_l / 1.3241), conv = !is.na(f_l) & f_l %% 1 > 1e-6 & abs(round(f_l / 1.3241 / 5) * 5 - f_l / 1.3241) < .01)
n_j <- nrow(j); k_l <- sum(j$cut_low); k_h <- sum(j$cut_high)
cat("journals", n_j, "cut low", k_l, "cut high", k_h, "cut in both", sum(j$cut_low & j$cut_high), "converted", sum(j$conv), "converted & cut_low", sum(j$conv & j$cut_low), "\n")
stopifnot(n_j == 338, k_l == 215, k_h == 11, all(j$cut_low[j$cut_high]))
tag <- j |> filter(conv) |> count(gbp, high, base, sort = TRUE) |> slice(1); print(tag)
stopifnot(tag$gbp == 1370, tag$high == 2145, tag$base == 2145)
conv_usd <- round(tag$gbp * 1.3241); tag_pct <- round(100 * (1 - conv_usd / tag$base))

## fixed journals, 2015 article counts
idx <- gold |> group_by(source_id) |> filter(n_distinct(year) == 4) |> mutate(q = n[year == 2015]) |> group_by(year) |>
  summarise(low = sum(low * q), high = sum(high * q), k = n()) |> mutate(across(c(low, high), \(x) 100 * x / x[year == 2015])); print(idx)

title1 <- glue("Did {k_l} journals cut their prices, or {k_h}?")
title2 <- glue("Same {n_j} journals. Two price records.\n{k_l - k_h} fewer apparent price cuts.")
subt <- glue("Open access fees at the same {n_j} journals, 2015 to 2016. Where two sources gave different prices,\nthe number of cuts depends on which one the data keeps.")
capt <- "List prices, not what authors paid. Journals from five publishers that charged a fee in both years; most converted prices come\nfrom one of them. #TidyTuesday 2026 Week 52. Source: Butler et al. (2023), Zenodo"

base <- function(t = title1) list(
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 56), expand = FALSE, clip = "off"),
  labs(title = t, subtitle = subt, caption = capt), theme_void(base_family = "text"),
  theme(plot.background = element_rect(fill = bg, color = bg), plot.margin = margin(18, 24, 14, 24),
        plot.title = element_text(family = "title_1", size = 32, color = ink, lineheight = 1, margin = margin(b = 8)),
        plot.subtitle = element_text(family = "text", size = 12.5, color = sec, lineheight = 1.25, margin = margin(b = 14)),
        plot.caption = element_text(family = "caption", size = 6.8, color = sec, hjust = 0, lineheight = 1.35, margin = margin(t = 10))))
tx <- function(x, y, s, size = 3.6, col = lab, face = "plain", fam = "text", h = 0, v = .5, lh = 1.1)
  annotate("text", x = x, y = y, label = s, size = size, color = col, fontface = face, family = fam, hjust = h, vjust = v, lineheight = lh)
usd <- function(x) paste0("$", format(x, big.mark = ","))
save <- function(p, f) ggsave(file.path(out, f), p, width = 10, height = 7.5, dpi = 320, device = ragg::agg_png, bg = bg)
hd_l <- "Data keeps the lower price"; hd_h <- "Data keeps the higher price"
sb_l <- "usually pounds converted to dollars"; sb_h <- "usually the listed dollar price"

## tag, horizontal (G2) and vertical (G1): same three facts
tag_h <- list(
  annotate("segment", x = 0, xend = 100, y = 15.2, yend = 15.2, color = stone, linewidth = .4),
  tx(0, 12.6, "Example: the most common case", 3.5, lab, "bold"),
  tx(0, 7.6, glue("\u00a3{format(tag$gbp, big.mark=',')} or {usd(tag$high)}"), 8, ink, fam = "title_1"),
  tx(0, 3, "on the journal's own 2016 price list", 3.5),
  tx(37, 7.6, usd(conv_usd), 8, burg, fam = "title_1"), tx(37, 3, glue("\u00a3{format(tag$gbp, big.mark=',')} converted at $1.3241\nlooks like a {tag_pct}% cut from {usd(tag$base)}"), 3.5, v = .75),
  tx(71, 7.6, usd(tag$high), 8, ink, fam = "title_1"), tx(71, 3, glue("listed dollar price kept\nno change from {usd(tag$base)} in 2015"), 3.5, v = .75))

## G2 dot field
nc <- 26; o <- j |> arrange(desc(cut_high), desc(cut_low), source_id) |> mutate(i = row_number() - 1, cx = i %% nc, cy = i %/% nc)
dots <- bind_rows(o |> transmute(x = cx * 1.68 + .8, y = 34.6 - cy * 1.42, cut = cut_low), o |> transmute(x = 55 + cx * 1.68 + .8, y = 34.6 - cy * 1.42, cut = cut_high))
g2 <- function(t) ggplot(dots) + geom_point(aes(x, y, color = cut), size = 2.25) + scale_color_manual(values = c(`TRUE` = burg, `FALSE` = stone), guide = "none") +
  tx(0, 53.6, hd_l, 4.6, ink, "bold") + tx(0, 50.6, sb_l, 3.7) + tx(55, 53.6, hd_h, 4.6, ink, "bold") + tx(55, 50.6, sb_h, 3.7) +
  tx(0, 42, k_l, 21, burg, fam = "title_1") + tx(17, 41.6, glue("of {n_j} journals\nshow a price cut"), 4.2, ink) +
  tx(55, 42, k_h, 21, burg, fam = "title_1") + tx(66, 41.6, glue("of {n_j} journals\nshow a price cut"), 4.2, ink) + tag_h + base(t)
save(g2(title1), "G2_dot_field.png"); save(g2(title2), "G2_dot_field_H2.png")

## G1 tag + fork
X <- function(y) 47 + (y - 2015) * 12.5; Y <- function(v) 10 + (v - 84) * 1.62
L <- idx |> pivot_longer(c(low, high)) |> mutate(x = X(year), y = Y(value)); pct <- function(v) sprintf("%+.0f%%", v - 100) |> str_replace("-", "\u2212")
g1 <- ggplot() +
  tx(0, 53.6, "Example: the most common case", 3.5, lab, "bold") + tx(0, 47.6, glue("\u00a3{format(tag$gbp, big.mark=',')} or {usd(tag$high)}"), 8, ink, fam = "title_1") + tx(0, 43.4, "on the journal's own 2016 price list", 3.5) +
  tx(0, 34.2, usd(tag$high), 8, ink, fam = "title_1") + tx(0, 28.6, glue("listed dollar price kept\nno change from {usd(tag$base)} in 2015"), 3.5) +
  tx(0, 19.4, usd(conv_usd), 8, burg, fam = "title_1") + tx(0, 13.8, glue("\u00a3{format(tag$gbp, big.mark=',')} converted at $1.3241\nlooks like a {tag_pct}% cut from {usd(tag$base)}"), 3.5) +
  annotate("segment", x = 40, xend = 40, y = 4, yend = 55, color = stone, linewidth = .4) +
  annotate("segment", x = X(2015), xend = X(2018), y = Y(100), yend = Y(100), color = stone, linewidth = .4) +
  geom_line(data = L, aes(x, y, group = name, color = name), linewidth = 1.6) + geom_point(data = filter(L, year > 2015), aes(x, y, color = name), size = 2.8) +
  annotate("point", x = X(2015), y = Y(100), size = 3.6, color = ink) + scale_color_manual(values = c(low = burg, high = stone_d), guide = "none") +
  tx(X(2015), Y(100) + 3.2, "Same fees\nin 2015", 3.4, lab, h = 0, v = 0) +
  tx(X(2016:2018), 5.4, as.character(2016:2018), 3.4, lab, h = .5) + tx(X(2015), 5.4, "2015", 3.4, lab, h = .5) +
  tx(X(2018) + 2, Y(idx$high[4]), pct(idx$high[4]), 8, stone_d, fam = "title_1") + tx(X(2018) + 2, Y(idx$low[4]), pct(idx$low[4]), 8, burg, fam = "title_1") +
  tx(X(2016) + 1, Y(idx$high[4]) + 7.4, glue("{hd_h}\n{sb_h}\n{k_h} of {n_j} show a cut in 2016"), 3.5, lab) +
  tx(X(2016) + 1, Y(idx$low[2]) - 6.6, glue("{hd_l}\n{sb_l}\n{k_l} of {n_j} show a cut in 2016"), 3.5, burg) +
  tx(47, 1.6, glue("Average fee at {idx$k[1]} journals with prices in all four years, weighted by 2015 articles"), 3, sec) + base()
save(g1, "G1_tag_fork.png")

## G3 listed v recorded
S <- function(v) 14 + v / 5500 * 46; W <- function(v) 6 + v / 5500 * 47
sc <- j |> mutate(grp = conv); cat("on 1:1", sum(abs(j$low / j$high - 1) < .001), "ray .83-.87", sum(between(j$low / j$high, .83, .87)), "other", sum(j$low / j$high < .999 & !between(j$low / j$high, .83, .87)), "\n")
g3 <- ggplot() + annotate("segment", x = S(0), y = W(0), xend = S(5500), yend = W(5500), color = stone_d, linewidth = .5) +
  annotate("segment", x = S(0), y = W(0), xend = S(5500), yend = W(5500 * conv_usd / tag$high), color = burg, linewidth = .5) +
  geom_point(data = sc, aes(S(high), W(low), color = grp), size = 2.4, alpha = .55) + scale_color_manual(values = c(`TRUE` = burg, `FALSE` = stone_d), guide = "none") +
  tx(S(seq(0, 5000, 1000)), 3.6, usd(seq(0, 5000, 1000)) |> str_squish() |> str_replace("\\$ +", "$"), 3.2, lab, h = .5) + tx(12.6, W(seq(1000, 5000, 1000)), usd(seq(1000, 5000, 1000)), 3.2, lab, h = 1) +
  tx(S(2750), .6, "Higher price: usually the listed dollar price", 3.5, ink, "bold", h = .5) + annotate("text", x = 2.2, y = W(2750), label = "Lower price: usually pounds converted to dollars", angle = 90, size = 3.5, fontface = "bold", family = "text", color = ink) +
  tx(66, W(5350), "On this line, both\nrecords agree", 3.7, lab) + tx(66, W(4400), "On this line, the lower record is\nabout 15% below the higher one:\npounds converted to dollars", 3.7, burg) +
  tx(66, 25, k_l, 16, burg, fam = "title_1") + tx(80, 25, "show a cut if the data\nkeeps the lower price", 3.6, ink) + tx(66, 14, k_h, 16, burg, fam = "title_1") + tx(80, 14, "show a cut if it keeps\nthe higher price", 3.6, ink) +
  tx(66, 7, glue("One dot = one of {n_j} journals, 2016"), 3.4, sec) + base()
save(g3, "G3_two_rays.png")
