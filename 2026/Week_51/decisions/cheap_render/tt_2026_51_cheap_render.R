# TT 2026 W51 — Step 5 cheap renders (disposable): S1, S2, S12
# Rules: scripts/step5_rules.md (+ Amendment A). Identical scaffold for all
# three: canvas, title/subtitle/caption, colours, label method (annotate),
# export. No house theme, no polish. 2025 not plotted.
suppressMessages({library(readr); library(dplyr); library(tidyr); library(ggplot2); library(patchwork); library(scales)})
args <- commandArgs(trailingOnly = TRUE); dir <- if (length(args)) args[1] else "."

units <- read_csv(file.path(dir, "units_long.csv"), show_col_types = FALSE)
nat   <- read_csv(file.path(dir, "national.csv"), show_col_types = FALSE)
base_yrs <- 2012:2014; late_yrs <- 2022:2024
units <- filter(units, Year <= 2024); nat <- filter(nat, Year <= 2024)

# ---- shared numbers (glue-style from data) ----
nat_b <- mean(nat$national[nat$Year %in% base_yrs]); nat_l <- mean(nat$national[nat$Year %in% late_yrs])
pct <- round((nat_l / nat_b - 1) * 100)
w <- units |> group_by(Country, unit) |>
  summarise(base = mean(n[Year %in% base_yrs]), late = mean(n[Year %in% late_yrs]), .groups = "drop")
R <- sum(w$late) / sum(w$base)
s2 <- filter(w, base >= 5) |> mutate(excess = late - base * R)
n_any <- sum(w$base > 0); n_s2 <- nrow(s2); share_s2 <- sum(s2$late) / sum(w$late) * 100
lab <- s2 |> arrange(desc(abs(excess))) |> slice_head(n = 5)
stopifnot(pct == 42, n_s2 == 40, n_any == 66, round(share_s2, 1) == 93.7, round(R, 2) == 1.42,
          identical(sort(lab$unit), sort(c("Norfolk", "Hampshire", "Wiltshire and Swindon", "Shropshire", "Suffolk"))))

accent <- "#722F37"; grey <- "#9A938A"; ink <- "#3A3530"
title <- sprintf("Reported treasure finds rose by %d%%, but Norfolk didn't keep pace", pct)
subtitle <- "England, Wales and Northern Ireland. Average reported treasure finds a year, 2012-14 compared with 2022-24."
caption <- "Source: DCMS, Reported Treasure Finds 2024 and 2025 (Tables 1a-1d). 2025 is provisional and not shown. Leicestershire + Rutland and Gloucestershire + Somerset merged; Unknown excluded.\nCheap render."
base_theme <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17, color = ink), plot.subtitle = element_text(color = ink),
        plot.caption = element_text(color = grey, hjust = 0, size = 8.5), panel.grid.minor = element_blank(),
        plot.title.position = "plot", plot.caption.position = "plot", plot.margin = margin(14, 18, 10, 14))

# ---- S1: Norfolk + counterfactual ----
nf <- filter(units, unit == "Norfolk") |> select(Year, n)
nf_b <- mean(nf$n[nf$Year %in% base_yrs])
cf <- nat |> mutate(cf = nf_b * national / nat_b)
s1_df <- left_join(nf, cf, by = "Year")
p_s1 <- ggplot(s1_df, aes(Year)) +
  geom_line(aes(y = cf), linetype = "22", color = grey, linewidth = 0.8) +
  geom_line(aes(y = n), color = accent, linewidth = 1.1) + geom_point(aes(y = n), color = accent, size = 1.8) +
  annotate("text", x = 2024.2, y = s1_df$cf[s1_df$Year == 2024], hjust = 0, size = 3.4, color = grey,
           label = sprintf("If Norfolk had grown at\nthe national rate (%s)", round(s1_df$cf[s1_df$Year == 2024]))) +
  annotate("text", x = 2024.2, y = s1_df$n[s1_df$Year == 2024], hjust = 0, size = 3.4, color = accent,
           label = sprintf("Norfolk, reported\n(%d in 2024)", s1_df$n[s1_df$Year == 2024])) +
  scale_x_continuous(breaks = seq(2012, 2024, 2), expand = expansion(mult = c(0.02, 0.22))) +
  scale_y_continuous(limits = c(0, 200), breaks = seq(0, 200, 50)) +
  labs(x = NULL, y = "Reported treasure finds a year") + coord_cartesian(clip = "off")

# ---- S2: late v base, log-log, national-rate diagonal ----
dl <- tibble(x = c(4.5, 140)) |> mutate(y = x * R)
p_s2 <- ggplot(s2, aes(base, late)) +
  geom_line(data = dl, aes(x, y), linetype = "22", color = grey, linewidth = 0.8) +
  geom_point(data = filter(s2, unit != "Norfolk"), color = grey, size = 2.2, alpha = 0.85) +
  geom_point(data = filter(s2, unit == "Norfolk"), color = accent, size = 3) +
  annotate("text", x = 140, y = 140 * R, hjust = 1.02, vjust = -0.6, size = 3.3, color = grey,
           label = sprintf("Grew at the national rate (x%.2f)", R)) +
  annotate("text", x = 5, y = 190, hjust = 0, vjust = 1, size = 3.1, color = ink, lineheight = 0.95,
           label = sprintf("Above the line: grew faster than the\nnational rate. Below: grew more slowly.\n%d areas above, %d below. Position shows\ngrowth relative to the nation, not each\narea's share of the rise.",
                           sum(s2$late > s2$base * R), sum(s2$late < s2$base * R))) +
  annotate("text", x = 140, y = 4.6, hjust = 1, vjust = 0, size = 2.9, color = grey,
           label = sprintf("%d areas averaging at least 5 a year in 2012-14\n(of %d with any finds then; %.1f%% of 2022-24 finds)", n_s2, n_any, share_s2)) +
  scale_x_log10(limits = c(4.5, 140), breaks = c(5, 10, 20, 50, 100)) +
  scale_y_log10(limits = c(4.5, 200), breaks = c(5, 10, 20, 50, 100, 200)) +
  labs(x = "2012-14 average a year (log scale)", y = "2022-24 average a year (log scale)")
for (i in seq_len(nrow(lab))) {
  r <- lab[i, ]; up <- r$excess > 0
  p_s2 <- p_s2 + annotate("text", x = r$base, y = r$late * ifelse(up, 1.12, 0.89), size = 3.1,
                          color = ifelse(r$unit == "Norfolk", accent, ink), vjust = ifelse(up, 0, 1), label = r$unit)
}

save <- function(p, f) ggsave(file.path(dir, f), p, width = 12, height = 7.5, units = "in", dpi = 200, bg = "white")
save(p_s1 + base_theme + labs(title = title, subtitle = subtitle, caption = caption), "tt_2026_51_cheap_S1.png")
save(p_s2 + base_theme + labs(title = title, subtitle = subtitle, caption = caption), "tt_2026_51_cheap_S2.png")
p12 <- (p_s1 + labs(subtitle = "1  Norfolk against the national rate")) +
       (p_s2 + labs(subtitle = "2  Every area against the national rate")) +
       plot_layout(widths = c(1, 1.15)) +
       plot_annotation(title = title, subtitle = subtitle, caption = caption) & base_theme
save(p12, "tt_2026_51_cheap_S12.png")
cat("saved; R =", round(R, 4), "| pct =", pct, "| labels:", paste(lab$unit, collapse = ", "), "\n")
