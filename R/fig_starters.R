# fig_starters.R - Figure 2: who opts out among lifters who start under testing. Adjusted probabilities of each
# destination within 12 and 24 months by quintile of Dots points at the first meet, and the share of the untested among
# lifters who compete again, from column (4) of selection/output/who_opts_out_adjusted.csv (selection/01_who_opts_out.R).
# The style follows R/figures_v3.R. Writes fig_starters.pdf and fig_starters.png to selection/figures/.
# Usage, from the repository folder: Rscript R/fig_starters.R
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
FD <- file.path("selection", "figures"); dir.create(FD, showWarnings = FALSE)
navy <- "#1B3A5C"; crim <- "#B0263A"; grey <- "#7B8088"; ink <- "#1A1A1A"
th <- theme_classic(base_size = 7) + theme(axis.line = element_line(linewidth = 0.2, colour = ink), axis.ticks = element_line(linewidth = 0.2, colour = ink),
  axis.text = element_text(size = 6.5, colour = ink), axis.title = element_text(size = 7, colour = ink), plot.title = element_text(size = 7, hjust = 0, colour = ink),
  plot.tag = element_text(size = 8, face = "bold"), plot.tag.position = c(0.005, 0.995), legend.position = "none", plot.margin = margin(8, 4, 4, 6))
lab <- function(x, y, s, col = ink) annotate("text", x = x, y = y, label = s, colour = col, hjust = 0, size = 6.5 / .pt, lineheight = 0.95)
xq <- scale_x_continuous(limits = c(0.7, 6.7), breaks = 1:5, expand = c(0, 0), guide = guide_axis(cap = "both"))
a <- read_csv(file.path("selection", "output", "who_opts_out_adjusted.csv"), show_col_types = FALSE) %>%
  filter(column == 4, group_type == "Dots quintile") %>% mutate(q = as.integer(substr(group, 2, 2)))

series <- tibble(outcome = c("stays_tested", "opts_out", "no_later_meet"), label = c("tested\nonly", "untested at\nleast once", "no later\nmeet"))
panel <- function(w, title, tag, ylab) {
  d <- a %>% filter(window == w, outcome %in% series$outcome)
  end <- d %>% filter(q == 5) %>% left_join(series, by = "outcome")
  ggplot(d, aes(q, adj_prob, colour = outcome, shape = outcome)) + geom_line(linewidth = 0.38) +
    geom_linerange(aes(ymin = adj_prob - 1.96 * se, ymax = adj_prob + 1.96 * se), linewidth = 0.24) + geom_point(size = 1.4) +
    geom_text(data = end, aes(x = 5.3, label = label), hjust = 0, size = 6.5 / .pt, lineheight = 0.95) +
    scale_colour_manual(values = c(stays_tested = navy, opts_out = crim, no_later_meet = grey)) +
    scale_shape_manual(values = c(stays_tested = 16, opts_out = 17, no_later_meet = 15)) +
    xq + scale_y_continuous(limits = c(0, 75), breaks = seq(0, 60, 20), expand = c(0, 0)) + coord_cartesian(clip = "off") +
    labs(x = "Quintile of Dots points\nat the first meet", y = ylab, title = title, tag = tag) + th
}
u <- a %>% filter(outcome == "untested_among_competing") %>% mutate(x = q + ifelse(window == 12, -0.07, 0.07), w = factor(window))
endu <- u %>% filter(q == 5) %>% mutate(label = paste0(window, "\nmonths"))
pc <- ggplot(u, aes(x, adj_prob, group = w)) + geom_line(aes(linetype = w), colour = crim, linewidth = 0.38) +
  geom_linerange(aes(ymin = adj_prob - 1.96 * se, ymax = adj_prob + 1.96 * se), colour = crim, linewidth = 0.24) +
  geom_point(aes(fill = w), shape = 21, colour = crim, size = 1.4, stroke = 0.45) +
  geom_text(data = endu, aes(x = 5.3, label = label), colour = crim, hjust = 0, size = 6.5 / .pt, lineheight = 0.95) +
  scale_linetype_manual(values = c(`12` = "22", `24` = "solid")) + scale_fill_manual(values = c(`12` = "white", `24` = crim)) +
  xq + scale_y_continuous(limits = c(15, 35), breaks = seq(15, 35, 5), expand = c(0, 0)) + coord_cartesian(clip = "off") +
  labs(x = "Quintile of Dots points\nat the first meet", y = "Untested (%)", title = "Those who compete again", tag = "c") + th
f <- (panel(12, "Within 12 months", "a", "Adjusted probability (%)") | panel(24, "Within 24 months", "b", NULL) | pc)
ggsave(file.path(FD, "fig_starters.pdf"), f, width = 5.9, height = 2.55, device = "pdf")
ggsave(file.path(FD, "fig_starters.png"), f, width = 5.9, height = 2.55, dpi = 600)
