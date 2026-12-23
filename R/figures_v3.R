# figures_v3.R - figures of the components of the gain and of the persistence of regime choice, drawn at a text width
# of 150 mm from the files in output/ (written by the R steps in code/); the code follows code/18_figures.R.
# Usage, from the repository folder: PLD_ROOT=. PIC_ROOT=. Rscript R/figures_v3.R
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(readr); library(patchwork)})
ROOT <- Sys.getenv("PIC_ROOT"); O <- file.path(ROOT, "output"); FD <- file.path(Sys.getenv("PLD_ROOT"), "output_stata", "figures_v3"); dir.create(FD, showWarnings = FALSE)
navy <- "#1B3A5C"; crim <- "#B0263A"; teal <- "#2A8C82"; grey <- "#7B8088"; lgrey <- "#C9CDD3"; ink <- "#1A1A1A"
rd <- function(f) read_csv(file.path(O, f), show_col_types = FALSE, guess_max = 100000)
th <- theme_classic(base_size = 7) + theme(axis.line = element_line(linewidth = 0.3, colour = ink), axis.ticks = element_line(linewidth = 0.3, colour = ink),
  axis.text = element_text(size = 6.5, colour = ink), axis.title = element_text(size = 7, colour = ink), plot.title = element_text(size = 7, hjust = 0, colour = ink),
  plot.tag = element_text(size = 8, face = "bold"), plot.tag.position = c(0.005, 0.995), legend.position = "none", plot.margin = margin(8, 8, 4, 6))
sv <- function(p, name, w, h) {
  ggsave(file.path(FD, paste0(name, ".pdf")), p, width = w, height = h, device = "pdf")
  ggsave(file.path(FD, paste0(name, ".png")), p, width = w, height = h, dpi = 600)
}
lab <- function(x, y, s, col = ink, h = 0, sz = 6.5, ...) annotate("text", x = x, y = y, label = s, colour = col, hjust = h, size = sz / .pt, lineheight = 0.95, ...)

# ============================================================ Figure 2: persistence, state dependence and heterogeneity
hz <- rd("spell_hazards.csv") %>% mutate(x = sl, g = paste(regimen, tipo_racha), aft = grepl("posterior", tipo_racha))
p2a <- ggplot(hz, aes(x, pct_cambia, colour = regimen, linetype = aft, group = g)) + geom_line(linewidth = 0.5) + geom_point(size = 1) +
  geom_errorbar(aes(ymin = pct_cambia - 1.96 * ee_cambia, ymax = pct_cambia + 1.96 * ee_cambia), width = 0.08, linewidth = 0.25, linetype = "solid") +
  scale_colour_manual(values = c("con controles" = navy, "sin controles" = crim)) + scale_linetype_manual(values = c("TRUE" = "solid", "FALSE" = "22")) +
  lab(5.45, 66, "untested", crim, h = 1) + lab(5.45, 62, "tested", navy, h = 1) + lab(5.45, 57.5, "solid: after a switch", ink, h = 1) + lab(5.45, 53.5, "dashed: since first meet", ink, h = 1) +
  scale_x_continuous(breaks = 1:5, labels = c("1", "2", "3", "4", "5+")) + scale_y_continuous(limits = c(0, 68), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  labs(x = "Meets in the current regime", y = "Next meet in the other regime (%)", title = "Switching and tenure", tag = "a") + th
# Panel b marks, for each type of sequence, the share expected without dependence on the last regime given the common drift
# of the four-meet test: logistic(drift) for sequences that begin tested and logistic(-drift) for those that begin untested.
c4 <- rd("seq_tests.csv") %>% filter(prueba == "cuatro competencias")
drift <- c4 %>% filter(grepl("^deriva", historia)) %>% select(ambito, drift = log_odds)
c4 <- c4 %>% filter(!is.na(pct)) %>% left_join(drift, by = "ambito") %>%
  mutate(first_untested = grepl("^empieza sin", historia), same = ambito == "misma federacion", x = ifelse(first_untested, 2, 1) + ifelse(same, -0.11, 0.11),
         expected = 100 / (1 + exp(ifelse(first_untested, 1, -1) * drift)), sc = ifelse(same, "same federation", "any federation"))
p2b <- ggplot(c4, aes(x, pct, colour = sc, fill = sc)) + geom_segment(aes(x = x - 0.085, xend = x + 0.085, y = expected, yend = expected), colour = grey, linewidth = 0.42) +
  geom_linerange(aes(ymin = pct - 1.96 * ee, ymax = pct + 1.96 * ee), linewidth = 0.24) + geom_point(shape = 21, size = 1.45, stroke = 0.35) +
  scale_colour_manual(values = c("same federation" = ink, "any federation" = grey)) + scale_fill_manual(values = c("same federation" = ink, "any federation" = "white")) +
  lab(0.55, 88.6, "filled: same federation", ink) + lab(0.55, 85, "open: any federation", grey) + lab(2.42, 35, "grey bars: expected\nwithout dependence", grey, h = 1) +
  scale_x_continuous(limits = c(0.5, 2.5), breaks = 1:2, labels = c("tested, then\nuntested", "untested,\nthen tested"), expand = c(0, 0)) +
  scale_y_continuous(limits = c(30, 91), breaks = seq(30, 80, 10), expand = c(0, 0)) + labs(x = "First and fourth meets", y = "Sequences in the persistent order (%)", title = "Pull of the last regime", tag = "b") + th
sm <- rd("sim_scenarios.csv")[c(1, 2, 5, 6), ] %>% mutate(l = c("Fitted model", "No dependence on\nthe last regime", "Half the differences\nbetween lifters", "No differences\nbetween lifters"))
sm$l <- factor(sm$l, levels = rev(sm$l))
p2c <- ggplot(sm, aes(pct_mismo_regimen_siempre, l)) + geom_col(fill = teal, width = 0.6) + geom_text(aes(label = sprintf("%.1f", pct_mismo_regimen_siempre)), hjust = -0.2, size = 6.5 / .pt, colour = ink) +
  scale_x_continuous(limits = c(0, 53), breaks = seq(0, 40, 10), expand = c(0, 0)) + labs(x = "Never switch in\neight meets (%)", y = NULL, title = "Simulated persistence", tag = "c") + th
f2 <- (p2a | p2b | p2c) + plot_layout(widths = c(1.25, 1.05, 1)) & theme(plot.margin = margin(8, 12, 4, 6))
sv(f2, "fig6_persistence", 5.9, 2.7)

# ============================================================ Figure 3: anticipated gains and what happens after the first untested meet
dm <- rd("fig_dest_means.csv") %>% mutate(d = factor(recode(destino, "sigue sin controles" = "Stays\nuntested", "vuelve a controles" = "Returns\nto tested", "sin torneo" = "No\nmeet"), levels = c("Stays\nuntested", "Returns\nto tested", "No\nmeet")),
                                           cmp = recode(componente, anticipado = "Anticipated", inesperado = "Unexpected"))
p3a <- ggplot(dm, aes(d, media_kg, colour = cmp)) + geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_pointrange(aes(ymin = media_kg - 1.96 * ee, ymax = media_kg + 1.96 * ee), position = position_dodge(width = 0.4), size = 0.3, linewidth = 0.4, fatten = 2.2) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) + lab(1.2, 10.4, "Anticipated", navy) + lab(1.2, 5.3, "Unexpected", crim) +
  scale_y_continuous(limits = c(-4, 12), breaks = seq(-4, 12, 4)) + labs(x = "Within 24 months", y = "Mean component at that meet (kg)", title = "Components by what follows", tag = "a") + th
qn <- rd("quintiles_24m.csv") %>% filter(cambio == "T->U", componente %in% c("antic10", "unexp10")) %>% mutate(cmp = recode(componente, antic10 = "Anticipated", unexp10 = "Unexpected"))
p3b <- ggplot(qn, aes(media_kg, pct_permanece, colour = cmp)) + geom_line(linewidth = 0.4) + geom_pointrange(aes(ymin = ic_lo, ymax = ic_hi), size = 0.25, linewidth = 0.35, fatten = 2.2) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) + lab(24, 58.5, "Anticipated", navy, h = 1) + lab(-27, 47, "Unexpected", crim) +
  scale_x_continuous(breaks = seq(-30, 30, 15)) + scale_y_continuous(limits = c(20, 62), breaks = seq(20, 60, 10), expand = c(0, 0)) +
  labs(x = "Mean of each fifth of the component (kg)", y = "Stay untested among those\nwho compete again (%)", title = "Staying by fifths", tag = "b") + th
bs <- rd("boot_summary.csv")
c5 <- bs %>% filter(modelo %in% c("C5_sigue_sin_controles_todos", "C5_vuelve_a_controles_todos", "L5"), termino %in% c("antic10", "unexp10")) %>%
  mutate(o = factor(recode(modelo, C5_sigue_sin_controles_todos = "Stays\nuntested", C5_vuelve_a_controles_todos = "Returns\nto tested", L5 = "No\nmeet"), levels = c("Stays\nuntested", "Returns\nto tested", "No\nmeet")),
         cmp = recode(termino, antic10 = "Anticipated", unexp10 = "Unexpected"))
p3c <- ggplot(c5, aes(o, estimacion, colour = cmp)) + geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_pointrange(aes(ymin = estimacion - 1.96 * ee_bootstrap, ymax = estimacion + 1.96 * ee_bootstrap), position = position_dodge(width = 0.4), size = 0.3, linewidth = 0.4, fatten = 2.2) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) + scale_y_continuous(limits = c(-3, 3), breaks = seq(-3, 3, 1)) +
  labs(x = "Outcome within 24 months", y = "Difference per 10 kg\n(percentage points)", title = "Adjusted associations", tag = "c") + th
f3 <- (p3a | p3b | p3c) + plot_layout(widths = c(1.15, 1, 1.15)) & theme(axis.text.x = element_text(size = 6))
sv(f3, "fig5_components", 5.9, 2.7)

