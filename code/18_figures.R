# 18_figures.R - figuras finales del manuscrito (PDF vectorial y PNG de 600 dpi), ancho de doble columna (180 mm)
# Entradas: salidas de output/ (08, 09, 12, 15, 16, 17). Salidas: figures/fig1 a fig6 (.pdf y .png)
# Texto de 6 a 8 puntos al tamanio final; un color por entidad en todas las figuras: azul = con controles o componente
# anticipado segun el panel indicado en cada leyenda; rojo = sin controles o componente inesperado; verde = agregados.
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(readr)
  library(patchwork)
})
O <- out
FD <- file.path(work, "figures")
dir.create(FD, showWarnings = FALSE)
navy <- "#1B3A5C"
crim <- "#B0263A"
teal <- "#2A8C82"
grey <- "#7B8088"
lgrey <- "#C9CDD3"
ink <- "#1A1A1A"
rd <- function(f) read_csv(file.path(O, f), show_col_types = FALSE, guess_max = 100000)
th <- theme_classic(base_size = 7) + theme(
  axis.line = element_line(linewidth = 0.3, colour = ink), axis.ticks = element_line(linewidth = 0.3, colour = ink),
  axis.text = element_text(size = 6, colour = ink), axis.title = element_text(size = 7, colour = ink), plot.title = element_text(size = 7, hjust = 0, colour = ink),
  plot.tag = element_text(size = 8, face = "bold"), plot.tag.position = c(0.005, 0.995), legend.position = "none", plot.margin = margin(8, 8, 4, 6)
)
sv <- function(p, name, w, h) {
  ggsave(file.path(FD, paste0(name, ".pdf")), p, width = w, height = h, device = "pdf")
  ggsave(file.path(FD, paste0(name, ".png")), p, width = w, height = h, dpi = 600)
}
lab <- function(x, y, s, col = ink, h = 0, sz = 6, ...) annotate("text", x = x, y = y, label = s, colour = col, hjust = h, size = sz / .pt, lineheight = 0.95, ...)

# ============================================================ Figure 1: the choice, the setting and persistence
bx <- data.frame(
  x0 = c(0.6, 20.7, 40.8, 60.9, 81), x1 = c(19, 39.1, 59.2, 79.3, 99.4), t1 = c("Regime choice", "Preparation", "Openers", "Result", "Next choice"),
  t2 = c("tested or untested\ndivision", "training before\nthe meet", "first attempts, chosen\nbefore lifting", "total lifted\nat the meet", "same regime, the other,\nor no meet in 24 months")
)
p1a <- ggplot() +
  geom_rect(data = bx, aes(xmin = x0, xmax = x1, ymin = 17, ymax = 29), fill = "white", colour = ink, linewidth = 0.3) +
  geom_text(data = bx, aes(x = (x0 + x1) / 2, y = 26.3, label = t1), size = 7 / .pt, fontface = "bold", colour = ink) +
  geom_text(data = bx, aes(x = (x0 + x1) / 2, y = 21.2, label = t2), size = 6 / .pt, lineheight = 0.95, colour = ink) +
  geom_segment(data = data.frame(x = c(19.2, 39.3, 59.4, 79.5), xe = c(20.5, 40.6, 60.7, 80.8)), aes(x = x, xend = xe, y = 23, yend = 23), arrow = arrow(length = unit(1.1, "mm"), type = "closed"), linewidth = 0.3, colour = ink) +
  annotate("rect", xmin = 10, xmax = 42, ymin = 6.8, ymax = 10.4, fill = lgrey, colour = NA) +
  annotate("rect", xmin = 42, xmax = 70, ymin = 6.8, ymax = 10.4, fill = navy, colour = NA) +
  annotate("rect", xmin = 70, xmax = 90, ymin = 6.8, ymax = 10.4, fill = crim, colour = NA) +
  lab(10, 13, "Change in the total since the previous meet, split into three parts", h = 0, sz = 6.5) +
  lab(26, 3.6, "Trajectory\nexpected from past results", h = 0.5) +
  lab(56, 3.6, "Anticipated\nadded once openers are known", col = navy, h = 0.5) +
  lab(80, 3.6, "Unexpected\nresult minus anticipated", col = crim, h = 0.5) +
  scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.5, 30), expand = c(0, 0)) +
  theme_void(base_size = 7) +
  theme(plot.tag = element_text(size = 8, face = "bold"), plot.tag.position = c(0.005, 0.99), plot.margin = margin(8, 4, 2, 6)) +
  labs(tag = "a")
ts <- rd("tested_share_mixed_us.csv") %>%
  filter(year >= 2014) %>%
  mutate(s = recode(serie, "Todas las participaciones" = "All entries", "Primera competencia del levantador" = "First meets", "Decil superior de fuerza" = "Strongest tenth"))
nu <- rd("tested_share_no_uspa.csv") %>% filter(year >= 2014) # misma definicion sin la federacion mas grande
p1b <- ggplot(ts, aes(year, pct_con_controles, colour = s)) +
  geom_ribbon(aes(ymin = lo, ymax = hi, fill = s), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 0.9) +
  geom_line(data = nu, aes(year, pct_con_controles), inherit.aes = FALSE, colour = grey, linewidth = 0.45, linetype = "22") +
  geom_point(data = nu, aes(year, pct_con_controles), inherit.aes = FALSE, colour = grey, size = 0.7) +
  lab(2014, 62.5, "Without the largest federation", grey) +
  scale_colour_manual(values = c("All entries" = navy, "First meets" = teal, "Strongest tenth" = crim)) +
  scale_fill_manual(values = c("All entries" = navy, "First meets" = teal, "Strongest tenth" = crim)) +
  lab(2026.3, ts$pct_con_controles[ts$year == 2026 & ts$s == "All entries"] + 4, "All entries", navy) +
  lab(2026.3, ts$pct_con_controles[ts$year == 2026 & ts$s == "First meets"] - 4, "First meets", teal) +
  lab(2026.3, ts$pct_con_controles[ts$year == 2026 & ts$s == "Strongest tenth"], "Strongest\ntenth", crim) +
  scale_x_continuous(breaks = seq(2014, 2026, 4)) +
  scale_y_continuous(breaks = seq(0, 80, 20), expand = c(0, 0)) +
  coord_cartesian(xlim = c(2013.6, 2026.4), ylim = c(0, 80), expand = FALSE, clip = "off") +
  labs(x = "Year", y = "Entries in the tested regime (%)", title = "Tested share of entries", tag = "b") +
  th +
  theme(plot.margin = margin(8, 46, 4, 6))
sq <- rd("sequence_test.csv") %>% mutate(h = factor(recode(sec, TT = "tested,\ntested", UT = "untested,\ntested", TU = "tested,\nuntested", UU = "untested,\nuntested"), levels = c("tested,\ntested", "untested,\ntested", "tested,\nuntested", "untested,\nuntested")))
p1c <- ggplot(sq, aes(h, pct_U_en_tercera)) +
  geom_col(fill = crim, width = 0.62) +
  geom_errorbar(aes(ymin = pct_U_en_tercera - 1.96 * ee, ymax = pct_U_en_tercera + 1.96 * ee), width = 0.14, linewidth = 0.3, colour = ink) +
  geom_text(aes(y = pct_U_en_tercera + 1.96 * ee + 4, label = sprintf("%.1f", pct_U_en_tercera)), size = 6 / .pt, colour = ink) +
  scale_y_continuous(limits = c(0, 90), breaks = seq(0, 80, 20), expand = c(0, 0)) +
  labs(x = "Regimes of the first two meets", y = "Third meet untested (%)", title = "The first two choices predict the third", tag = "c") +
  th
f1 <- p1a / (p1b | p1c) + plot_layout(heights = c(1, 1.25))
sv(f1, "fig1_choice_setting", 7.08, 5.0)

# ============================================================ Figure 2: persistence, state dependence and heterogeneity
hz <- rd("spell_hazards.csv") %>% mutate(x = sl, g = paste(regimen, tipo_racha), aft = grepl("posterior", tipo_racha))
p2a <- ggplot(hz, aes(x, pct_cambia, colour = regimen, linetype = aft, group = g)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1) +
  geom_errorbar(aes(ymin = pct_cambia - 1.96 * ee_cambia, ymax = pct_cambia + 1.96 * ee_cambia), width = 0.08, linewidth = 0.25, linetype = "solid") +
  scale_colour_manual(values = c("con controles" = navy, "sin controles" = crim)) +
  scale_linetype_manual(values = c("TRUE" = "solid", "FALSE" = "22")) +
  lab(5.45, 66, "untested", crim, h = 1) +
  lab(5.45, 62, "tested", navy, h = 1) +
  lab(5.45, 57.5, "solid: after a switch", ink, h = 1) +
  lab(5.45, 53.5, "dashed: since first meet", ink, h = 1) +
  scale_x_continuous(breaks = 1:5, labels = c("1", "2", "3", "4", "5+")) +
  scale_y_continuous(limits = c(0, 68), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  labs(x = "Meets in the current regime", y = "Next meet in the other regime (%)", title = "Switching declines with tenure", tag = "a") +
  th
c4 <- rd("seq_tests.csv") %>%
  filter(prueba == "cuatro competencias", !is.na(pct)) %>%
  mutate(grp = ifelse(grepl("empieza sin", historia), "untested,\nthen tested", "tested, then\nuntested"), sc = ifelse(ambito == "misma federacion", "same federation", "any federation"))
c4$sc <- factor(c4$sc, levels = c("same federation", "any federation"))
p2b <- ggplot(c4, aes(grp, pct, colour = sc, shape = sc)) +
  geom_hline(yintercept = 50, linewidth = 0.3, linetype = "22", colour = grey) +
  geom_pointrange(aes(ymin = pct - 1.96 * ee, ymax = pct + 1.96 * ee), position = position_dodge(width = 0.45), size = 0.3, linewidth = 0.4) +
  scale_colour_manual(values = c("same federation" = ink, "any federation" = grey)) +
  scale_shape_manual(values = c("same federation" = 16, "any federation" = 1)) +
  lab(2.45, 47.4, "no dependence", grey, h = 1) +
  lab(0.55, 88.6, "filled: same federation", ink) +
  lab(0.55, 85, "open: any federation", grey) +
  scale_y_continuous(limits = c(40, 91), breaks = seq(40, 80, 10), expand = c(0, 0)) +
  labs(x = "First and fourth meets", y = "Sequences in the persistent order (%)", title = "The last regime adds a modest pull", tag = "b") +
  th
sm <- rd("sim_scenarios.csv")[c(1, 2, 5, 6), ] %>% mutate(l = c("Fitted model", "No dependence on\nthe last regime", "Half the differences\nbetween lifters", "No differences\nbetween lifters"))
sm$l <- factor(sm$l, levels = rev(sm$l))
p2c <- ggplot(sm, aes(pct_mismo_regimen_siempre, l)) +
  geom_col(fill = teal, width = 0.6) +
  geom_text(aes(label = sprintf("%.1f", pct_mismo_regimen_siempre)), hjust = -0.2, size = 6 / .pt, colour = ink) +
  scale_x_continuous(limits = c(0, 53), breaks = seq(0, 40, 10), expand = c(0, 0)) +
  labs(x = "Never switch in eight meets (%)", y = NULL, title = "Simulated persistence", tag = "c") +
  th
f2 <- (p2a | p2b | p2c) + plot_layout(widths = c(1.2, 1.1, 1)) & theme(plot.margin = margin(8, 12, 4, 6))
sv(f2, "fig2_persistence", 7.08, 2.8)

# ============================================================ Figure 3: anticipated gains and what happens after the first untested meet
dm <- rd("fig_dest_means.csv") %>% mutate(
  d = factor(recode(destino, "sigue sin controles" = "Stays\nuntested", "vuelve a controles" = "Returns\nto tested", "sin torneo" = "No meet in\n24 months"), levels = c("Stays\nuntested", "Returns\nto tested", "No meet in\n24 months")),
  cmp = recode(componente, anticipado = "Anticipated", inesperado = "Unexpected")
)
p3a <- ggplot(dm, aes(d, media_kg, colour = cmp)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_pointrange(aes(ymin = media_kg - 1.96 * ee, ymax = media_kg + 1.96 * ee), position = position_dodge(width = 0.4), size = 0.3, linewidth = 0.4) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) +
  lab(1.2, 10.4, "Anticipated", navy) +
  lab(1.2, 5.3, "Unexpected", crim) +
  scale_y_continuous(limits = c(-4, 12), breaks = seq(-4, 12, 4)) +
  labs(x = "After the first untested meet", y = "Mean component at that meet (kg)", title = "Components by what follows", tag = "a") +
  th
qn <- rd("quintiles_24m.csv") %>%
  filter(cambio == "T->U", componente %in% c("antic10", "unexp10")) %>%
  mutate(cmp = recode(componente, antic10 = "Anticipated", unexp10 = "Unexpected"))
p3b <- ggplot(qn, aes(media_kg, pct_permanece, colour = cmp)) +
  geom_line(linewidth = 0.4) +
  geom_pointrange(aes(ymin = ic_lo, ymax = ic_hi), size = 0.25, linewidth = 0.35) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) +
  lab(24, 58.5, "Anticipated", navy, h = 1) +
  lab(-27, 47, "Unexpected", crim) +
  scale_x_continuous(breaks = seq(-30, 30, 15)) +
  scale_y_continuous(limits = c(20, 62), breaks = seq(20, 60, 10), expand = c(0, 0)) +
  labs(x = "Mean of each fifth of the component (kg)", y = "Stay untested among those\nwho compete again (%)", title = "Staying by fifths of each part", tag = "b") +
  th
bs <- rd("boot_summary.csv")
c5 <- bs %>%
  filter(modelo %in% c("C5_sigue_sin_controles_todos", "C5_vuelve_a_controles_todos", "L5"), termino %in% c("antic10", "unexp10")) %>%
  mutate(
    o = factor(recode(modelo, C5_sigue_sin_controles_todos = "Stays\nuntested", C5_vuelve_a_controles_todos = "Returns\nto tested", L5 = "No meet in\n24 months"), levels = c("Stays\nuntested", "Returns\nto tested", "No meet in\n24 months")),
    cmp = recode(termino, antic10 = "Anticipated", unexp10 = "Unexpected")
  )
p3c <- ggplot(c5, aes(o, estimacion, colour = cmp)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_pointrange(aes(ymin = estimacion - 1.96 * ee_bootstrap, ymax = estimacion + 1.96 * ee_bootstrap), position = position_dodge(width = 0.4), size = 0.3, linewidth = 0.4) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) +
  scale_y_continuous(limits = c(-3, 3), breaks = seq(-3, 3, 1)) +
  labs(x = "Outcome within 24 months", y = "Difference per 10 kg\n(percentage points)", title = "Adjusted associations", tag = "c") +
  th
f3 <- (p3a | p3b | p3c)
sv(f3, "fig3_anticipated", 7.08, 2.8)

# ============================================================ Figure 4: surprises and the state the lifter is in
tn <- rd("fig_tent.csv") %>%
  filter(componente == "inesperado") %>%
  mutate(v = recode(version, "tres intentos" = "three openers", "solo sentadilla" = "squat opener only"))
p4a <- ggplot(tn, aes(x_kg, est, colour = v, fill = v)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.13, colour = NA) +
  geom_line(aes(linetype = v), linewidth = 0.5) +
  scale_colour_manual(values = c("three openers" = crim, "squat opener only" = ink)) +
  scale_fill_manual(values = c("three openers" = crim, "squat opener only" = ink)) +
  scale_linetype_manual(values = c("three openers" = "solid", "squat opener only" = "22")) +
  lab(-39, 5.5, "three openers", crim) +
  lab(-39, -24, "squat opener only", ink) +
  scale_x_continuous(breaks = seq(-40, 40, 20)) +
  scale_y_continuous(limits = c(-27, 8), breaks = seq(-25, 5, 5)) +
  labs(x = "Unexpected component at the first untested meet (kg)", y = "Return to tested, relative to\nno surprise (percentage points)", title = "Return to testing by size of the surprise", tag = "a") +
  th
st <- bs %>%
  filter(modelo %in% c("L1", "L3c", "L3a", "L3b", "L1s", "L3c_s", "L3a_s", "L3b_s")) %>%
  mutate(
    sq = grepl("s$", modelo), base = sub("_?s$", "", modelo), cmp = ifelse(grepl("antic", termino), "Anticipated", "Unexpected"),
    s = factor(recode(base, L1 = "First\nuntested meet", L3c = "First\ntested meet", L3b = "Untested,\nestablished", L3a = "Tested,\nnever untested"), levels = c("First\nuntested meet", "Untested,\nestablished", "First\ntested meet", "Tested,\nnever untested")),
    grp = paste(cmp, sq)
  )
st$grp <- factor(st$grp, levels = c("Anticipated FALSE", "Anticipated TRUE", "Unexpected FALSE", "Unexpected TRUE"))
p4b <- ggplot(st, aes(s, estimacion, colour = cmp, shape = sq, group = grp)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_pointrange(aes(ymin = estimacion - 1.96 * ee_bootstrap, ymax = estimacion + 1.96 * ee_bootstrap), position = position_dodge(width = 0.62), size = 0.28, linewidth = 0.35) +
  scale_colour_manual(values = c(Anticipated = navy, Unexpected = crim)) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 1)) +
  lab(1.55, 1.75, "Anticipated", navy) +
  lab(1.55, 1.25, "Unexpected", crim) +
  lab(3.05, 1.75, "filled: three openers", ink) +
  lab(3.05, 1.25, "open: squat opener only", ink) +
  scale_y_continuous(limits = c(-3.3, 2), breaks = seq(-3, 2, 1)) +
  labs(x = "Meet at which performance is measured", y = "Next meet in the other regime,\ndifference per 10 kg (percentage points)", title = "Associations by position of the lifter", tag = "b") +
  th
f4 <- (p4a | p4b) + plot_layout(widths = c(1, 1.45))
sv(f4, "fig4_surprises_states", 7.08, 2.9)

# ============================================================ Figure 5: aggregate consequences
dc <- rd("decomp_tested_share.csv") %>% filter(ambito == "federaciones mixtas de EE. UU.", anio >= 2017)
cu <- bind_rows(lapply(
  list(c("cambios_de_quienes_siguen", "Continuing lifters\nchange regime"), c("debutantes", "First-time lifters"), c("otros_ingresos", "Other arrivals"), c("salidas", "Exits"), c("repeso_de_quienes_siguen", "Reweighting"), c("cambio", "Total change")),
  function(k) data.frame(anio = c(2016, dc$anio), v = c(0, cumsum(dc[[k[1]]])), s = k[2])
))
cols5 <- c("Continuing lifters\nchange regime" = navy, "First-time lifters" = teal, "Other arrivals" = grey, "Exits" = crim, "Reweighting" = lgrey, "Total change" = ink)
e5 <- cu %>% filter(anio == 2026)
p5a <- ggplot(cu, aes(anio, v, colour = s)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = grey) +
  geom_line(aes(linewidth = s == "Total change")) +
  scale_linewidth_manual(values = c("TRUE" = 0.8, "FALSE" = 0.45)) +
  scale_colour_manual(values = cols5) +
  lab(2026.4, e5$v[e5$s == "Continuing lifters\nchange regime"], "Continuing lifters\nchange regime", navy) +
  lab(2026.4, e5$v[e5$s == "Total change"], "Total change", ink) +
  lab(2026.4, 2.5, "Reweighting", grey) +
  lab(2026.4, -2.6, "Other arrivals", grey) +
  lab(2026.4, -7.6, "First-time lifters", teal) +
  lab(2026.4, -12.6, "Exits", crim) +
  scale_x_continuous(breaks = seq(2016, 2026, 2)) +
  scale_y_continuous(breaks = seq(0, 75, 25)) +
  coord_cartesian(xlim = c(2015.7, 2026.2), ylim = c(-16, 76), expand = FALSE, clip = "off") +
  labs(x = "Year", y = "Cumulative contribution to the tested\nshare since 2016 (percentage points)", title = "Accounting for the change in the tested share", tag = "a") +
  th +
  theme(plot.margin = margin(8, 66, 4, 6))
cv <- read_csv(file.path(O, "coverage_by_strength.csv"), show_col_types = FALSE) %>% filter(per %in% c("2014-17", "2022-26"))
cvl <- bind_rows(lapply(1:nrow(cv), function(i) data.frame(per = cv$per[i], dec = 1:10, v = as.numeric(unlist(cv[i, 2:11])))))
p5b <- ggplot(cvl, aes(dec, v, colour = per)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1) +
  scale_colour_manual(values = c("2014-17" = grey, "2022-26" = navy)) +
  lab(1.2, 92, "2022-26", navy) +
  lab(1.2, 64, "2014-17", grey) +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(limits = c(40, 100), breaks = seq(40, 100, 20), expand = c(0, 0)) +
  labs(x = "Tenth of relative strength (10 = strongest)", y = "Entries in the tested regime (%)", title = "Tested share by relative strength", tag = "b") +
  th
f5 <- (p5a | p5b) + plot_layout(widths = c(1.35, 1))
sv(f5, "fig5_aggregate", 7.08, 2.9)

# ============================================================ Figure 6: out-of-sample prediction
pm <- rd("prediction_metrics.csv")
pb <- rd("prediction_boot.csv")
a6 <- pm %>%
  filter(grepl("estricto", esquema), objetivo %in% c("y_u", "y_ret"), modelo %in% c("M1", "M2", "M3", "M5")) %>%
  mutate(cantidad = paste0("auc_", modelo)) %>%
  left_join(pb %>% filter(grepl("estricto", esquema)) %>% select(objetivo, cantidad, p2_5, p97_5), by = c("objetivo", "cantidad")) %>%
  filter(!(objetivo == "y_ret" & modelo == "M1")) %>%
  mutate(
    ml = factor(recode(modelo, M1 = "Current\nregime", M2 = "plus\nhistory", M3 = "plus\nperformance", M5 = "plus\nlearning"), levels = c("Current\nregime", "plus\nhistory", "plus\nperformance", "plus\nlearning")),
    tg = recode(objetivo, y_u = "Regime of the next meet", y_ret = "Return after a first untested meet")
  )
a6$ml <- factor(recode(as.character(a6$modelo), M1 = "Current regime", M2 = "plus history and\ncharacteristics", M3 = "plus performance\nparts", M5 = "plus learning\nterm"), levels = rev(c("Current regime", "plus history and\ncharacteristics", "plus performance\nparts", "plus learning\nterm")))
p6a <- ggplot(a6, aes(auc, ml, colour = tg)) +
  geom_vline(xintercept = 0.5, linewidth = 0.3, linetype = "22", colour = grey) +
  geom_pointrange(aes(xmin = p2_5, xmax = p97_5), size = 0.3, linewidth = 0.4) +
  scale_colour_manual(values = c("Regime of the next meet" = navy, "Return after a first untested meet" = crim)) +
  lab(0.9, 4.42, "Regime of the next meet", navy, h = 1) +
  lab(0.6, 3.75, "Return after a first\nuntested meet", crim, h = 0) +
  lab(0.505, 0.62, "chance", grey) +
  scale_x_continuous(limits = c(0.45, 0.9), breaks = seq(0.5, 0.9, 0.1), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.7))) +
  labs(y = "Information used", x = "Area under the curve, meets of 2021-24", title = "Trained on meets up to 2018", tag = "a") +
  th
lo <- pm %>%
  filter(!grepl("temporal", esquema), objetivo == "y_u", modelo %in% c("M2", "M3")) %>%
  mutate(f = ifelse(grepl("paises", esquema), "Outside the US", sub("sin la federacion ", "", esquema)))
ord <- lo %>%
  filter(modelo == "M2") %>%
  arrange(auc) %>%
  pull(f)
lo$f <- factor(lo$f, levels = ord)
p6b <- ggplot(lo, aes(auc, f)) +
  geom_line(aes(group = f), linewidth = 0.3, colour = lgrey) +
  geom_point(aes(colour = modelo, shape = modelo), size = 1.5) +
  scale_colour_manual(values = c(M2 = ink, M3 = crim)) +
  scale_shape_manual(values = c(M2 = 16, M3 = 1)) +
  lab(0.69, 10.9, "filled: history\nopen: plus\nperformance", ink, h = 0) +
  scale_x_continuous(limits = c(0.68, 0.92), breaks = seq(0.7, 0.9, 0.1)) +
  labs(x = "Area under the curve", y = "Held-out federation", title = "Left-out federations", tag = "b") +
  th
ag <- rd("prediction_aggregate.csv")
agl <- bind_rows(data.frame(anio = ag$anio, v = ag$observada, s = "Observed"), data.frame(anio = ag$anio, v = ag$predicha_M2, s = "Predicted"))
p6c <- ggplot(agl, aes(anio, v, colour = s, linetype = s)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1) +
  scale_colour_manual(values = c(Observed = ink, Predicted = teal)) +
  scale_linetype_manual(values = c(Observed = "solid", Predicted = "22")) +
  lab(2021.15, 56.5, "Predicted", teal) +
  lab(2021.0, 33.5, "Observed", ink) +
  scale_x_continuous(breaks = 2021:2024, expand = expansion(add = 0.3)) +
  scale_y_continuous(limits = c(20, 60), breaks = seq(20, 60, 10), expand = c(0, 0)) +
  labs(x = "Year of the meet", y = "Next meet untested (%)", title = "Aggregate forecast", tag = "c") +
  th
f6 <- (p6a | p6b | p6c) + plot_layout(widths = c(1.3, 1, 0.9))
sv(f6, "fig6_prediction", 7.08, 2.8)
cat("figuras guardadas en", FD, "\n")
