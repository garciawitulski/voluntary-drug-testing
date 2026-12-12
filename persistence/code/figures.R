# Figures for the analysis of events with both regimes.
suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
fd <- file.path(work, "persistence", "figures")
dir.create(fd, recursive = TRUE, showWarnings = FALSE)
rd <- function(name) fread(file.path(out, paste0(name, ".csv")))
blue <- "#194663"
red <- "#A83340"
green <- "#16786E"
gray <- "#536476"
style <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 11),
        strip.text = element_text(face = "bold"), axis.title = element_text(size = 9),
        plot.margin = margin(9, 12, 8, 9))
save_plot <- function(p, name, width = 10, height = 4.6) {
  for (ext in c("pdf", "png")) {
    ggsave(file.path(fd, paste0(name, ".", ext)), p, width = width, height = height,
           dpi = 600, bg = "white")
  }
}
trend <- function(x, title) {
  z <- melt(x, id.vars = "time", variable.name = "Series")
  ggplot(z, aes(time, value, colour = Series)) +
    geom_line(linewidth = 0.7) + geom_point(size = 1.1) +
    scale_colour_manual(values = c(green, blue, gray, red)) +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = title, x = NULL, y = "Share (%)", colour = NULL) + style
}
annual <- rd("p1_opportunity_series")[year >= 2013,
  .(time = year, Both = pct_same_event, Tested = pct_tested, Same = stay_rate)]
quarters <- rd("r1_first_stage")[q >= "2021Q1",
  .(time = as.numeric(substr(q, 1, 4)) + (as.numeric(substr(q, 6, 6)) - .5) / 4,
    Both = pct_decisions_same_event, Tested = pct_tested, Same = stay_rate,
    "Combined city-days" = pct_city_days_combined)]
a <- trend(annual, "a   All mixed federations")
b <- trend(quarters, "b   USPA by quarter") +
  geom_vline(xintercept = c(2023, 2024 + 72/366), linetype = 2, colour = gray)
save_plot((a | b) + plot_annotation(caption = "Both = both regimes available. Same = previous regime retained. Vertical lines mark the USPA rule changes."), "fig1_opportunities", 11)

forest <- function(d, title, axis, line = 0) {
  d <- copy(d)
  d[, label := factor(label, levels = rev(unique(label)))]
  ggplot(d, aes(100 * coef, label)) +
    geom_vline(xintercept = line, linetype = 2, colour = gray) +
    geom_errorbar(aes(xmin = 100 * (coef - 1.96 * se), xmax = 100 * (coef + 1.96 * se)),
                  width = .2, orientation = "y", colour = blue) +
    geom_point(size = 2, colour = blue) + labs(x = axis, y = NULL, title = title) + style
}
debut <- rd("h2_debut_model")[!grepl("missing", term)]
debut[, label := c("Women vs men", "Age under 24 vs 24-39", "Age 40+ vs 24-39",
                   paste("Strength quintile", 2:5, "vs 1"))]
a <- forest(debut, "a   Choice at the first meet", "Difference in tested participation (pp)")
nv <- rd("h2_novice_vs_experienced")
nv <- nv[!startsWith(group, "debut")]
nv[, previous := ifelse(endsWith(group, "untested"), "Untested", "Tested")]
nv[, meets := factor(sub(" .*", "", group), levels = c("1", "2-3", "4-9", ">=10"))]
nv[, half := 1.96 * sqrt(pct_tested * (100 - pct_tested) / n)]
b <- ggplot(nv, aes(meets, pct_tested, colour = previous, group = previous)) +
  geom_hline(yintercept = rd("h2_debut_means")[1, pct_tested], linetype = 2) +
  geom_line() + geom_errorbar(aes(ymin = pct_tested - half, ymax = pct_tested + half), width = .15) +
  geom_point(aes(shape = n < 200), size = 2) + scale_shape_manual(values = c(16, 1), guide = "none") +
  scale_colour_manual(values = c(blue, red)) + labs(x = "Previous meets", y = "Tested (%)",
  colour = "Last meet", title = "b   Choices after the first meet") + style
save_plot(a | b, "fig2_sorting")

lad <- rd("p1_ladder")
gap <- 100 * lad[column == "(5)", coef]
rob <- rd("p1_robustness")
spec <- rbindlist(list(lad, rob[c(2:6, 8:10)], rd("p1_robust_noloc"), rob[7]), fill = TRUE)
spec[, label := c("Unadjusted", "Controls", "City", "City and year", "Event",
 "City, date and federation", "Single records", "Sex and age band", "Including assigned regimes",
 "Cluster by event", "USPA", "Other federations", "Tested/Open pairs", "Include missing locations", "Event and lifter")]
a <- forest(spec, "a   Persistence across specifications", "Persistence gap (pp)", gap)
stay <- rd("p1_stay_rates")[previous != "any" & sample != "all decisions"]
b <- ggplot(stay, aes(stay_rate, sample, colour = previous)) +
  geom_point(size = 2, position = position_dodge(.45)) +
  geom_errorbar(aes(xmin = stay_rate - 1.96 * se, xmax = stay_rate + 1.96 * se),
    orientation = "y", width = .15, position = position_dodge(.45)) +
  scale_colour_manual(values = c(blue, red)) + labs(title = "b   Staying in the same regime", x = "Share (%)", y = NULL, colour = "Last meet") + style
sq <- rd("seq_tests")[prueba == "cuatro competencias" & is.finite(pct)]
sq[, scope := ifelse(ambito == "misma federacion", "Same federation", "Any federation")]
sq[, first := ifelse(grepl("UUTT", historia), "Untested", "Tested")]
sq[, mid := (pct + 100 * 1.96^2 / (2 * n)) / (1 + 1.96^2 / n)]
sq[, half := 1.96 * sqrt(pct * (100 - pct) / n + 2500 * 1.96^2 / n^2) / (1 + 1.96^2 / n)]
cplot <- ggplot(sq, aes(mid, scope, colour = first)) +
  geom_errorbar(aes(xmin = mid - half, xmax = mid + half), width = .15, orientation = "y", position = position_dodge(.45)) +
  geom_point(aes(x = pct), size = 2, position = position_dodge(.45)) +
  scale_colour_manual(values = c(blue, red)) + labs(title = "c   Four-meet sequences", x = "In persistent order (%)", y = NULL, colour = "First meet") + style
save_plot(a | (b / cplot), "fig3_persistence", 11, 6)

gp <- rd("h1_gaps")
gp[, label := group]
gp[, coef := gap]
tests <- rd("h1_tests")
tests[, facet := paste0(dimension, "  (Holm P ", ifelse(p_holm < .001, "<0.001", sprintf("= %.3f", p_holm)), ")")]
gp[, facet := factor(tests$facet[match(dimension, tests$dimension)], levels = tests$facet)]
p <- forest(gp, "Persistence by lifter and meet characteristics", "Persistence gap (pp)", gap) +
  facet_grid(facet ~ ., scales = "free_y", space = "free_y") + theme(strip.text.y = element_text(angle = 0))
save_plot(p, "fig4_heterogeneity", 9.5, 7.5)

bins <- rd("e1_bins")
bins[, half := 1.96 * sqrt(pct_tested * (100 - pct_tested) / decisions)]
a <- ggplot(bins, aes(d_pct, pct_tested)) + geom_point(colour = green) +
  geom_hline(yintercept = weighted.mean(bins$pct_tested, bins$decisions), linetype = 2) +
  geom_errorbar(aes(ymin = pct_tested - half, ymax = pct_tested + half), width = .5, colour = green) +
  labs(title = "a   Expected standing", x = "Expected percentile, tested minus untested", y = "Tested (%)") + style
em <- rd("e1_main")
ec <- rd("e1_complement")[fe == "Name + year"]
co <- rbindlist(list(em, ec), fill = TRUE)
co[, label := paste(c("Percentile", "Win", "Record")[match(measure, c("pct","win","rec"))], ifelse(fe == "event", "by event", "by lifter and year"))]
b <- forest(co, "b   Competitive prospects", "Change in tested participation per 10 points (pp)")
sdw <- rd("e1_summary")[measure %in% c("delta_pct","delta_win"), sd_within_event]
units <- data.table(label = c("Last regime", "Percentile", "Win"),
                    pp = c(gap, 10 * em[match(c("pct","win"), measure), coef] * sdw))
cplot <- ggplot(units, aes(pp, label)) + geom_col(fill = blue, width = .5) +
  labs(title = "c   One within-event SD vs the last regime", x = "Difference (pp)", y = NULL) + style
save_plot(a | (b / cplot), "fig5_expectations", 11, 6.5)

es <- rd("r1_event_study")
es[, panel := factor(outcome, levels = c("switch","compete","tested","untested"),
                     labels = c("Switch regime","Compete","Compete tested","Compete untested"))]
p <- ggplot(es, aes(rel, 100 * coef)) + facet_wrap(~panel, scales = "free_y") +
  geom_vline(xintercept = -.5, linetype = 2, colour = gray) +
  geom_hline(yintercept = 0, colour = gray) + geom_line(colour = blue) + geom_point(colour = blue) +
  geom_errorbar(aes(ymin = 100 * (coef - 1.96 * se), ymax = 100 * (coef + 1.96 * se)), width = .12, colour = blue) +
  scale_x_continuous(breaks = -2:1) + labs(x = "Half-years since the first combined day",
    y = "Difference from comparison (pp)", title = "USPA venues with a first combined day") + style
save_plot(p, "fig6_rules", 9, 5.5)
