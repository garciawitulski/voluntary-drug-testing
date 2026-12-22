# figures.R - figures of the paper and its supplement, drawn from the files that the Stata do-files write in
# output_stata/. Each figure is saved as a vector PDF (for the LaTeX version) and as a 600-dpi PNG
# (for the Word version) in output_stata/figures/, at its final printed width: 7.2 in for full-width figures and
# 3.5 in for one column.
# Usage: Rscript R/figures.R  (from the project folder, or with PLD_ROOT set to it)
# Conventions: event time 0 is the first meet in the new regime and meet -1, the last meet before the switch, is
# the reference. Effect l sits at event time l - 1 and placebo l at event time -1 - l. Intervals are estimate
# +/- 1.96 standard errors (clustered by lifter, or by sequence for sanctioned lifters).
# Figures drawn here: trajectories, event study, heterogeneity, openers, choices, cohorts, lifts, reverse switch,
# sensitivity and sanctioned lifters. R/fig_map.R draws the map. Event-study figures stop at meet +1.
# Design: one palette for every figure, safe under colour-vision deficiency and in greyscale
# (navy for the main series, crimson for the contrasting series, teal for a third series, greys for comparison
# series), panel letters set by patchwork, regular-weight panel titles, three text sizes (8, 7.5 and 7 pt), and
# the number of switchers behind each event-study estimate on the top axis. Marker shapes are those the captions
# name (filled and open circles, open squares, open diamonds, triangles).

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(readr); library(tidyr); library(patchwork); library(scales)
})

ROOT <- Sys.getenv("PLD_ROOT", unset = getwd())
OUT <- file.path(ROOT, "output_stata")
FIG <- file.path(ROOT, "output_stata", "figures")
dir.create(FIG, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------- palette and type
FONT <- "Source Sans 3"
INK <- "#1F1F1F"; AXIS <- "#3C3C3C"; GRID <- "#E8EAED"
NAVY <- "#1B3A5C"      # main series: switchers from tested to untested, main estimates, meet 0
NAVY_L <- "#9DB4CF"    # light companion of navy (second anchor in Figure A4)
CRIMSON <- "#B0263A"   # contrasting series: meet +1, the reverse switch, sanctioned lifters, untested
TEAL <- "#2A8C82"      # third series (never beside a grey of similar lightness)
GREY <- "#8C939D"      # comparison series
CHAR <- "#2E2E2E"      # aggregate drawn beside its components
POST <- "#EEF2F6"      # meets from the first meet in the new regime onward
LIFT_COL <- c(Squat = TEAL, `Bench press` = CRIMSON, Deadlift = NAVY)
SZ <- c(base = 8, leg = 7.5, tick = 7, tag = 9)
Z <- qnorm(0.975)

theme_paper <- function() {
  theme_minimal(base_size = SZ[["base"]], base_family = FONT) +
    theme(
      text = element_text(colour = INK),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = GRID, linewidth = 0.3),
      axis.line = element_line(colour = AXIS, linewidth = 0.35),
      axis.ticks = element_line(colour = AXIS, linewidth = 0.35),
      axis.ticks.length = unit(2.5, "pt"),
      axis.text = element_text(colour = INK, size = SZ[["tick"]]),
      axis.title = element_text(colour = INK, size = SZ[["base"]]),
      axis.title.x = element_text(margin = margin(t = 4)),
      axis.title.y = element_text(margin = margin(r = 4)),
      plot.title = element_text(size = SZ[["base"]], face = "plain", hjust = 0, margin = margin(b = 5)),
      plot.title.position = "plot",
      plot.tag = element_text(size = SZ[["tag"]], face = "bold", colour = INK),
      plot.tag.position = "topleft",
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = SZ[["leg"]], colour = INK, margin = margin(l = 2, r = 8)),
      legend.key.width = unit(14, "pt"), legend.key.height = unit(9, "pt"),
      legend.margin = margin(t = 0), legend.box.spacing = unit(3, "pt"),
      strip.text = element_text(size = SZ[["base"]], face = "plain", hjust = 0, colour = INK,
                                margin = margin(b = 3)),
      plot.margin = margin(4, 8, 4, 4)
    )
}

# panel letters for multi-panel figures
tagged <- function(p) p + plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(family = FONT, size = SZ[["tag"]], face = "bold", colour = INK))

save_fig <- function(p, name, w, h) {
  ggsave(file.path(FIG, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = cairo_pdf)
  ggsave(file.path(FIG, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = 600,
         device = ragg::agg_png, bg = "white")
  message("saved ", name)
}

read_out <- function(f) read_csv(file.path(OUT, f), show_col_types = FALSE)

# event-study points of one run, with the reference at -1
es_points <- function(tab, an, flip = FALSE) {
  d <- tab %>% filter(analysis == an, grepl("^(Effect|Placebo)_", block))
  if (nrow(d) == 0) stop("no rows for ", an)
  sg <- if (flip) -1 else 1
  d %>%
    mutate(l = as.integer(sub(".*_", "", block)),
           t = ifelse(grepl("^Effect", block), l - 1, -1 - l),
           est = sg * estimate, lo = est - Z * se, hi = est + Z * se, n = switchers) %>%
    select(t, est, lo, hi, n) %>%
    bind_rows(tibble(t = -1, est = 0, lo = NA, hi = NA, n = NA)) %>%
    arrange(t)
}

MINUS <- label_number(big.mark = ",", style_negative = "minus")
lab_minus <- function(x) sub("^-", "−", format(x, trim = TRUE))
lab_event <- function(x) ifelse(x > 0, paste0("+", x), sub("-", "−", x))

# axes of an event-study panel: shaded meets from the switch onward, zero line, reference line between -1 and 0,
# and, when counts are given, the number of switchers behind each estimate on the top axis
event_axes <- function(p, xmin = -4, xmax = 3, ylab = "Change in total from meet −1 (kg)", zero = TRUE,
                       yscale = TRUE, counts = NULL, count_title = "Switchers behind each estimate", ref_label = TRUE) {
  p$layers <- c(annotate("rect", xmin = -0.5, xmax = xmax + 0.5, ymin = -Inf, ymax = Inf, fill = POST,
                         colour = NA),
                if (zero) geom_hline(yintercept = 0, colour = AXIS, linewidth = 0.3),
                geom_vline(xintercept = -0.5, colour = GREY, linewidth = 0.3, linetype = "22"),
                p$layers)
  if (yscale) p <- p + scale_y_continuous(labels = MINUS, expand = expansion(mult = 0.04))
  sec <- waiver()
  if (!is.null(counts)) {
    lab_n <- function(x) {
      v <- counts$n[match(x, counts$t)]
      ifelse(x == -1 & ref_label, "ref.", ifelse(is.na(v), "", comma(v)))
    }
    sec <- sec_axis(~., breaks = xmin:xmax, labels = lab_n, name = count_title)
  }
  p + scale_x_continuous(breaks = xmin:xmax, labels = lab_event, limits = c(xmin - 0.5, xmax + 0.5),
                         expand = c(0, 0), sec.axis = sec) +
    labs(x = "Meets relative to the first meet in the new regime", y = ylab) +
    theme_paper() +
    theme(axis.text.x.top = element_text(size = SZ[["tick"]], colour = GREY, margin = margin(b = 2)),
          axis.title.x.top = element_text(size = SZ[["tick"]], colour = GREY, margin = margin(b = 2)),
          axis.ticks.x.top = element_blank(), axis.line.x.top = element_blank())
}

# point estimates with 95% intervals, dodged by series
es_marks <- function(size = 1.9) {
  list(geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.55, na.rm = TRUE),
       geom_point(size = size, stroke = 0.7, fill = "white"))
}

# ---------------------------------------------------------------- Figure 2. Raw trajectories
fig_trajectories <- function() {
  lv <- c("Switchers, tested to untested", "Always-tested lifters, same federation and career meet")
  d <- read_out("fig_trajectories.csv") %>%
    mutate(group = factor(recode(group, switchers = lv[1], comparison = lv[2]), levels = lv),
           se_c = ifelse(is.na(sd_change), NA, sd_change / sqrt(n)))
  cols <- setNames(c(NAVY, GREY), lv); shps <- setNames(c(16, 21), lv)
  cnt <- d %>% filter(group == lv[1]) %>% transmute(t = event_time, n = n)
  pa <- ggplot(d, aes(event_time, level, colour = group, shape = group)) +
    geom_line(linewidth = 0.55) + geom_point(size = 1.8, fill = "white", stroke = 0.7) +
    scale_colour_manual(values = cols) + scale_shape_manual(values = shps) +
    labs(title = "Mean total")
  pa <- event_axes(pa, -4, 4, "Total (kg)", zero = FALSE, yscale = FALSE, counts = cnt,
                   count_title = "Switchers observed", ref_label = FALSE) +
    scale_y_continuous(labels = label_number(big.mark = ","), expand = expansion(mult = 0.06))
  pb <- ggplot(d, aes(event_time, change, colour = group, shape = group)) +
    geom_linerange(aes(ymin = change - Z * se_c, ymax = change + Z * se_c), linewidth = 0.55, na.rm = TRUE,
                   show.legend = FALSE) +
    geom_line(linewidth = 0.55) + geom_point(size = 1.8, fill = "white", stroke = 0.7) +
    scale_colour_manual(values = cols) + scale_shape_manual(values = shps) +
    labs(title = "Change in total from meet −1")
  pb <- event_axes(pb, -4, 4, counts = cnt, count_title = "Switchers observed", ref_label = FALSE)
  p <- tagged((pa | pb) + plot_layout(guides = "collect")) & theme(legend.position = "bottom")
  save_fig(p, "fig2_trajectories", 7.2, 3.25)
}

# ---------------------------------------------------------------- Figure 3. Event study
fig_event_study <- function() {
  es <- read_out("event_study_dcdh.csv")
  rf <- read_out("referee_checks_dcdh.csv")
  sa <- read_out("event_study_sa.csv") %>% filter(period >= -4, period <= 1) %>%
    transmute(t = period, est = estimate, lo = estimate - Z * se, hi = estimate + Z * se) %>%
    bind_rows(tibble(t = -1, est = 0, lo = NA, hi = NA))
  w <- es_points(es, "main|T->U|raw") %>% filter(t <= 1)
  f2 <- es_points(rf, "split_F2plus") %>% filter(t <= 1)
  lv <- c("Main sample, all switchers", "Sun–Abraham, switch coded as permanent",
          "Switchers with two or more earlier tested meets")
  cols <- setNames(c(NAVY, GREY, TEAL), lv)
  shps <- setNames(c(16, 22, 23), lv)
  dodge <- 0.16
  lims <- range(c(w$lo, w$hi, sa$lo, sa$hi, f2$lo, f2$hi), na.rm = TRUE)
  mk <- function(d2, l2, ttl, cnt, ctitle) {
    d <- bind_rows(mutate(w, g = lv[1], x = t - dodge), mutate(d2, g = l2, x = t + dodge))
    d$g <- factor(d$g, levels = lv)
    p <- ggplot(d, aes(x, est, colour = g, shape = g)) + es_marks() +
      scale_colour_manual(values = cols, breaks = c(lv[1], l2)) +
      scale_shape_manual(values = shps, breaks = c(lv[1], l2)) +
      guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
      labs(title = ttl)
    event_axes(p, -4, 1, counts = cnt, count_title = ctitle) + coord_cartesian(ylim = lims)
  }
  pa <- mk(sa, lv[2], "Main estimates and an alternative estimator", w, "Switchers behind each main estimate")
  pb <- mk(f2, lv[3], "Effects and placebos from the same switchers", f2,
           "Switchers with two or more earlier tested meets")
  p <- tagged(pa | pb)
  save_fig(p, "fig3_event_study", 7.2, 3.7)
}

# ---------------------------------------------------------------- Figure A4. Sensitivity to violations of parallel trends
fig_sensitivity <- function() {
  h <- read_out("honestdid_results.csv")
  tg <- c(meet0 = "Meet 0", meet1 = "Meet +1", avg01 = "Average of meets 0 and +1")
  pre <- c("placebo at meet -2 only" = "Anchored on the placebo at meet −2",
           "three placebos" = "Anchored on the placebos at meets −4 to −2")
  smp <- c(main = "Main sample, all switchers", f2 = "Switchers with two or more earlier tested meets")
  ymax <- 30; ymin <- -20
  d0 <- h %>% filter(restriction %in% c("Original", "RM")) %>%
    mutate(M = ifelse(restriction == "Original", -0.45, M), target = factor(tg[target], levels = tg),
           anchor = factor(pre[pre_periods], levels = pre)) %>%
    mutate(clip_hi = ub > ymax, clip_lo = lb < ymin, ubc = pmin(ub, ymax), lbc = pmax(lb, ymin),
           x = M + ifelse(as.integer(anchor) == 1, -0.06, 0.06))
  one <- function(s) {
    d <- filter(d0, sample == s)
    ggplot(d, aes(x = x, ymin = lbc, ymax = ubc, colour = anchor)) +
      annotate("rect", xmin = -0.7, xmax = -0.2, ymin = -Inf, ymax = Inf, fill = POST, colour = NA) +
      geom_hline(yintercept = 0, colour = AXIS, linewidth = 0.3) +
      geom_linerange(linewidth = 1.1) +
      geom_point(data = filter(d, clip_hi), aes(x = x, y = ubc), shape = 17, size = 1.4, inherit.aes = FALSE,
                 colour = AXIS) +
      geom_point(data = filter(d, clip_lo), aes(x = x, y = lbc), shape = 25, size = 1.4, fill = AXIS,
                 inherit.aes = FALSE, colour = AXIS) +
      facet_wrap(~target, nrow = 1) +
      scale_colour_manual(values = c(NAVY, NAVY_L), drop = FALSE) +
      scale_x_continuous(breaks = c(-0.45, 0, 0.5, 1, 1.5, 2), labels = c("PT", "0", "0.5", "1", "1.5", "2"),
                         limits = c(-0.7, 2.2), expand = c(0, 0)) +
      scale_y_continuous(labels = MINUS) +
      coord_cartesian(ylim = c(ymin, ymax)) +
      labs(title = smp[s], x = expression(bar(M)~"(relative magnitude of the violation; PT = parallel trends)"),
           y = "Robust 95% interval (kg)") +
      theme_paper() + theme(panel.spacing.x = unit(10, "pt"))
  }
  p <- tagged((one("main") / one("f2")) + plot_layout(guides = "collect")) & theme(legend.position = "bottom")
  save_fig(p, "figS4_honestdid", 7.2, 5.4)
}

# ---------------------------------------------------------------- Figure A2. Individual lifts
fig_lifts <- function() {
  ex <- read_out("extensions_dcdh.csv")
  lifts <- c(out_Best3SquatKg = "Squat", out_Best3BenchKg = "Bench press", out_Best3DeadliftKg = "Deadlift")
  d <- ex %>% filter(analysis %in% names(lifts), block %in% c("Effect_1", "Effect_2")) %>%
    mutate(lift = factor(lifts[analysis], levels = lifts), t = as.integer(sub("Effect_", "", block)) - 1,
           lo = estimate - Z * se, hi = estimate + Z * se,
           pct = 100 * estimate / pre_mean, plo = 100 * lo / pre_mean, phi = 100 * hi / pre_mean)
  shp <- c(Squat = 16, `Bench press` = 15, Deadlift = 17)
  pd <- position_dodge(width = 0.45)
  base <- function(y, ylo, yhi, ttl, ylab) {
    ggplot(d, aes(t, {{ y }}, colour = lift, shape = lift)) +
      geom_hline(yintercept = 0, colour = AXIS, linewidth = 0.3) +
      geom_linerange(aes(ymin = {{ ylo }}, ymax = {{ yhi }}), linewidth = 0.55, position = pd) +
      geom_point(size = 1.9, position = pd) +
      scale_colour_manual(values = LIFT_COL) + scale_shape_manual(values = shp) +
      scale_x_continuous(breaks = 0:1, labels = c("0, first untested meet", "+1, next observed meet"),
                         limits = c(-0.5, 1.5), expand = c(0, 0)) +
      scale_y_continuous(labels = MINUS, expand = expansion(mult = 0.06)) +
      labs(title = ttl, x = "Meets relative to the switch", y = ylab) + theme_paper()
  }
  pa <- base(estimate, lo, hi, "In kilograms", "Effect (kg)")
  pb <- base(pct, plo, phi, "In percent of the pre-switch mean", "Effect (% of pre-switch mean)")
  p <- tagged((pa | pb) + plot_layout(guides = "collect")) & theme(legend.position = "bottom")
  save_fig(p, "figS2_lifts", 7.2, 3.0)
}

# ---------------------------------------------------------------- Figure 5. Opening attempts
fig_attempts <- function() {
  at <- read_out("attempts_dcdh.csv")
  dodge <- 0.17
  lva <- c("Sum of opening attempts", "Total minus opening attempts")
  a1 <- es_points(at, "opener_total") %>% mutate(g = lva[1], x = t - dodge)
  a2 <- es_points(at, "success_gap") %>% mutate(g = lva[2], x = t + dodge)
  da <- bind_rows(a1, a2) %>% filter(t >= -2, t <= 1)
  da$g <- factor(da$g, levels = lva)
  cnt <- a1 %>% select(t, n)
  ops <- c(opener_squat = "Squat opener", opener_bench = "Bench press opener", opener_deadlift = "Deadlift opener")
  db <- bind_rows(lapply(seq_along(ops), function(i) {
    es_points(at, names(ops)[i]) %>% mutate(g = ops[i], x = t + (i - 2) * 0.2)
  })) %>% filter(t >= -2, t <= 1)
  db$g <- factor(db$g, levels = ops)
  lims <- range(c(da$lo, da$hi, db$lo, db$hi), na.rm = TRUE)
  pa <- ggplot(da, aes(x, est, colour = g, shape = g)) + es_marks() +
    scale_colour_manual(values = setNames(c(CHAR, GREY), lva)) +
    scale_shape_manual(values = setNames(c(16, 22), lva)) +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
    labs(title = "Openers and the weight added during the meet")
  pa <- event_axes(pa, -2, 1, ylab = "Change from meet −1 (kg)", counts = cnt) + coord_cartesian(ylim = lims)
  pb <- ggplot(db, aes(x, est, colour = g, shape = g)) + es_marks() +
    scale_colour_manual(values = setNames(unname(LIFT_COL), ops)) +
    scale_shape_manual(values = setNames(c(16, 15, 17), ops)) +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
    labs(title = "Each opening attempt")
  pb <- event_axes(pb, -2, 1, ylab = "Change from meet −1 (kg)", counts = cnt) + coord_cartesian(ylim = lims)
  p <- tagged(pa | pb)
  save_fig(p, "fig5_openers", 7.2, 3.55)
}

# ---------------------------------------------------------------- Figure 4. Heterogeneity
fig_heterogeneity <- function() {
  ex <- read_out("extensions_dcdh.csv")
  es <- read_out("event_study_dcdh.csv")
  grp <- tribble(~analysis, ~lab, ~panel,
                 "het_sex_M", "Men", "Sex", "het_sex_F", "Women", "Sex",
                 "het_age_<24", "Under 24", "Age at entry", "het_age_24-39", "24 to 39", "Age at entry",
                 "het_age_40+", "40 and over", "Age at entry",
                 "het_dots_low", "Lowest tercile", "Dots at entry,\nwithin sex",
                 "het_dots_mid", "Middle tercile", "Dots at entry,\nwithin sex",
                 "het_dots_high", "Highest tercile", "Dots at entry,\nwithin sex")
  lvm <- c("First meet after the switch (0)", "Next observed meet (+1)")
  d <- ex %>% filter(block %in% c("Effect_1", "Effect_2")) %>% inner_join(grp, by = "analysis") %>%
    mutate(meet = factor(ifelse(block == "Effect_1", lvm[1], lvm[2]), levels = lvm),
           lo = estimate - Z * se, hi = estimate + Z * se,
           lab_n = paste0(lab, " (", comma(switchers_sample), ")"))
  d$panel <- factor(d$panel, levels = unique(grp$panel))
  d$lab_n <- factor(d$lab_n, levels = rev(unique(d$lab_n[match(grp$analysis, d$analysis)])))
  ov <- es %>% filter(analysis == "main|T->U|raw", block %in% c("Effect_1", "Effect_2")) %>%
    mutate(meet = factor(ifelse(block == "Effect_1", lvm[1], lvm[2]), levels = lvm))
  pd <- position_dodge(width = 0.6)
  p <- ggplot(d, aes(estimate, lab_n, colour = meet, shape = meet)) +
    geom_vline(xintercept = 0, colour = AXIS, linewidth = 0.3) +
    geom_vline(data = ov, aes(xintercept = estimate, colour = meet), linetype = "22", linewidth = 0.4,
               show.legend = FALSE) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.55, position = pd) +
    geom_point(size = 1.9, fill = "white", stroke = 0.7, position = pd) +
    facet_grid(panel ~ ., scales = "free_y", space = "free_y", switch = "y") +
    scale_colour_manual(values = setNames(c(NAVY, CRIMSON), lvm)) +
    scale_shape_manual(values = setNames(c(16, 21), lvm)) +
    scale_x_continuous(labels = MINUS, breaks = seq(-5, 15, 5), expand = expansion(mult = 0.03)) +
    labs(x = "Effect on the total (kg)", y = NULL) +
    theme_paper() +
    theme(strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, hjust = 1, vjust = 0.5, face = "bold", size = SZ[["base"]],
                                           margin = margin(r = 6)),
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(colour = GRID, linewidth = 0.3),
          panel.border = element_rect(colour = GRID, fill = NA, linewidth = 0.3),
          axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          axis.text.y = element_text(size = SZ[["leg"]]),
          panel.spacing.y = unit(5, "pt"))
  save_fig(p, "fig4_heterogeneity", 7.2, 3.7)
}

# ---------------------------------------------------------------- Figure 6. Choices after the first untested meet
# Panel a: return to tested competition among switchers observed again, by quintile of the realized gain, with the
# next meet observed before the end of the data and within 12 months. Panel b: the three destinations of all
# switchers (next meet tested, untested, or not observed before the end of the data). Quintiles are formed among the
# switchers of the main sample (sample "cut" of 19c_destinations.do, built by pld_main).
fig_sorting <- function() {
  b <- read_out("revision_dest_bins.csv") %>% filter(sample == "cut")
  labs_q <- b %>% filter(window == "open") %>% arrange(q) %>%
    mutate(lab = paste0("Q", q, "\n", lab_minus(round(g_mean, 1)), " kg")) %>% pull(lab)
  lvw <- c("Next meet before the end of the data", "Next meet within 12 months")
  a <- b %>%
    mutate(se = sqrt(return_rate * (1 - return_rate) / n_again),
           lo = return_rate - Z * se, hi = return_rate + Z * se,
           win = factor(window, levels = c("open", "12m"), labels = lvw))
  pd <- position_dodge(width = 0.45)
  pa <- ggplot(a, aes(factor(q), 100 * return_rate, colour = win, shape = win)) +
    geom_linerange(aes(ymin = 100 * lo, ymax = 100 * hi), linewidth = 0.55, position = pd) +
    geom_point(size = 1.9, position = pd) +
    scale_colour_manual(values = setNames(c(NAVY, TEAL), lvw)) +
    scale_shape_manual(values = setNames(c(16, 17), lvw)) +
    scale_x_discrete(labels = labs_q) +
    scale_y_continuous(breaks = seq(20, 90, 10), labels = function(x) paste0(x, "%")) +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
    labs(title = "Return to testing, among switchers seen again",
         x = "Quintile of realized gain at the first untested meet (mean)",
         y = "Next meet tested") +
    theme_paper()
  lvd <- c("Next meet tested", "Next meet untested", "Not observed again")
  d <- b %>% filter(window == "open") %>%
    select(q, share_t, share_u, share_none) %>%
    pivot_longer(-q, names_to = "dest", values_to = "share") %>%
    mutate(dest = factor(dest, levels = c("share_none", "share_u", "share_t"), labels = rev(lvd)),
           txt = ifelse(dest == "Not observed again", INK, "white"))
  pb <- ggplot(d, aes(factor(q), 100 * share, fill = dest)) +
    geom_col(width = 0.66, colour = "white", linewidth = 0.3) +
    geom_text(aes(label = round(100 * share), colour = txt), position = position_stack(vjust = 0.5),
              size = SZ[["tick"]] / .pt, family = FONT) +
    scale_colour_identity() +
    scale_fill_manual(values = setNames(c(NAVY, CRIMSON, "#D9DDE3"), lvd), breaks = lvd) +
    scale_x_discrete(labels = labs_q) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.02)), labels = function(x) paste0(x, "%")) +
    guides(fill = guide_legend(ncol = 1)) +
    labs(title = "Destination of all switchers",
         x = "Quintile of realized gain at the first untested meet (mean)", y = "Switchers") +
    theme_paper() + theme(panel.grid.major.y = element_blank())
  p <- tagged(pa | pb)
  save_fig(p, "fig6_choices", 7.2, 3.5)
}

# ---------------------------------------------------------------- Figure A5. Sanctioned lifters
fig_sanctioned <- function() {
  path <- read_out("sanctioned_path.csv") %>% filter(!is.na(rel), rel >= -3, rel <= 0) %>%
    mutate(se = sd / sqrt(n), lo = chg - Z * se, hi = chg + Z * se)
  pa <- ggplot(path, aes(rel, chg)) +
    annotate("rect", xmin = -0.5, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = POST, colour = NA) +
    geom_hline(yintercept = 0, colour = AXIS, linewidth = 0.3) +
    geom_vline(xintercept = -0.5, colour = GREY, linewidth = 0.3, linetype = "22") +
    geom_line(colour = CRIMSON, linewidth = 0.55) +
    geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.55, colour = CRIMSON, na.rm = TRUE) +
    geom_point(colour = CRIMSON, size = 1.9) +
    scale_x_continuous(breaks = -3:0, labels = c("−3", "−2", "−1", "Sanctioned\nmeet"),
                       limits = c(-3.5, 0.5), expand = c(0, 0)) +
    scale_y_continuous(labels = MINUS, expand = expansion(mult = 0.05)) +
    labs(title = "Sanctioned lifters, raw change",
         x = "Tested meets relative to the sanction", y = "Change in total from meet −1 (kg)") +
    theme_paper()
  sa <- read_out("sanctioned_dcdh.csv") %>% filter(block == "Effect_1", grepl("log", analysis))
  ex <- read_out("extensions_dcdh.csv") %>% filter(analysis == "out_log_total", block %in% c("Effect_1", "Effect_2"))
  labs_s <- c(all_log_s = "Sanctioned: all equipment, strength strata", raw_log_s = "Sanctioned: Raw, strength strata",
              all_log = "Sanctioned: all equipment", raw_log = "Sanctioned: Raw")
  lvg <- c("Sanctioned lifters, sanctioned meet", "Switchers, main sample")
  d <- bind_rows(
    sa %>% transmute(lab = labs_s[analysis], est = 100 * estimate, se = 100 * se, g = lvg[1]),
    ex %>% transmute(lab = ifelse(block == "Effect_1", "Switchers: first untested meet", "Switchers: next observed meet"),
                     est = 100 * estimate, se = 100 * se, g = lvg[2])) %>%
    mutate(lo = est - Z * se, hi = est + Z * se)
  d$lab <- factor(d$lab, levels = rev(c(labs_s, "Switchers: first untested meet", "Switchers: next observed meet")))
  pb <- ggplot(d, aes(est, lab, colour = g)) +
    geom_vline(xintercept = 0, colour = AXIS, linewidth = 0.3) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.6) +
    geom_point(size = 1.9) +
    scale_colour_manual(values = setNames(c(CRIMSON, NAVY), lvg)) + scale_x_continuous(labels = MINUS) +
    labs(title = "Event-study estimates in percent", x = "Effect on the total (%, 100 × log points)", y = NULL) +
    theme_paper() + theme(panel.grid.major.y = element_blank(),
                          panel.grid.major.x = element_line(colour = GRID, linewidth = 0.3),
                          axis.text.y = element_text(size = SZ[["leg"]], colour = INK),
                          legend.position = "none")
  p <- tagged(pa + pb + plot_layout(widths = c(1, 1.45)))
  save_fig(p, "figS5_sanctioned", 7.2, 3.1)
}

# ---------------------------------------------------------------- Supplementary figures
fig_cohorts <- function() {
  lvd <- c("Tested to untested", "Untested to tested")
  co <- read_out("switch_cohorts_by_year.csv") %>% filter(sample == "raw", year >= 2008, year <= 2025) %>%
    mutate(direction = factor(recode(direction, "T->U" = lvd[1], "U->T" = lvd[2]), levels = lvd))
  p <- ggplot(co, aes(year, switchers, colour = direction, shape = direction)) +
    geom_line(linewidth = 0.55) + geom_point(size = 1.6, fill = "white", stroke = 0.7) +
    scale_colour_manual(values = setNames(c(NAVY, CRIMSON), lvd)) +
    scale_shape_manual(values = setNames(c(16, 21), lvd)) +
    scale_x_continuous(breaks = seq(2008, 2024, 4)) +
    scale_y_continuous(labels = label_number(big.mark = ","), limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
    labs(x = "Year of first switch", y = "Lifters") + theme_paper()
  save_fig(p, "figS1_cohorts", 3.5, 2.8)
}

fig_reverse <- function() {
  es <- read_out("event_study_dcdh.csv"); ex <- read_out("extensions_dcdh.csv")
  lv <- c("Main sample", "With lifter-specific linear trends")
  a <- es_points(es, "main|U->T|raw", flip = TRUE) %>% mutate(g = lv[1], x = t - 0.15)
  b <- es_points(ex, "trend_UT", flip = TRUE) %>% mutate(g = lv[2], x = t + 0.15)
  d <- bind_rows(a, b) %>% mutate(g = factor(g, levels = lv))
  p <- ggplot(d, aes(x, est, colour = g, shape = g)) + es_marks(size = 1.7) +
    scale_colour_manual(values = setNames(c(CRIMSON, GREY), lv)) +
    scale_shape_manual(values = setNames(c(16, 22), lv))
  p <- event_axes(p, counts = select(a, t, n), count_title = "Switchers behind each main estimate") +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1))
  save_fig(p, "figS3_reverse_switch", 3.5, 3.3)
}

for (f in list(fig_trajectories, fig_event_study, fig_attempts, fig_sorting, fig_cohorts, fig_reverse,
               fig_sensitivity, fig_lifts, fig_heterogeneity, fig_sanctioned)) {
  tryCatch(f(), error = function(e) message("FAILED: ", conditionMessage(e)))
}
