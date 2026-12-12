d <- loadobj("decisions")
nf <- d[forced_fed == 0]
s0 <- d[main_event == 1]
s <- drop1s(s0, "event_id")
samples <- list("same-event options" = s0, "other decisions" = nf[same_event == 0], "all decisions" = nf)
stay <- many(lapply(names(samples), function(lab) {
  x <- samples[[lab]]
  many(lapply(c(1, 0, NA), function(v) {
    a <- x[is.na(v) | prev_tested == v]
    m <- mean(a$stay)
    g <- a[, .(u = sum(stay - m)), by = Name]
    data.table(
      sample = lab, previous = if (is.na(v)) "any" else if (v) "tested" else "untested",
      stay_rate = 100 * m, se = 100 * sqrt(sum(g$u^2)) / nrow(a), n = nrow(a), lifters = nrow(g)
    )
  }))
}))
emit("p1_stay_rates", stay)
emit("p1_stay_rates_year", s0[, .(n = .N, stay_rate = pct(stay)), keyby = .(year, prev_tested)])
emit("p1_opportunity_series", nf[, .(decisions = .N, pct_same_event = pct(same_event), pct_tested = pct(tested), stay_rate = pct(stay)), keyby = year])
fes <- list(NULL, NULL, "venue", c("venue", "year"), "event_id")
lad <- many(lapply(seq_along(fes), function(i) {
  a <- model(s, if (i == 1) "prev_tested" else main, fes[[i]])
  z <- est(a)
  z[, ":="(column = sprintf("(%d)", i), fe = c("none", "none", "venue", "venue + year", "event")[i],
    controls = as.integer(i > 1), lifters = nu(s$Name), events = nu(s$event_id), r2 = as.numeric(r2(a, "r2")),
    r2_within = if (i > 2) as.numeric(r2(a, "wr2")) else NA_real_)]
  z
}))
emit("p1_ladder", lad)
print(lad)
rob <- function(x, label, vars = "event_id", cl = "Name", explore = FALSE) {
  x <- drop1s(x, vars)
  z <- est(model(x, fe = vars, cl = cl))
  z[, ":="(check = label, kind = if (explore) "exploratory" else "pre-specified",
    fe = if (vars[1] == "ev2") "event_id" else paste(vars, collapse = " + "), cluster = cl,
    lifters = nu(x$Name), groups = nu(x[[vars[1]]]), stay_tested = pct(x[prev_tested == 1, stay]),
    stay_untested = pct(x[prev_tested == 0, stay]))]
  z
}
emit("p1_robustness", many(list(
  rob(s0, "main specification (column 5)"),
  rob(nf[city_date_fed == 1], "same city, date and federation", "cell_id"),
  rob(nf[same_meet == 1], "single records with both regimes", "meet_id"),
  rob(nf[same_event_age == 1], "both regimes for the same sex and age band"),
  rob(d[same_event == 1], "including federations with forced assignment"),
  rob(s0, "errors clustered by event", cl = "event_id"),
  rob(s0, "event and person fixed effects (biased towards zero)", c("event_id", "Name")),
  rob(s0[Federation == "USPA"], "USPA only", explore = TRUE),
  rob(s0[Federation != "USPA"], "federations other than USPA", explore = TRUE),
  rob(s0[ev_type == "pair of single-regime records"], "Tested/Open pairs only", explore = TRUE)
)))
# Conditional four-meet sequence test. Preserve boundary estimates including infinity.
u <- d[pos <= 3, .(y1 = 1 - prev_tested[1], y2 = 1 - tested[1], y3 = 1 - tested[2], y4 = 1 - tested[3], all_both = all(main_event == 1)), by = Name]
u <- u[y2 + y3 == 1 & y1 != y4]
u[, persist := (y1 == y2 & y3 == y4)]
seq4 <- function(x, lab) {
  z <- x[, .(n = .N, ph = mean(persist)), by = y1][order(-y1)]
  z[, ":="(ambito = lab, grupo = ifelse(y1 == 1, "starts untested", "starts tested"),
    pct_persistent = 100 * ph, log_odds = qlogis(ph), se = sqrt(1 / (n * ph * (1 - ph))))]
  g <- mean(z$log_odds)
  se0 <- sqrt(sum(z$se^2)) / 2
  r <- data.table(
    ambito = lab, grupo = c("state dependence (gamma)", "common drift (delta)"), n = nrow(x),
    log_odds = c(g, diff(z$log_odds) / 2), se = se0, odds_ratio = c(exp(g), NA), ci_low = c(exp(g - 1.96 * se0), NA),
    ci_high = c(exp(g + 1.96 * se0), NA), p = c(2 * pnorm(-abs(g / se0)), NA)
  )
  many(list(z[, .(ambito, grupo, n, pct_persistent, log_odds, se)], r))
}
emit("p1_seq4", many(list(seq4(u, "within federation, all sequences (original)"), seq4(u[all_both == TRUE], "meets 2 to 4 at same-event options"))))
# Exploratory shift-share, unadjusted gaps and unidentified locations.
nf[, vtype := fcoalesce(same_event, -1L)]
cells <- nf[, .(n = .N, stay = pct(stay)), keyby = .(year, vtype, prev_tested)]
cells[, w := n / sum(n), by = year]
emit("p1_stay_cells", cells)
emit("p1_stay_shiftshare", many(lapply(2022:2023, function(t0) {
  a <- merge(cells[year == t0], cells[year == 2026], by = c("vtype", "prev_tested"), all = TRUE)
  a[is.na(a)] <- 0
  with(a, {
    s0 <- sum(w.x * stay.x)
    s1 <- sum(w.y * stay.y)
    comp <- sum((w.y - w.x) * (stay.x + stay.y) / 2)
    within0 <- sum((stay.y - stay.x) * (w.x + w.y) / 2)
    data.table(
      period = paste(t0, 2026, sep = "-"), component = c("stay_start", "stay_end", "change", "composition", "within", "composition_share_pct"),
      value = c(s0, s1, s1 - s0, comp, within0, 100 * comp / (s1 - s0))
    )
  })
})))
emit("p1_stay_gap_raw", stay[sample != "all decisions" & previous != "any", .(raw_gap = sum(stay_rate) - 100), by = sample])
emit("p1_switch_direction", many(lapply(names(samples)[1:2], function(lab) {
  x <- samples[[lab]]
  x[, .(sample = lab, switches = sum(stay == 0), into_tested = sum(stay == 0 & prev_tested == 0), pct_into_tested = pct(prev_tested[stay == 0] == 0), pct_prev_tested = pct(prev_tested))]
})))
no <- nf[is.na(event_id)]
emit("p1_noloc_counts", data.table(n_nf = nrow(nf), n_noloc = nrow(no), pct_noloc = 100 * nrow(no) / nrow(nf), n_noloc_both = sum(no$same_meet)))
ex <- no[same_meet == 1]
ex[, ev2 := paste0("m", meet_id)]
s0[, ev2 := paste0("e", event_id)]
emit("p1_robust_noloc", rob(many(list(s0, ex)), "main definition plus single records without a recorded location", "ev2", explore = TRUE))
