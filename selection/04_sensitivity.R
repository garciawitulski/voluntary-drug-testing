# 04_sensitivity.R - sensitivity analyses of the selection results (Appendix Tables C.4, C.19 to C.22 and C.24).
#
# (a) Federations in which the regime can follow status divisions (IPA, MM, NAP, RPS, WPAU, WPC-RUS, WPF-RUS and XPS).
#     The main results are estimated again without their lifter-meets: the static comparison of Table 2, column 4, the
#     main event study, its subgroups by sex and by strength at entry, the within-event contrast of Table 5, column 4,
#     and the event study by type of switch event of Table 6. The main event study is also estimated without RPS alone.
# (b) Stricter definition of an event with both regimes: one meet record, or records of the same federation, date and
#     venue whose names coincide once the words that name a regime are removed, with both regimes recorded for the
#     lifter's sex. Table 5 and Table 6 with this definition.
# (c) Switches at events with both regimes against switches elsewhere among comparable switchers: balance on the days
#     since the previous meet, experience and the total at the previous meet; the propensity to switch at an event with
#     both regimes; the event study with the other switchers reweighted to the composition of the switchers at events
#     with both regimes, and within strata of each characteristic; and pooled first differences that compare switchers
#     with stayers who share these characteristics.
# (d) Share of the rise at the first untested meet that is reflected in the openers, in the subsample with the three
#     openers recorded. The estimator is linear in the outcome, so the variance of a linear combination of outcomes is
#     the variance of the estimate on the combined outcome; the estimates on the openers, on the total and on their sum
#     and difference give the covariance, the delta-method interval and the Fieller interval.
#
# Output in selection/work/: sens_exclusion.csv, sens_counts.csv, sens_rps.csv (a); sens_strict_events.csv (b);
# sens_balance.csv, sens_overlap.csv, sens_support.csv, sens_pooled_fd.csv (c); sens_openers.csv (d).
# Usage, from the repository folder: Rscript selection/04_sensitivity.R, or with the parts to run, for example
# Rscript selection/04_sensitivity.R a b. Each event study needs about 6 GB of memory and several minutes.
source(file.path("selection", "panel.R"))
parts <- commandArgs(TRUE)
if (!length(parts)) parts <- c("a", "b", "c", "d")
s <- prepare()
p <- s$p
pan <- s$pan
m <- s$m
mp <- s$mp
forced <- s$status[status_assignment == 1L, sort(Federation)]
note("federations that can assign the regime by status: ", paste(forced, collapse = ", "))
many <- function(l) rbindlist(l, use.names = TRUE, fill = TRUE)

# Strength tercile at entry within sex, from the Dots points of the lifter's first meet in the main sample.
first <- m[order(gid, k), .(Sex = Sex[1L], Dots = Dots[!is.na(Dots)][1L]), by = gid]
first[!is.na(Dots) & Sex %in% c("M", "F"), dots_t3 := {
  r <- frank(Dots, ties.method = "first")
  1L + (r > 1 + (.N - 1) / 3) + (r > 1 + 2 * (.N - 1) / 3)
}, by = Sex]
m[first, on = "gid", dots_t3 := i.dots_t3]

# Quantile groups 0 to q - 1 from ranks, with ties in the order of the rows.
qbin <- function(x, q) {
  r <- frank(x, ties.method = "first", na.last = "keep") / sum(!is.na(x))
  pmin(pmax(ceiling(r * q) - 1, 0), q - 1)
}
# Main sample without the switchers into untested competition who are not in keep (a vector of lifters).
keep_switchers <- function(m, keep) add_ids(m[!(switch_dir == "T->U" & !(Name %in% keep))])
blocks <- function(x, variant) cbind(variant = variant, x)
contrast_row <- function(x, y, panel, variant, columns = 4L, ...) {
  z <- ladder(x, y, ...)[col %in% columns]
  z[, .(analysis = paste("within-event contrast, panel", panel), variant, block = paste("column", col), estimate = b, se, n, switchers = n_sw,
    n_sw, n_st, n_ev, n_fed)]
}

# ---------------------------------------------------------------------------------------------- (a) exclusion
if ("a" %in% parts) {
  note("(a) without the federations that can assign the regime by status")
  out <- list()
  s2 <- p[!is.na(age_class) & !is.na(TotalKg) & !is.na(Sex)]
  for (v in c("all", "excluded")) {
    x <- if (v == "all") s2 else s2[!Federation %in% forced]
    a <- feols(TotalKg ~ untested + factor(age_class) + factor(exp_bin) + factor(gap_bin) + factor(Sex) | Name + year, data = x,
      vcov = ~Name, fixef.rm = "none")
    out[[length(out) + 1L]] <- data.table(analysis = "static comparison", variant = v, block = "untested", estimate = coef(a)[["untested"]],
      se = se(a)[["untested"]], n = nobs(a))
  }
  mx <- add_ids(m[!Federation %in% forced])
  counts <- data.table(item = c("main_rows", "main_lifters", "main_federations", "main_TU_switchers"),
    all = c(nrow(m), nu(m$gid), nu(m$Federation), nu(m[switch_dir == "T->U", gid])),
    excluded = c(nrow(mx), nu(mx$gid), nu(mx$Federation), nu(mx[switch_dir == "T->U", gid])))
  counts <- rbind(counts, data.table(item = paste("federations excluded in the main sample:", paste(intersect(forced, unique(m$Federation)), collapse = ", ")),
    all = length(intersect(forced, unique(m$Federation))), excluded = 0L))
  emit("sens_counts", counts)
  for (v in c("all", "excluded")) {
    x <- if (v == "all") m else mx
    out[[length(out) + 1L]] <- blocks(event_study(x, label = "main sample"), v)
    for (g in list(c("men", "Sex", "M"), c("women", "Sex", "F"), c("Dots points at entry, lowest third", "dots_t3", "1"),
      c("Dots points at entry, middle third", "dots_t3", "2"), c("Dots points at entry, highest third", "dots_t3", "3"))) {
      out[[length(out) + 1L]] <- blocks(event_study(x[as.character(get(g[2])) %in% g[3]], label = g[1]), v)
    }
    by_event <- by_switch_event(x)
    out[[length(out) + 1L]] <- blocks(event_study(by_event$both, effects = 2L, placebo = 1L, label = "switch at an event with both regimes"), v)
    out[[length(out) + 1L]] <- blocks(event_study(by_event$other, effects = 2L, placebo = 1L, label = "switch elsewhere"), v)
    pv <- if (v == "all") pan else pan[!Federation %in% forced]
    mv <- if (v == "all") mp else mp[!Federation %in% forced]
    a <- contrast_sample(pv)
    out <- c(out, list(contrast_row(a, "dtot", "A", v), contrast_row(a, "dtot365", "B", v), contrast_row(a, "dtot_pre", "C", v),
      contrast_row(contrast_sample(mv, same_fed = FALSE), "dtot", "D", v)))
    emit("sens_exclusion", many(out))
  }
  # without RPS alone, whose entry forms send lifters with professional totals to the untested division
  x <- add_ids(m[Federation != "RPS"])
  rps <- cbind(variant = "without RPS", event_study(x, label = "main sample"), switchers_TU = nu(x[switch_dir == "T->U", gid]))
  emit("sens_rps", rps)
}

# ---------------------------------------------------------------------------------------------- (b) stricter events
if ("b" %in% parts) {
  note("(b) stricter definition of events with both regimes")
  by_event <- by_switch_event(m, "strict_both_sex")
  out <- list(event_study(by_event$both, effects = 2L, placebo = 1L, label = "switch at an event with both regimes"),
    event_study(by_event$other, effects = 2L, placebo = 1L, label = "switch elsewhere"))
  a <- contrast_sample(pan, both = "strict_both_sex", event = "strict_event_id")
  dd <- contrast_sample(mp, both = "strict_both_sex", event = "strict_event_id", same_fed = FALSE)
  arg <- list(columns = c(1L, 4L), event = "strict_event_id", place = "strict_event_id")
  out <- c(out, list(do.call(contrast_row, c(list(a, "dtot", "A", "strict"), arg)), do.call(contrast_row, c(list(a, "dtot365", "B", "strict"), arg)),
    do.call(contrast_row, c(list(a, "dtot_pre", "C", "strict"), arg)), do.call(contrast_row, c(list(dd, "dtot", "D", "strict"), arg))))
  out <- many(out)
  out[, variant := "strict"]
  sw0 <- m[switch_dir == "T->U" & event_time == 0L]
  out[, `:=`(switchers_paper = sum(sw0$both_event), switchers_strict = sum(sw0$strict_both_sex),
    switchers_both_definitions = sum(sw0$both_event == 1L & sw0$strict_both_sex == 1L))]
  emit("sens_strict_events", out)
}

# ---------------------------------------------------------------------------------------------- (c) comparable switchers
if ("c" %in% parts) {
  note("(c) comparable switchers")
  sw <- mp[switch_dir == "T->U" & event_time == 0L]
  sw[, `:=`(gap_d = as.integer(Date - date_prev), both = both_event, women = as.integer(Sex == "F"), exp = k, year = year(Date))]
  sw[, gapcat := cut(gap_d, c(-1, 59, 119, 179, 269, 364, 729, 1e9), labels = FALSE) - 1L]
  sw[, expcat := cut(exp, c(0, 1, 2, 4, 9, 1e9), labels = FALSE) - 1L]
  sw[, tq := qbin(tot_prev, 5), by = Sex]
  bal <- many(lapply(list(c("gap_d", "Days since the previous meet"), c("exp", "Earlier meets in the panel"), c("tot_prev", "Total at the previous meet (kg)"),
    c("women", "Women"), c("year", "Year of the switch")), function(v) {
    a <- sw[both == 1L][[v[1]]]
    b <- sw[both == 0L][[v[1]]]
    data.table(variable = v[2], mean_combined = mean(a), mean_other = mean(b), sd_combined = sd(a), sd_other = sd(b),
      std_diff = (mean(a) - mean(b)) / sqrt((var(a) + var(b)) / 2), n_combined = sum(!is.na(a)), n_other = sum(!is.na(b)))
  }))
  emit("sens_balance", bal)
  lg <- glm(both ~ factor(gapcat) + factor(expcat) + factor(tq) + women, family = binomial, data = sw, control = glm.control(epsilon = 1e-14, maxit = 100))
  sw[, ps := predict(lg, type = "response")]
  lo <- max(min(sw[both == 1L, ps]), min(sw[both == 0L, ps]))
  hi <- min(max(sw[both == 1L, ps]), max(sw[both == 0L, ps]))
  sw[, `:=`(in_overlap = ps >= lo & ps <= hi, in_trim = ps >= 0.1 & ps <= 0.9)]
  ov <- sw[, c(list(n = .N), setNames(as.list(quantile(ps, c(0, .05, .25, .5, .75, .95, 1), names = FALSE)),
    c("ps_min", "ps_p5", "ps_p25", "ps_p50", "ps_p75", "ps_p95", "ps_max")),
    list(share_in_overlap = mean(in_overlap), share_in_trim = mean(in_trim), n_in_trim = sum(in_trim))), keyby = .(group = fifelse(both == 1L, "combined", "other"))]
  ov[, `:=`(pseudo_r2 = 1 - as.numeric(logLik(lg)) / as.numeric(logLik(update(lg, . ~ 1))), overlap_lo = lo, overlap_hi = hi)]
  emit("sens_overlap", ov)
  print(ov)

  at_both <- sw[both == 1L, Name]
  other <- sw[both == 0L, Name]
  out <- list(event_study(keep_switchers(m, at_both), effects = 2L, placebo = 1L, label = "combined, all"),
    event_study(keep_switchers(m, other), effects = 2L, placebo = 1L, label = "other, all"))
  # other switchers reweighted to the composition of the switchers at events with both regimes: odds of the propensity
  # score, normalized to a mean of one among the other switchers
  w <- sw[both == 0L, .(Name, wt = ps / (1 - ps))]
  w[, wt := wt / mean(wt)]
  x <- keep_switchers(m, other)
  x[, wt := 1]
  x[w, on = "Name", wt := i.wt]
  out[[3]] <- event_study(x, effects = 2L, placebo = 1L, weight = "wt", label = "other, reweighted")
  emit("sens_support", many(out))
  # strata of each characteristic
  sw[, gap_s := fifelse(gap_d < 365L, "under 365 days", "365 days or more")]
  sw[, exp_s := fcase(exp <= 1L, "1 earlier meet", exp <= 3L, "2-3 earlier meets", default = "4+ earlier meets")]
  sw[, tot_s := c("prior total, lowest third", "prior total, middle third", "prior total, highest third")[qbin(tot_prev, 3) + 1L], by = Sex]
  for (dim in c("gap_s", "exp_s", "tot_s")) {
    for (level in sort(unique(sw[[dim]]))) {
      for (type in c("combined", "other")) {
        keep <- sw[get(dim) == level & both == as.integer(type == "combined"), Name]
        x <- keep_switchers(m, keep)
        z <- tryCatch(event_study(x, effects = 1L, placebo = 1L, label = paste0(type, ", ", level)),
          error = function(e) event_study(x, effects = 1L, placebo = 0L, label = paste0(type, ", ", level)))
        out[[length(out) + 1L]] <- cbind(z, stratum = dim, n_switchers_frame = length(keep))
        emit("sens_support", many(out))
      }
    }
  }
  # pooled first differences: switchers against stayers with the same days since the previous meet, experience,
  # previous total and sex, with federation-by-year fixed effects (observations alone in their federation and year are
  # dropped, as reghdfe does)
  f <- mp[k >= 1L & unt_prev %in% 0L & n_unt_before == 0L & !is.na(tot_prev)]
  f[, gap_d := as.integer(Date - date_prev)]
  f <- f[gap_d > 3L]
  f[, `:=`(dtot = TotalKg - tot_prev, sw_both = untested * both_event, sw_else = untested * (1L - both_event))]
  f[, gapcat := cut(gap_d, c(3, 59, 119, 179, 269, 364, 729, 1e9), labels = FALSE)]
  f[, expcat := cut(k, c(0, 1, 2, 4, 9, 1e9), labels = FALSE)]
  f[, `:=`(tp100 = tot_prev / 100, tp100sq = (tot_prev / 100)^2, fy = paste(Federation, year(Date), sep = "|"))]
  f[, lifter := .GRP, by = Name]
  f[sw[, .(Name, meet_id, ps)], on = .(Name, meet_id), ps := i.ps]
  f[, sw_trim := untested == 0L | (ps >= 0.1 & ps <= 0.9)]
  ct <- "factor(gapcat) + factor(expcat) + tp100 + tp100sq + factor(Sex)"
  rhs <- c("sw_both + sw_else + both_event", paste("sw_both + sw_else + both_event +", ct), paste("sw_both + sw_else + both_event +", ct, "| fy"),
    paste("sw_both + sw_else + both_event +", ct, "| fy"))
  fd <- many(lapply(1:4, function(i) {
    x <- if (i == 4L) f[sw_trim == TRUE] else f
    a <- feols(as.formula(paste("dtot ~", rhs[i])), data = x, vcov = ~ lifter + event_id, fixef.rm = "singleton")
    b <- coef(a)
    V <- vcov(a)
    data.table(col = i, b_both = b[["sw_both"]], se_both = se(a)[["sw_both"]], b_else = b[["sw_else"]], se_else = se(a)[["sw_else"]],
      diff = b[["sw_both"]] - b[["sw_else"]], se_diff = sqrt(V["sw_both", "sw_both"] + V["sw_else", "sw_else"] - 2 * V["sw_both", "sw_else"]),
      n = nobs(a), n_sw_both = sum(x$sw_both), n_sw_else = sum(x$sw_else), stayers = sum(x$untested == 0L))
  }))
  emit("sens_pooled_fd", fd)
  print(fd)
}

# ---------------------------------------------------------------------------------------------- (d) openers
if ("d" %in% parts) {
  note("(d) share of the rise reflected in the openers")
  o <- add_ids(keep_paths(m[!is.na(opener_total)]))
  o[, `:=`(success_gap = TotalKg - opener_total, o_minus_t = opener_total - TotalKg, o_plus_t = opener_total + TotalKg)]
  run <- function(y) {
    z <- event_study(o, y = y, effects = 2L, placebo = 1L, label = y)
    setkey(z, block)
    z
  }
  runs <- sapply(c("opener_total", "success_gap", "TotalKg", "o_minus_t", "o_plus_t"), run, simplify = FALSE)
  res <- many(lapply(list(c("Effect_1", "meet 0"), c("Effect_2", "meet +1")), function(h) {
    b <- h[1]
    dO <- runs$opener_total[b, estimate]
    dT <- runs$TotalKg[b, estimate]
    r <- dO / dT
    o[, z := opener_total - r * TotalKg]
    rz <- run("z")
    vO <- runs$opener_total[b, se]^2
    vT <- runs$TotalKg[b, se]^2
    vM <- runs$o_minus_t[b, se]^2
    vP <- runs$o_plus_t[b, se]^2
    cov <- (vO + vT - vM) / 2
    se_r <- rz[b, se] / abs(dT)
    q <- qnorm(0.975)
    a2 <- dT^2 - q^2 * vT
    a1 <- -2 * (dO * dT - q^2 * cov)
    a0 <- dO^2 - q^2 * vO
    disc <- a1^2 - 4 * a2 * a0
    fieller <- if (a2 > 0 && disc > 0) sort(c((-a1 - sqrt(disc)) / (2 * a2), (-a1 + sqrt(disc)) / (2 * a2))) else c(NA_real_, NA_real_)
    data.table(horizon = h[2], d_openers = dO, se_openers = sqrt(vO), d_gap = runs$success_gap[b, estimate], se_gap = runs$success_gap[b, se],
      d_total = dT, se_total = sqrt(vT), share = r, se_share_delta = se_r, ci_delta_lo = r - q * se_r, ci_delta_hi = r + q * se_r,
      ci_fieller_lo = fieller[1], ci_fieller_hi = fieller[2], cov_o_t = cov, corr_o_t = cov / sqrt(vO * vT), se_z_direct = rz[b, se],
      se_z_bilinear = sqrt(max(vO - 2 * r * cov + r^2 * vT, 0)), parallelogram_gap = (vP + vM) - 2 * (vO + vT),
      switchers = runs$TotalKg[b, switchers], lifters = nu(o$gid), rows = nrow(o))
  }))
  emit("sens_openers", res)
  print(res)
}
note("sensitivity analyses: done")
