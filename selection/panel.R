# panel.R - the Raw panel, the main sample, the events and the estimators shared by 03_replicate.R and
# 04_sensitivity.R. Every definition follows the Stata step named beside it.
source(file.path("selection", "release.R"))
suppressPackageStartupMessages({
  library(fixest)
  library(lmtest)
  library(sandwich)
})
setFixest_notes(FALSE)

# ---------------------------------------------------------------------------------------------- Raw panel
# stata/03_panel.do: one row per lifter and Raw meet from 2010 with a valid total, status tested or untested. When a
# lifter has several Raw entries at a meet the entry with the highest total is kept, the status comes from all of
# them and mixed meets are excluded. k numbers the lifter's Raw meets of every year from 0, experience and the days
# since the previous meet use the whole history in any equipment category, and the first switch of regime is defined
# on the whole Raw sequence.
raw_panel <- function(d) {
  e <- d[valid == TRUE]
  h <- unique(e[, .(Name, meet_id, Date)], by = c("Name", "meet_id"))
  setorder(h, Name, Date, meet_id)
  h[, n_prior := rowid(Name) - 1L]
  h[, days_since_prev := as.integer(Date - shift(Date)), by = Name]
  r <- e[Equipment == "Raw"]
  setorder(r, Name, meet_id, -TotalKg, row)
  st <- r[, .(n = .N, n_t = sum(tested)), by = .(Name, meet_id)]
  p <- r[!duplicated(r, by = c("Name", "meet_id"))]
  p[st, on = .(Name, meet_id), `:=`(n = i.n, n_t = i.n_t)]
  p <- p[n_t == n | n_t == 0L]
  p[, untested := as.integer(n_t == 0L)]
  setorder(p, Name, Date, meet_id)
  p[, k := rowid(Name) - 1L]
  p[, first_u := untested[1L], by = Name]
  p[p[untested != first_u, .(sw_k = min(k)), by = Name], on = "Name", sw_k := i.sw_k]
  p[, switch_dir := fifelse(is.na(sw_k), "never", fifelse(first_u == 0L, "T->U", "U->T"))]
  p[, event_time := k - sw_k]
  p[h, on = .(Name, meet_id), `:=`(n_prior = i.n_prior, days_since_prev = i.days_since_prev)]
  n_all <- nrow(p)
  p <- p[Date >= START]
  p[, year := year(Date)]
  p[, exp_bin := fcase(n_prior == 0L, "0", n_prior == 1L, "1", n_prior == 2L, "2", n_prior <= 4L, "3-4", n_prior <= 9L, "5-9", default = "10+")]
  p[, gap_bin := fcase(is.na(days_since_prev), "first", days_since_prev <= 89L, "<90", days_since_prev <= 179L, "90-179",
    days_since_prev <= 364L, "180-364", default = "365+")]
  setnames(p, "AgeClass", "age_class")
  opener <- function(x) fifelse(!is.na(x) & x != 0, abs(x), NA_real_)
  p[, opener_total := opener(Squat1Kg) + opener(Bench1Kg) + opener(Deadlift1Kg)]
  p <- p[, .(Name, Sex, Federation, Date, meet_id, TotalKg, Dots, Age, age_class, Division, k, untested, year, exp_bin, gap_bin,
    switch_dir, event_time, opener_total)]
  setorder(p, Name, k)
  ref <- fread(file.path("output_stata", "panel_counts.csv"))
  ref <- setNames(ref$value, ref$item)
  got <- c(raw_lifter_meets_all_years_TU = n_all, panel_rows = nrow(p), panel_lifters = nu(p$Name),
    lifters_T_to_U = nu(p[switch_dir == "T->U", Name]), lifters_U_to_T = nu(p[switch_dir == "U->T", Name]))
  print(data.table(item = names(got), r = got, stata = ref[names(got)]))
  if (any(got != ref[names(got)])) stop("The Raw panel does not reproduce output_stata/panel_counts.csv")
  p[]
}

# Previous-meet variables over the lifter's Raw panel, as in stata/19b_events.do.
previous_meets <- function(p) {
  p <- copy(p)
  setorder(p, Name, k)
  p[, `:=`(tot_prev = shift(TotalKg), tot_prev2 = shift(TotalKg, 2L), unt_prev = shift(untested), unt_prev2 = shift(untested, 2L),
    fed_prev = shift(Federation), fed_prev2 = shift(Federation, 2L), date_prev = shift(Date),
    n_unt_before = cumsum(untested) - untested), by = Name]
  p[]
}

# ---------------------------------------------------------------------------------------------- main sample
# pld_ids of stata/_programs.do: two-meet rule after a subsample is taken, identifiers and calendar time in years.
add_ids <- function(m, fe = "Federation") {
  m <- m[Name %in% m[, .N, by = Name][N >= 2L, Name]]
  m[, gid := match(Name, sort(unique(Name), method = "radix"))]
  m[, fed_id := match(get(fe), sort(unique(get(fe)), method = "radix"))]
  m[, date_years := year(Date) + (yday(Date) - 1) / 365.25]
  m[]
}

# pld_main of stata/_programs.do: the federation of the lifter's first panel meet runs both regimes (2% to 98% of its
# panel lifter-meets untested, on the whole Raw panel), the panel ends at the first meet in another federation and the
# lifter keeps at least two meets. The switch and the event time are redefined on the meets kept.
main_sample <- function(p) {
  share <- p[, .(u = mean(untested)), by = Federation]
  mixed <- share[u > 0.02 & u < 0.98, Federation]
  m <- p[Name %in% p[, .N, by = Name][N >= 2L, Name]]
  setorder(m, Name, k)
  m[, `:=`(fed0 = Federation[1L]), by = Name]
  m[m[Federation != fed0, .(mig = min(k)), by = Name], on = "Name", mig := i.mig]
  if (!"mig" %in% names(m)) m[, mig := NA_integer_]
  m <- m[fed0 %in% mixed & (is.na(mig) | k < mig)]
  m <- add_ids(m)
  setorder(m, gid, k)
  m[, r0 := untested[1L], by = gid]
  m[, swk := NA_integer_]
  m[m[untested != r0, .(swk = min(k)), by = gid], on = "gid", swk := i.swk]
  m[, switch_dir := fifelse(is.na(swk), "never", fifelse(r0 == 0L, "T->U", "U->T"))]
  m[, event_time := k - swk]
  m[, c("fed0", "mig", "r0", "swk") := NULL]
  m[]
}

# pld_keep_paths of stata/_programs.do: after meets are dropped, keep the regime paths of the main sample.
keep_paths <- function(m) {
  m <- copy(m)
  setorder(m, Name, k)
  m[, first_unt := untested[1L], by = Name]
  m <- m[!(switch_dir == "U->T" & first_unt == 0L)]
  m[, `:=`(has0 = any(event_time == 0L, na.rm = TRUE), haspre = any(event_time < 0L, na.rm = TRUE)), by = Name]
  m <- m[!(switch_dir == "T->U" & !(has0 & haspre))]
  m[, c("first_unt", "has0", "haspre") := NULL]
  m[]
}

# ---------------------------------------------------------------------------------------------- events
# stata/19d_reconcile.do: an event groups the meets of one federation held in the same town on consecutive days, and it
# has both regimes when valid Raw entries of both kinds are recorded there.
events <- function(d) {
  mt <- d[, .(n_raw_t = sum(valid & Equipment == "Raw" & tested), n_raw_u = sum(valid & Equipment == "Raw" & !tested),
    Federation = Federation[1L], Date = Date[1L], MeetName = MeetName[1L], MeetCountry = MeetCountry[1L],
    MeetState = MeetState[1L]), by = meet_id]
  mt[attr(d, "towns"), on = .(Federation, Date, MeetName), town := i.town]
  for (j in c("MeetCountry", "MeetState", "town")) set(mt, which(is.na(mt[[j]])), j, "")
  mt[, place := fifelse(town != "", paste(Federation, MeetCountry, MeetState, town, sep = "|"), paste("meet", meet_id))]
  setorder(mt, place, Date, meet_id)
  mt[, new := rowid(place) == 1L | as.integer(Date - shift(Date)) > 1L]
  mt[, event_id := cumsum(new)]
  mt[, place_id := .GRP, by = place]
  mt[, `:=`(both_meet = as.integer(n_raw_t > 0L & n_raw_u > 0L), both_event = as.integer(sum(n_raw_t) > 0L & sum(n_raw_u) > 0L)), by = event_id]
  mt[, .(meet_id, event_id, place_id, both_meet, both_event)]
}

# Stricter definition of an event: one meet record, or records of the same federation, date and venue whose names
# coincide once the words that name a regime are removed ("Tested X" and "X"). The venue is the state and town of
# meets in the United States and the country and state elsewhere. An event offers both regimes to a sex when panel
# lifter-meets of that sex are recorded in both regimes at the event.
strict_events <- function(p, d) {
  mt <- d[, .(Federation = Federation[1L], Date = Date[1L], MeetName = MeetName[1L], MeetCountry = MeetCountry[1L],
    MeetState = MeetState[1L]), by = meet_id]
  mt[attr(d, "towns"), on = .(Federation, Date, MeetName), town := i.town_usa]
  for (j in c("MeetCountry", "MeetState", "town")) set(mt, which(is.na(mt[[j]])), j, "")
  mt[, town := gsub("\\s+", " ", gsub("[^a-z0-9 ]", "", trimws(tolower(town))))]
  mt[, cid := fifelse(MeetCountry == "USA" & town != "", paste(MeetState, town, sep = "|"), "")]
  mt <- mt[meet_id %in% p$meet_id]
  mt[, venue := fifelse(cid != "", cid, paste(MeetCountry, MeetState, sep = "|"))]
  words <- "(*UCP)\\b(drug[\\s-]*tested|drug[\\s-]*free|non[\\s-]*tested|untested|tested|open)\\b"
  mt[, name_key := gsub("[^a-z0-9]", "", gsub(words, " ", tolower(MeetName), perl = TRUE))]
  mt[, strict_event_id := .GRP, by = .(Federation, Date, venue, name_key)]
  q <- p[, .(meet_id, Sex, untested)]
  q[mt, on = "meet_id", strict_event_id := i.strict_event_id]
  q <- q[, .(strict_both_sex = as.integer(min(untested) == 0L & max(untested) == 1L)), by = .(strict_event_id, Sex)]
  list(meets = mt[, .(meet_id, strict_event_id)], both = q)
}

# Federations that run both regimes and in which the regime can follow status divisions: at least half of the untested
# Raw lifter-meets in divisions whose names contain "Pro" or "Elite", or at least half of the tested ones in divisions
# whose names contain "Amateur", plus RPS for its documented rule.
federation_status <- function(p) {
  share <- p[, .(u = mean(untested)), by = Federation]
  mixed <- share[u > 0.02 & u < 0.98, Federation]
  division <- fifelse(is.na(p$Division), "", p$Division)
  x <- data.table(Federation = p$Federation, untested = p$untested,
    pro = grepl("(?:^|[^a-z])pro(?:[^a-z]|$)|elite", division, ignore.case = TRUE, perl = TRUE),
    amateur = grepl("amateur", division, ignore.case = TRUE))[Federation %in% mixed]
  fs <- x[, .(lifter_meets = .N, pct_untested = 100 * mean(untested), pct_untested_in_pro_elite = 100 * mean(pro[untested == 1L]),
    pct_tested_in_amateur = 100 * mean(amateur[untested == 0L])), keyby = Federation]
  fs[, status_assignment := as.integer(Federation == "RPS" | (!is.na(pct_untested_in_pro_elite) & pct_untested_in_pro_elite >= 50) |
    (!is.na(pct_tested_in_amateur) & pct_tested_in_amateur >= 50))]
  fs[order(-lifter_meets)]
}

# ---------------------------------------------------------------------------------------------- within-event contrast
# stata/19b_events.do: switchers (first untested meet) and stayers (tested, never untested before) at events with both
# regimes, previous meet tested (and in the same federation) and more than 3 days earlier, in events with at least one
# switcher and one stayer.
contrast_sample <- function(pan, both = "both_event", event = "event_id", same_fed = TRUE) {
  x <- copy(pan)
  x[, switcher := as.integer(switch_dir == "T->U" & !is.na(event_time) & event_time == 0L & untested == 1L & n_unt_before == 0L)]
  x[, stayer := as.integer(untested == 0L & n_unt_before == 0L)]
  keep <- (x$switcher == 1L | x$stayer == 1L) & x[[both]] %in% 1L & !is.na(x$tot_prev) & x$unt_prev %in% 0L
  if (same_fed) keep <- keep & x$fed_prev == x$Federation
  x <- x[keep]
  x[, gap_d := as.integer(Date - date_prev)]
  x <- x[gap_d > 3L]
  x[, `:=`(ev_sw = sum(switcher), ev_st = sum(stayer)), by = c(event)]
  x <- x[ev_sw >= 1L & ev_st >= 1L]
  x[, dtot := TotalKg - tot_prev]
  x[, dtot365 := fifelse(gap_d < 365L, dtot, NA_real_)]
  pre <- x$unt_prev2 %in% 0L & !is.na(x$tot_prev2)
  if (same_fed) pre <- pre & !is.na(x$fed_prev2) & x$fed_prev2 == x$Federation
  x[, dtot_pre := fifelse(pre, tot_prev - tot_prev2, NA_real_)]
  x[, gapb := fcase(gap_d < 90L, 1L, gap_d < 180L, 2L, gap_d < 365L, 3L, default = 4L)]
  x[, expb := fcase(k == 1L, 1L, k == 2L, 2L, k <= 4L, 3L, k <= 9L, 4L, default = 5L)]
  x[, `:=`(tp100 = tot_prev / 100, tp100sq = (tot_prev / 100)^2, c_sex = Sex)]
  x[, gid := .GRP, by = Name]
  x[]
}

# The four specifications of Table 5 on the common sample of column (4): (1) unadjusted; (2) sex, experience, total at
# the previous meet and its square and days since the previous meet; (3) adds fixed effects of the place; (4) adds
# event fixed effects. Standard errors clustered by lifter and by event.
CONTROLS <- "factor(c_sex) + factor(expb) + tp100 + tp100sq + factor(gapb)"
ladder <- function(x, y = "dtot", event = "event_id", place = "place_id") {
  s <- x[!is.na(get(y))]
  s <- s[, if (.N > 1L) .SD, by = c(event)]
  rhs <- c("switcher", paste("switcher +", CONTROLS), paste("switcher +", CONTROLS, "|", place), paste("switcher +", CONTROLS, "|", event))
  rbindlist(lapply(1:4, function(i) {
    a <- feols(as.formula(paste(y, "~", rhs[i])), data = s, vcov = as.formula(paste("~ gid +", event)), fixef.rm = "none")
    data.table(outcome = y, col = i, b = coef(a)[["switcher"]], se = se(a)[["switcher"]], n = nobs(a), n_sw = sum(s$switcher),
      n_st = sum(s$stayer), n_ev = nu(s[[event]]), n_fed = nu(s$Federation))
  }))
}

# ---------------------------------------------------------------------------------------------- event study
# The estimator of stata/06_event_study.do (de Chaisemartin and D'Haultfoeuille): lifter as group, career meet as time,
# untested as treatment, switchers in, calendar time in years as control, non-parametric trends by federation and
# clustering by lifter. The implementation is the one in code/did/.
lag <- dplyr::lag
ginv <- Ginv <- MASS::ginv
pdata.frame <- function(df, index) as.data.table(df)
make.pbalanced <- function(df, balance.type) df[CJ(group_XX = unique(df$group_XX), time_XX = unique(df$time_XX)), on = .(group_XX, time_XX)]
source(file.path("code", "did", "did_multiplegt_main.R"), encoding = "UTF-8")
source(file.path("code", "did", "did_multiplegt_dyn_core.R"), encoding = "UTF-8")

event_study <- function(x, y = "TotalKg", effects = 4L, placebo = 3L, weight = NULL, label = "") {
  cols <- c("gid", "k", "untested", y, "date_years", "fed_id", weight)
  z <- as.data.frame(x[!is.na(get(y)), ..cols])
  z$untested <- as.numeric(z$untested)
  log <- capture.output(a <- suppressMessages(did_multiplegt_main(z, y, "gid", "k", "untested", effects, placebo, 95, "in", FALSE,
    "fed_id", weight, "date_years", FALSE, FALSE, NULL, FALSE, FALSE, FALSE, NULL, FALSE, NULL, FALSE, FALSE, NULL)))
  res <- as.data.table(a$mat_res_XX, keep.rownames = "block")
  res[, block := trimws(block)]
  res <- res[block != "Av_tot_eff", .(block, estimate = Estimate, se = SE, n = N, switchers = Switchers)]
  info <- a$did_multiplegt_dyn
  pick <- function(n) if (is.null(info[[n]])) NA_real_ else as.numeric(info[[n]])
  res[, `:=`(analysis = label, p_joint_placebo = pick("p_jointplacebo"), p_joint_effects = pick("p_jointeffects"),
    lifters = nu(z$gid), rows = nrow(z))]
  rm(a)
  gc()
  note(sprintf("event study, %s: %d lifters, %d lifter-meets", label, nu(z$gid), nrow(z)))
  setcolorder(res, "analysis")
  res[]
}

# Switchers whose first untested meet is at an event with both regimes (flag equal to 1) and the other switchers, each
# with all comparison lifters of the main sample (Table 6).
by_switch_event <- function(m, flag = "both_event") {
  at <- m[switch_dir == "T->U" & event_time == 0L & get(flag) == 1L, unique(Name)]
  tu <- m$switch_dir == "T->U"
  list(both = add_ids(m[!(tu & !(Name %in% at))]), other = add_ids(m[!(tu & Name %in% at)]))
}

# Everything that the two steps share: the Raw panel with the previous-meet variables and the flags of the events (pan),
# the main sample (m), its lifter-meets with the previous-meet variables of the whole panel (mp) and the federations
# that can assign the regime by status.
prepare <- function() {
  d <- read_release()
  check_release(d)
  p <- raw_panel(d)
  ev <- events(d)
  strict <- strict_events(p, d)
  flag <- function(x) {
    x[ev, on = "meet_id", `:=`(event_id = i.event_id, place_id = i.place_id, both_meet = i.both_meet, both_event = i.both_event)]
    x[strict$meets, on = "meet_id", strict_event_id := i.strict_event_id]
    x[strict$both, on = .(strict_event_id, Sex), strict_both_sex := i.strict_both_sex]
    x[is.na(strict_both_sex), strict_both_sex := 0L]
    x[]
  }
  pan <- flag(previous_meets(p))
  m <- flag(main_sample(p))
  mp <- pan[m[, .(Name, meet_id, sd = switch_dir, et = event_time)], on = .(Name, meet_id), nomatch = NULL]
  mp[, `:=`(switch_dir = sd, event_time = et)][, c("sd", "et") := NULL]
  setorder(mp, Name, k)
  status <- federation_status(p)
  note(sprintf("main sample: %d lifter-meets, %d lifters, %d federations, %d switchers into untested competition",
    nrow(m), nu(m$gid), nu(m$Federation), nu(m[switch_dir == "T->U", gid])))
  list(p = p, pan = pan, m = m, mp = mp, status = status)
}
