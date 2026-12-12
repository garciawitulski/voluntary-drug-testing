# Stacked event study of USPA rule changes.
p <- loadobj("panel")[, .(Name, Federation, Date, cid, in_main, tested = 1L - untested)]
end <- max(p$Date)
u <- p[Federation == "USPA"]
ev <- unique(loadobj("events")[Federation == "USPA"], by = "event_id")
du <- loadobj("decisions")[Federation == "USPA"]
qtr <- function(x) paste0(year(x), "Q", 1 + (month(x) - 1) %/% 3)
day <- u[cid != "", .(combined = as.integer(min(tested) != max(tested))), by = .(Date, cid)]
a <- day[, .(city_days = .N, pct_city_days_combined = pct(combined)), keyby = .(q = qtr(Date))]
b <- ev[, .(events = .N, pct_events_both = pct(ev_both)), by = .(q = qtr(Date))]
c0 <- du[, .(decisions = .N, pct_decisions_same_event = pct(same_event), pct_tested = pct(tested), stay_rate = pct(stay)), by = .(q = qtr(Date))]
emit("r1_first_stage", merge(merge(a, b, by = "q", all.x = TRUE), c0, by = "q", all.x = TRUE))
emit("r1_combined_days", day[combined == 1, .(combined_city_days = .N), keyby = .(year = year(Date))])
first <- day[combined == 1, .(tv = min(Date)), keyby = cid]
pre <- first[year(tv) < 2023, cid]
tt <- first[year(tv) >= 2023][order(tv, cid)]
emit("r1_adoption", many(list(tt[, .(venues = .N), keyby = .(year = as.character(year(tv)))], data.table(year = "before 2023 (excluded)", venues = length(pre)))))
venues <- setdiff(unique(day$cid), pre)
ids <- unique(u[in_main == TRUE, Name])
uu <- u[Name %chin% ids & cid != ""][order(Name, Date)]
allm <- p[Name %chin% ids, .(Name, Date, tested)]
stacks <- rows <- list()
for (i in seq_len(nrow(tt))) {
  v <- tt$cid[i]
  t0 <- tt$tv[i]
  if (t0 > end - 365) next
  cv <- setdiff(venues, tt[tv <= t0 + 365, cid])
  last <- uu[Date < t0 & Date >= t0 - 365]
  last <- last[!duplicated(Name, fromLast = TRUE)]
  coh <- last[cid == v | cid %chin% cv, .(Name, anchor = cid, r0 = tested, treat = as.integer(cid == v))]
  nt <- sum(coh$treat)
  nc <- nrow(coh) - nt
  if (nt == 0 | nc == 0) next
  mm <- allm[Date >= t0 - 365 & Date < t0 + 365][coh, on = "Name", nomatch = 0L, allow.cartesian = TRUE]
  agg <- mm[, .(tested = max(tested), untested = 1 - min(tested), switch = as.integer(any(tested != r0))), by = .(Name, rel = floor(as.integer(Date - t0) / 182.5))]
  g <- coh[rep(seq_len(.N), each = 4)]
  g[, rel := rep(-2:1, times = nrow(coh))]
  g[agg, on = .(Name, rel), ":="(tested = i.tested, untested = i.untested, switch = i.switch)]
  g[, compete := as.integer(!is.na(tested))]
  g[compete == 0, ":="(tested = 0L, untested = 0L, switch = 0L)]
  g[, stk := v]
  stacks[[v]] <- g
  rows[[v]] <- data.table(venue = v, date = as.character(t0), treated_lifters = nt, control_lifters = nc, control_venues = length(cv))
}
emit("r1_stacks", many(rows))
S <- many(stacks)
S[, pid_stack := .GRP, by = .(Name, stk)]
S[, rel_stack := .GRP, by = .(rel, stk)]
S[, ":="(D_m2 = treat * (rel == -2), D_0 = treat * (rel == 0), D_1 = treat * (rel == 1))]
es <- res <- list()
terms <- c("D_m2", "D_0", "D_1")
for (y0 in c("switch", "compete", "tested", "untested")) {
  a <- model(S, paste(terms, collapse = " + "), c("pid_stack", "rel_stack"), "anchor", y0)
  es[[y0]] <- many(list(cbind(est(a, terms), outcome = y0, rel = c(-2, 0, 1)), data.table(coef = 0, se = 0, outcome = y0, rel = -1)))
  res[[y0]] <- cbind(
    outcome = y0, lin(a, terms[2:3], c(.5, .5)), N = nrow(S), clusters = a$clusters,
    pre_mean_treated = S[treat == 1 & rel == -1, mean(get(y0))], stacks = nu(S$stk), treated_lifters = S[treat == 1, nu(pid_stack)], control_person_stacks = S[treat == 0, nu(pid_stack)]
  )
}
emit("r1_event_study", many(es))
res <- many(res)[, p_holm := p.adjust(p, "holm")]
print(res)
emit("r1_main", res)
