s <- drop1s(loadobj("decisions")[main_event == 1], "event_id")
s[, level := ifelse(champ_prev == 1, "championship", "other")]
dims <- list(
  sex = c("Sex", "M", "F"), age = c("ageband", "24-39", "<=23", ">=40"),
  experience = c("exp_bin", "1", "2-3", "4-9", ">=10"), strength = c("dotsq_c", as.character(1:5)),
  "competitive level" = c("level", "other", "championship")
)
labels <- list(
  sex = c("men", "women"), age = c("24 to 39", "23 or younger", "40 or older"),
  experience = c("1 previous meet", "2 to 3", "4 to 9", "10 or more"), strength = paste("quintile", 1:5),
  "competitive level" = c("other previous meet", "previous meet a championship")
)
gaps <- contr <- tests <- stay <- list()
for (dm in names(dims)) {
  v <- dims[[dm]][1]
  lev <- dims[[dm]][-1]
  lab <- labels[[dm]]
  x <- s[get(v) %in% lev]
  terms <- paste0("ix", seq_along(lev[-1]))
  for (j in seq_along(terms)) set(x, j = terms[j], value = x$prev_tested * (x[[v]] == lev[j + 1]))
  a <- model(x, paste(c(main, terms, if (v == "level") "factor(level)"), collapse = " + "))
  tests[[dm]] <- cbind(dimension = dm, joint(a, terms), N = nrow(x))
  gaps[[dm]] <- many(lapply(seq_along(lev), function(j) {
    z <- lin(a, c("prev_tested", terms[j - 1]))
    data.table(dimension = dm, group = lab[j], level = lev[j], gap = z$coef, se = z$se, n = sum(x[[v]] == lev[j]), reference = as.integer(j == 1))
  }))
  z <- est(a, terms)
  contr[[dm]] <- data.table(dimension = dm, contrast = paste(lab[-1], "vs", lab[1]), level = lev[-1], diff = z$coef, se = z$se, p = z$p)
  stay[[dm]] <- many(lapply(lev, function(L) {
    many(lapply(1:0, function(t) {
      y <- x[get(v) == L & prev_tested == t]
      data.table(dimension = dm, level = L, previous = if (t) "tested" else "untested", stay_rate = pct(y$stay), n = nrow(y))
    }))
  }))
}
emit("h1_gaps", many(gaps))
emit("h1_tests", many(tests)[, p_holm := p.adjust(p, "holm")])
emit("h1_contrasts", many(contr)[, q_bh := p.adjust(p, "BH")])
emit("h1_stay_by_group", many(stay))
b0 <- loadobj("debuts")[main_event == 1 & Sex %in% c("M", "F")]
rhs <- "Sex + ageband + dotsq_c"
for (v in c("Sex", "ageband", "dotsq_c")) {
  values <- sort(unique(b0[[v]]))
  base <- c(Sex = "M", ageband = "24-39", dotsq_c = "1")[[v]]
  set(b0, j = v, value = factor(b0[[v]], levels = c(base, setdiff(values, base))))
}
for (start in c(2013, 0)) {
  b <- drop1s(b0[year >= start], "event_id")
  a <- model(b, rhs, cl = "event_id")
  nm <- names(coef(a))
  cols <- sub("^(Sex|ageband|dotsq_c).*", "\\1", nm)
  terms <- sprintf("C(%s, Treatment('%s'))[T.%s]", cols, c(Sex = "M", ageband = "24-39", dotsq_c = "1")[cols], sub("^(Sex|ageband|dotsq_c)", "", nm))
  co <- cbind(term = terms, est(a, nm)[, G := NULL])
  if (start) emit("h2_debut_2013", co) else emit("h2_debut_model", co[, events := nu(b$event_id)])
}
tests <- many(lapply(c(sex = "Sex", age = "ageband", strength = "dotsq_c"), function(v) joint(a, nm[cols == v & !grepl("missing", nm)])))
emit("h2_debut_tests", cbind(characteristic = c("sex", "age", "strength"), tests[, ":="(p_holm = p.adjust(p, "holm"), N = nrow(b), events = nu(b$event_id))]))
bl <- drop1s(b0, "fed_year")
z <- est(model(bl, paste("champ +", rhs), "fed_year", "event_id"), "champ")
emit("h2_debut_level", z[, ":="(fed_years = nu(bl$fed_year), share_champ = pct(bl$champ))])
means <- list(data.table(characteristic = "all", level = "all", pct_tested = pct(b$tested), n = nrow(b)))
vars <- c(sex = "Sex", age = "ageband", strength = "dotsq_c", level = "champ", year = "year")
for (k in names(vars)) {
  colname <- vars[[k]]
  z <- b[, .(pct_tested = pct(tested), n = .N), keyby = .(level = as.character(get(colname)))]
  means[[k]] <- cbind(characteristic = k, z)
}
emit("h2_debut_means", many(means))
e <- b[elig24 == 1]
z <- e[, .(debut = if (tested[1] == 1) "tested" else "untested", pct_return24 = pct(again24), pct_one_timer = pct(one_timer), n = .N), by = tested][order(-tested)][, tested := NULL]
ee <- drop1s(e, "event_id")
r <- est(model(ee, paste("tested +", rhs), cl = "event_id", y = "again24"), "tested")
emit("h2_debut_return", many(list(z, data.table(debut = "difference tested minus untested, event fixed effects", pct_return24 = 100 * r$coef, se = 100 * r$se, p = r$p, n = r$N))))
rows <- list(data.table(group = "debut (first meet)", pct_tested = pct(b$tested), n = nrow(b)))
for (L in dims$experience[-1]) {
  for (v in 1:0) {
    x <- s[exp_bin == L & prev_tested == v]
    rows[[length(rows) + 1]] <- data.table(group = paste(L, "previous meets, last", if (v) "tested" else "untested"), pct_tested = pct(x$tested), n = nrow(x))
  }
}
emit("h2_novice_vs_experienced", many(rows))
