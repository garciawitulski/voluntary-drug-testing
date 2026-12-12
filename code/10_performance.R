# Reconstruct consecutive pairs, forecasts and analysis samples.
single <- function(x) readBin(writeBin(as.double(x), raw(), size = 4), "double", length(x), size = 4)
shortest <- function(x) {
  y <- single(x)
  for (digits in 9:1) {
    z <- signif(single(x), digits)
    ok <- which(single(z) == single(x))
    y[ok] <- z[ok]
  }
  y
}
ageband <- function(a) fcase(is.na(a), "sin dato", a < 24, "<24", a < 40, "24-39", default = "40+")
p <- loadobj("panel")
for (j in c("Best3SquatKg", "Best3BenchKg", "Best3DeadliftKg", "BodyweightKg", "Dots")) {
  set(p, j = paste0("prev_", j), value = shift(p[[j]]))
}
d <- p[prev_Federation == Federation & Date > prev_Date & !is.na(TotalKg) & !is.na(prev_TotalKg)]
b <- p[in_main == TRUE & untested == 0 & ever_u_before == 0 & is.finite(Dots)]
rm(p)
gc()
d[, ":="(dY = single(TotalKg - prev_TotalKg), gap_y = as.integer(Date - prev_Date) / 365.25, kbin = pmin(k, 10),
  age_g = ageband(Age), lvl = single(prev_TotalKg / 100), dlbw = single(log(single(BodyweightKg / prev_BodyweightKg))),
  g_s = single(o_s - prev_Best3SquatKg), g_b = single(o_b - prev_Best3BenchKg), g_d = single(o_d - prev_Best3DeadliftKg),
  dsq = single(Best3SquatKg - prev_Best3SquatKg), pair = paste0(ifelse(prev_untested, "U", "T"), ifelse(untested, "U", "T")))]
d[, bw_miss := as.integer(is.na(dlbw))]
d[is.na(dlbw), dlbw := 0]
d[, ":="(dlbw = pmax(-.3, pmin(.3, dlbw)), is_ref = pair == "TT" & fed_mixed & ever_u_before == 0,
  sex_age = paste(Sex, age_g, sep = "_"), gap_y2 = gap_y^2, lvl_F = lvl * (Sex == "F"), lvl_M = lvl * (Sex != "F"),
  g_s2 = single(g_s^2), g_b2 = single(g_b^2), g_d2 = single(g_d^2), female = as.integer(Sex == "F"), kbin_f = paste0("k", kbin))]
d[, tipo := fcase(dir_main == "T->U" & et_main == 0 & pair == "TU", "d1_tu", dir_main == "U->T" & et_main == 0 & pair == "UT", "d2_ut",
  pair == "TT" & in_main & ever_u_before == 0, "d3_tt", pair == "UU" & in_main, "d4_uu",
  default = ""
)]
end <- max(d$Date)
saveobj(end, "end_date")
# Retain all training rows, predict only where a downstream analysis uses it.
d <- d[is_ref == TRUE | in_main == TRUE]
folds <- function(id) {
  gr <- match(id, sort(unique(id)))
  weights <- tabulate(gr)
  f <- integer(length(weights))
  tot <- integer(5)
  for (i in rev(order(weights, method = "radix"))) {
    k <- which.min(tot)
    f[i] <- k
    tot[k] <- tot[k] + weights[i]
  }
  f[gr]
}
cats <- c("kbin", "sex_age", "Federation", "year")
base <- cbind(1, as.matrix(d[, .(gap_y, gap_y2, lvl_F, lvl_M, dlbw, bw_miss)]))
for (j in cats) {
  levels <- sort(unique(d[[j]][d$is_ref]))
  base <- cbind(base, outer(d[[j]], levels[-1], "=="))
}
# SVD gives the minimum-norm solution in folds with unused factor levels.
least <- function(X, y) {
  a <- svd(X)
  keep <- a$d > max(a$d) * max(dim(X)) * .Machine$double.eps
  drop(a$v[, keep, drop = FALSE] %*% (crossprod(a$u[, keep, drop = FALSE], y) / a$d[keep]))
}
forecast <- function(extra, use, y = d$dY) {
  idx <- which(use & d$is_ref)
  fo <- folds(d$id[idx])
  pred <- rep(NA_real_, nrow(d))
  X <- if (length(extra)) cbind(base, as.matrix(d[, ..extra])) else base
  for (f in 0:5) {
    train <- idx[fo != f]
    test <- if (f == 0) which(use & !d$is_ref) else idx[fo == f]
    pred[test] <- X[test, ] %*% least(X[train, ], y[train])
  }
  pred
}
S <- c("g_s", "g_s2")
A <- c(S, "g_b", "g_b2", "g_d", "g_d2")
useS <- is.finite(d$g_s)
useA <- useS & is.finite(d$g_b) & is.finite(d$g_d)
d[, res := dY - forecast(NULL, rep(TRUE, nrow(d)))]
for (mode in c("A", "S")) {
  use <- if (mode == "A") useA else useS
  h <- forecast(if (mode == "A") A else S, use)
  t0 <- forecast(NULL, use)
  d[, (paste0(c("antic", "unexp"), if (mode == "A") "" else "_s")) := list(h - t0, dY - h)]
}
d[, sq_sur := dsq - forecast(S, useS & is.finite(d$dsq), dsq)]
open <- d[
  (is_ref == TRUE | tipo == "d1_tu") & is.finite(sq_sur) & is.finite(g_b) & is.finite(g_d),
  .(Name, Federation, year,
    grupo = ifelse(is_ref, "referencia", "primer_sin_controles"), female, age_g, lvl, kbin_f, gap_y,
    dlbw, g_s, g_b, g_d, g_bd = single(g_b + g_d), sq_sur, dsq
  )
]
a <- d[tipo != "", .(
  Name, Federation, year, Date, meet_id, female, age_g, lvl, kbin_f, gap_y, dlbw, n_t_before, n_u_before,
  MeetCountry, Division, TotalKg, dY, untested, tipo, prev_Dots, antic, unexp, antic_s, unexp_s, res, next_untested, next_Date, next_k
)]
saveobj(d[, .(Name, id, k, year, Date, Federation, MeetCountry, Sex, age_g, prev_untested, untested, dir_main, et_main, pair, is_ref, in_main, tipo, n_u_before, n_t_before, next_Date, next_untested, next_k, Dots, dY, gap_y, gap_y2, lvl, lvl_F, lvl_M, dlbw, bw_miss, kbin, sex_age, g_s, g_s2, g_b, g_b2, g_d, g_d2, antic, unexp, antic_s, unexp_s, res)], "pairs")
rm(d, base)
gc()
for (j in c("antic", "unexp", "antic_s", "unexp_s", "res")) {
  v <- a[[j]] / 10
  a[, (paste0(j, "10", c("", "_pos", "_neg"))) := list(v, pmax(v, 0), pmin(v, 0))]
}
follow <- function(x, W, suffix) {
  ag <- !is.na(x$next_k) & as.integer(x$next_Date - x$Date) <= W
  same <- x$next_untested == x$untested
  stay_w <- ifelse(ag, 100 * same, NA_real_)
  x[, (paste0(c("elig", "again", "none", "stay", "leave", "stay_all", "leave_all"), suffix)) :=
    list(Date <= end - W, as.integer(ag), 100 * !ag, stay_w, 100 - stay_w, 100 * (ag & same), 100 * (ag & !same))]
}
follow(a, 730L, "")
follow(a, 365L, "12")
follow(a, 1095L, "36")
follow(b, 730L, "")
a[, ":="(again_open = as.integer(!is.na(next_k)), stay_open = 100 * (next_untested == untested))]
b[, ":="(female = as.integer(Sex == "F"), age_g = ageband(Age), kbin_f = paste0("k", pmin(k, 10)), dots50 = single(Dots / 50))]
folders <- file.path(work, "output", "samples")
dir.create(folders, recursive = TRUE, showWarnings = FALSE)
write_sample <- function(z, nm) {
  y <- copy(z)
  for (j in intersect(names(y), c("lvl", "dlbw", "g_s", "g_b", "g_d", "g_bd", "dsq", "dots50"))) set(y, j = j, value = shortest(y[[j]]))
  fwrite(y, file.path(folders, paste0(nm, ".csv")))
}
write_sample(open, "ref_openers")
write_sample(b[, .(Name, Federation, year, female, age_g, kbin_f, elig, again, none, leave, dots50, Dots, k, MeetCountry)], "d5_entry")
write_sample(a, "stageB_analysis")
write_sample(a[order(tipo)], "pool")
groups <- c("d1_tu", "d2_ut", "d3_tt", "d4_uu", "d5_entry")
counts <- many(lapply(groups, function(nm) {
  z <- if (nm == "d5_entry") b else a[tipo == nm]
  if (nm != "d5_entry") write_sample(z, nm)
  e <- z[elig == TRUE]
  r <- e[again == 1]
  row <- data.table(
    muestra = nm, indices = nrow(z), con_24m = nrow(e), reaparecen_24m = nrow(r), pct_reaparece = pct(e$again),
    pct_stay = mean(r$stay), levantadores = nu(e$Name), federaciones = nu(e$Federation), pct_eeuu = pct(e$MeetCountry == "USA")
  )
  if (nm != "d5_entry") {
    aa <- r[is.finite(unexp10)]
    row[, ":="(con_intentos_y_reaparecen = nrow(aa), pct_stay_con_intentos = mean(aa$stay), de_antic10 = sd(aa$antic10), de_unexp10 = sd(aa$unexp10))]
  }
  row
}))
emit("sample_counts", counts)
print(counts)
z <- 1.959964
qt <- list()
for (i in 1:2) {
  for (j in c("antic10", "unexp10", "res10")) {
    v <- a[tipo == groups[i] & elig == TRUE & is.finite(get(j))]
    v[, q := as.integer(cut(get(j), quantile(get(j), 0:5 / 5), include.lowest = TRUE))]
    tab <- v[, .(
      cambio = c("T->U", "U->T")[i], componente = j, media_kg = 10 * mean(get(j)), indices = .N, reaparecen = sum(again),
      pct_sin_competencia = pct(!again), permanecen = sum(stay == 100, na.rm = TRUE)
    ), keyby = .(quintil = q)]
    tab[, ph := permanecen / reaparecen]
    tab[, ":="(cc = ph + z^2 / (2 * reaparecen), hh = z * sqrt(ph * (1 - ph) / reaparecen + z^2 / (4 * reaparecen^2)))]
    tab[, ":="(pct_permanece = 100 * ph, ic_lo = 100 * (cc - hh) / (1 + z^2 / reaparecen), ic_hi = 100 * (cc + hh) / (1 + z^2 / reaparecen), ph = NULL, cc = NULL, hh = NULL)]
    qt[[length(qt) + 1L]] <- tab
  }
}
emit("quintiles_24m", many(qt))
leave <- function(t) {
  x <- a[elig == TRUE & tipo == t]
  x[, dest := fcase(again == 0, "sin competencia", next_untested == 1, if (t == "d1_tu") "sigue sin controles" else "pasa a sin controles",
    default = if (t == "d1_tu") "vuelve a controles" else "sigue con controles"
  )]
  x[, .(
    n = .N, dots_previo = shortest(single(sum(prev_Dots, na.rm = TRUE)) / sum(is.finite(prev_Dots))),
    realizado = mean(res), anticipado = mean(antic, na.rm = TRUE), inesperado = mean(unexp, na.rm = TRUE), mujeres = pct(female),
    indice = if (t == "d1_tu") "primer torneo sin controles" else "torneo con controles (nunca sin controles)"
  ), keyby = dest]
}
emit("who_leaves_who_stays", many(list(leave("d1_tu"), leave("d3_tt"))))
means <- a[tipo == "d1_tu" & elig == TRUE & is.finite(antic), .(destino = fcase(again == 0, "sin torneo", stay_all == 100, "sigue sin controles", default = "vuelve a controles"), anticipado = antic, inesperado = unexp)]
emit("fig_dest_means", melt(means, id.vars = "destino", variable.factor = FALSE)[, .(n = .N, media_kg = mean(value), ee = sd(value) / sqrt(.N)), keyby = .(destino, componente = variable)])
# Estimate the specifications on the reconstructed samples.
Sys.setenv(PIC_ROOT = normalizePath(work, winslash = "/"))
for (script in c("04_ladders.R", "11_checks.R")) {
  invisible(capture.output(source(file.path("code", script), local = new.env(parent = globalenv()), encoding = "UTF-8")))
}
for (f in c("ladders", "ladder_symmetry", "checks_col4", "ladders_B", "passthrough_ladders")) {
  stopifnot(file.copy(file.path(work, "output", paste0(f, ".csv")), out, overwrite = TRUE))
}
