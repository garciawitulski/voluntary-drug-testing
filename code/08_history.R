# Meet histories and transitions
p <- loadobj("panel")
m <- p[in_main == TRUE]
m[, k := seq_len(.N) - 1L, by = id]
wide <- function(d) dcast(d[k < 5L, .(id, k, untested)], id ~ k, value.var = "untested")
u <- wide(m)
saveobj(u, "first_five")
tests <- function(u, label) {
  z <- na.omit(u[, .(a = get("0"), b = get("1"), c = get("2"))])
  t <- z[, .(n = .N, pct = pct(c), ee = 100 * sqrt(mean(c) * (1 - mean(c)) / .N)), keyby = .(b, a)]
  t[, historia := paste0(ifelse(a, "U", "T"), ifelse(b, "U", "T"))]
  tu <- z[a == 0 & b == 1, c]
  ut <- z[a == 1 & b == 0, c]
  t <- many(list(t[, .(historia, n, pct, ee)], data.table(
    historia = "TU menos UT", n = length(tu) + length(ut),
    pct = pct(tu) - pct(ut), ee = 100 * sqrt(var(tu) / length(tu) + var(ut) / length(ut))
  )))
  t[, prueba := "tres competencias"]
  z <- na.omit(u[, .(a = get("0"), b = get("1"), c = get("2"), d = get("3"))])
  z4 <- z[b + c == 1 & a != d]
  h <- z4[, .(n = .N, ph = mean(a == b)), by = a][order(-a)]
  h[, ":="(historia = c(
    "empieza sin controles y termina con controles (UUTT frente a UTUT)",
    "empieza con controles y termina sin controles (TTUU frente a TUTU)"
  ),
  pct = 100 * ph, ee = 100 * sqrt(ph * (1 - ph) / n), log_odds = qlogis(ph), ee_log_odds = 1 / sqrt(n * ph * (1 - ph)))]
  gam <- mean(h$log_odds)
  g <- data.table(
    historia = c("dependencia de estado (gamma), promedio de los dos log-odds", "deriva comun hacia sin controles (delta)", "levantadores con cuatro competencias"),
    n = c(nrow(z4), nrow(z4), nrow(z)), log_odds = c(gam, diff(h$log_odds) / 2, NA_real_),
    ee_log_odds = c(rep(sqrt(sum(h$ee_log_odds^2)) / 2, 2), NA_real_), razon_de_odds = c(exp(gam), NA_real_, NA_real_)
  )
  f <- many(list(h[, .(historia, n, pct, ee, log_odds, ee_log_odds)], g))
  f[, prueba := "cuatro competencias"]
  many(list(t, f))[, ambito := label]
}
emit("seq_tests", many(list(tests(u, "misma federacion"), tests(wide(p[id %in% m$id]), "cualquier federacion"))))
m[, sid := rleid(untested), by = id]
m[, sl0 := seq_len(.N), by = .(id, sid)]
e <- m[Date <= max(p$Date) - 730L & k >= 1L]
e[, ":="(again = !is.na(next_k) & as.integer(next_Date - Date) <= 730,
  tipo_racha = ifelse(sid == 1, "inicial (sin cambios previos)", "posterior a un cambio"), sl = pmin(sl0, 5L))]
e[, sw := ifelse(again, next_untested != untested, NA)]
reg <- function(x) ifelse(x == 1, "sin controles", "con controles")
h <- e[, .(indices = .N, pct_sin_torneo_24m = pct(!again), reaparecen = sum(again), pct_cambia = pct(sw)), keyby = .(untested, tipo_racha, sl)]
h[, ":="(ee_cambia = sqrt(pct_cambia * (100 - pct_cambia) / reaparecen), regimen = reg(untested), racha = ifelse(sl == 5, "5 o mas", as.character(sl)))]
emit("spell_hazards", h)
sc <- m[, .(n = .N, s = max(sid) - 1L), by = id]
emit("switch_counts", many(lapply(c(2, 3, 5, 8), function(i) {
  sc[n >= i, .(
    competencias = paste(i, "o mas"), levantadores = .N,
    pct_sin_cambios = pct(s == 0), pct_un_cambio = pct(s == 1), pct_dos_cambios = pct(s == 2), pct_tres_o_mas = pct(s >= 3)
  )]
})))
s <- e[sid %in% 2:4 & sl0 == 1, .(
  indices = .N, pct_sin_torneo_24m = pct(!again), reaparecen = sum(again),
  pct_vuelve_al_regimen_anterior = pct(sw)
), by = .(cambio_numero = sid - 1L, untested)][order(cambio_numero, -untested)]
s[, sentido := paste("entra a", reg(untested))][, untested := NULL]
emit("second_transitions", s)
dy <- m[k >= 2L, .(Name, Federation, year,
  y = 100 * untested, lag_u = prev_untested, hist_u = (n_u_before - prev_untested) / (k - 1),
  female = as.integer(Sex == "F"), age_g = fcase(is.na(Age), "sin dato", Age < 24, "<24", Age < 40, "24-39", default = "40+"),
  lvl = prev_TotalKg / 100, gap_y = as.integer(Date - prev_Date) / 365.25, kbin_f = paste0("k", pmin(k, 10))
)]
dir.create(file.path(work, "output", "samples"), showWarnings = FALSE, recursive = TRUE)
fwrite(dy, file.path(work, "output", "samples", "dyn_panel.csv"))
Sys.setenv(PIC_ROOT = normalizePath(work, winslash = "/"))
source("code/13_dynamic.R", local = new.env(parent = globalenv()), encoding = "UTF-8")
stopifnot(file.copy(file.path(work, "output", "ladders_dynamic.csv"), out, overwrite = TRUE))
first_year <- p[!duplicated(id), year]
decomp <- function(d, label) {
  a <- d[, .(n = .N, t = sum(1 - untested)), keyby = .(year, id)]
  share <- function(x) sum(x$t) / max(1, sum(x$n))
  many(lapply(sort(unique(a$year))[-1], function(i) {
    A <- a[year == i - 1]
    B <- a[year == i]
    if (!nrow(A)) {
      return(NULL)
    }
    C <- A[id %in% B$id]
    D <- B[id %in% A$id]
    stopifnot(identical(C$id, D$id))
    X <- A[!id %in% B$id]
    E <- B[!id %in% A$id]
    new <- E[first_year[id] == i]
    other <- E[first_year[id] != i]
    w0 <- C$n / sum(C$n)
    w1 <- D$n / sum(D$n)
    s0 <- C$t / C$n
    s1 <- D$t / D$n
    term <- function(x) sum(x$n) / sum(B$n) * (share(x) - share(D))
    data.table(
      ambito = label, anio = i, participacion_con_controles = 100 * share(B), cambio = 100 * (share(B) - share(A)),
      cambios_de_quienes_siguen = 50 * sum((w0 + w1) * (s1 - s0)), repeso_de_quienes_siguen = 50 * sum((w1 - w0) * (s1 + s0)),
      debutantes = 100 * term(new), otros_ingresos = 100 * term(other), salidas = 100 * sum(X$n) / sum(A$n) * (share(C) - share(X)),
      entradas_n = sum(B$n), pct_entradas_debutantes = 100 * sum(new$n) / sum(B$n),
      pct_con_controles_debutantes = 100 * share(new), pct_con_controles_quienes_siguen = 100 * share(D)
    )
  }))
}
us <- p[fed_mixed == TRUE & MeetCountry == "USA" & year >= 2015]
lab <- "federaciones mixtas de EE. UU."
dc <- many(list(decomp(us, lab), decomp(us[Federation == "USPA"], "USPA"), decomp(us[Federation != "USPA"], paste(lab, "sin USPA"))))
dc[, residuo := cambio - cambios_de_quienes_siguen - repeso_de_quienes_siguen - debutantes - otros_ingresos - salidas]
stopifnot(max(abs(dc$residuo)) < 1e-10)
emit("decomp_tested_share", dc)
# pandas stores these three group summaries as float32 and writes the
# shortest decimal that round-trips to the same float32 value.
single <- function(x) readBin(writeBin(as.double(x), raw(), size = 4), "double", length(x), size = 4)
shortest <- function(x) {
  y <- single(x)
  for (d in 9:1) {
    z <- signif(single(x), d)
    ok <- single(z) == single(x)
    y[ok] <- z[ok]
  }
  y
}
q90 <- function(x) {
  x <- sort(x)
  h <- .9 * (length(x) - 1)
  j <- floor(h) + 1L
  if (j == length(x)) {
    return(x[j])
  }
  x[j] + (x[j + 1L] - x[j]) * (h - floor(h))
}
sb <- us[is.finite(Dots), .(n = .N, media = single(sum(Dots)) / .N, p50 = median(Dots), p90 = q90(Dots)), keyby = .(year, regimen = reg(untested))]
for (j in c("media", "p50", "p90")) set(sb, j = j, value = shortest(sb[[j]]))
emit("strength_by_regime_year", sb)
f <- us[k == 0 & year >= 2016 & is.finite(Dots)]
f[, q := as.integer(cut(Dots, unique(quantile(Dots, 0:5 / 5)), include.lowest = TRUE)), by = .(Sex, year)]
f[, periodo := fcase(year <= 2018, "2016-2018", year <= 2022, "2019-2022", default = "2023-2026")]
emit("first_meet_regime_by_strength", f[!is.na(q), .(debutantes = .N, pct_sin_controles = pct(untested)), keyby = .(periodo, q)])
# Choice sets by federation
fy <- p[, .(rate = mean(untested)), by = .(Federation, year)]
m[fy, on = .(Federation, year), both := i.rate > 0 & i.rate < 1]
first <- m[k == 0L]
emit("choice_set_audit", data.table(
  concepto = c(
    "competencias de la muestra principal en federacion-anio con los dos regimenes (%)",
    "competencias sin controles en federacion-anio sin inscripciones con controles (% de las sin controles)",
    "levantadores cuya primera competencia fue sin controles en federacion-anio sin inscripciones con controles",
    "de ellos, en la federacion mas grande", "levantadores de la muestra principal",
    "primer anio con inscripciones con controles en la federacion mas grande"
  ),
  valor = c(pct(m$both), m[untested == 1, pct(!both)], first[untested == 1 & !both, .N], first[untested == 1 & !both & Federation == "USPA", .N], nrow(first), fy[Federation == "USPA" & rate < 1, min(year)])
))
choice <- function(z, lab) {
  v <- tests(z, lab)[prueba == "cuatro competencias"][1:4, .(ambito, n, pct_persistente = pct, log_odds, ee = ee_log_odds, razon_de_odds)]
  v[, grupo := c("empieza sin controles", "empieza con controles", "dependencia del ultimo regimen (gamma)", "deriva comun (delta)")]
  v[3, ":="(ic_bajo = exp(log_odds - 1.96 * ee), ic_alto = exp(log_odds + 1.96 * ee))]
  v
}
both4 <- m[k < 4, .(keep = all(both) & .N == 4), by = id][keep == TRUE, id]
emit("choice_set_seqtest", many(list(
  choice(u, "misma federacion, todas las secuencias (como en el manuscrito)"),
  choice(u[id %in% both4], "misma federacion, las cuatro competencias en federacion-anio con los dos regimenes")
)))
annual <- function(x, label) {
  v <- x[, .(serie = label, n = .N, pct_con_controles = pct(untested == 0)), keyby = year]
  v[, margin := 1.96 * sqrt(pct_con_controles * (100 - pct_con_controles) / n)]
  v[, ":="(lo = pct_con_controles - margin, hi = pct_con_controles + margin, margin = NULL)]
  v
}
emit("tested_share_no_uspa", annual(p[fed_mixed == TRUE & MeetCountry == "USA" & Federation != "USPA"], "Sin la federacion mas grande"))
# Entry and participation by strength
eligible <- p[Date <= max(Date) - 730L]
eligible[, again := !is.na(next_k) & as.integer(next_Date - Date) <= 730]
trans <- function(d, lab) {
  d[, .(
    muestra = lab, n = .N, pct_T = pct(again & next_untested == 0), pct_U = pct(again & next_untested == 1),
    pct_ninguna = pct(!again)
  ), keyby = .(origen = ifelse(untested == 1, "desde U", "desde T"))]
}
emit("transitions_24m", many(list(
  trans(eligible, "panel completo"), trans(eligible[fed_mixed == TRUE], "federaciones mixtas"),
  trans(eligible[in_main == TRUE], "muestra principal")
)))
sec <- eligible[in_main == TRUE & k == 1 & prev_k == 0]
sec[, obs := again & next_k == 2]
s <- sec[, .(n = .N, con_tercera = sum(obs), pct_tercera = pct(obs), pct_U_en_tercera = pct(next_untested[obs])),
  keyby = .(sec = paste0(ifelse(prev_untested, "U", "T"), ifelse(untested, "U", "T")))
]
s[, ee := sqrt(pct_U_en_tercera * (100 - pct_U_en_tercera) / con_tercera)]
emit("sequence_test", s)
usa <- p[MeetCountry == "USA" & !is.na(Dots)]
decile <- function(x) {
  breaks <- unique(quantile(x, 0:10 / 10))
  if (length(breaks) == 1L) {
    return(rep(NA_integer_, length(x)))
  }
  as.integer(cut(x, breaks, include.lowest = TRUE))
}
usa[, dec := decile(Dots), by = .(Sex, year)]
usa[, per := cut(year, c(2009, 2013, 2017, 2021, 2026), labels = c("2010-13", "2014-17", "2018-21", "2022-26"))]
covg <- usa[, .(value = round(100 * (1 - mean(untested)), 1)), by = .(per, dec)]
covg <- dcast(covg[!is.na(dec)], per ~ dec, value.var = "value")
setnames(covg, as.character(1:10), paste0(1:10, ".0"))
emit("coverage_by_strength", covg)
mx <- usa[fed_mixed == TRUE]
mx[, dec := decile(Dots), by = .(Sex, year)]
allus <- p[fed_mixed == TRUE & MeetCountry == "USA"]
totals <- many(list(
  annual(allus, "Todas las participaciones"), annual(allus[k == 0], "Primera competencia del levantador"),
  annual(mx[dec == 10], "Decil superior de fuerza")
))
emit("tested_share_mixed_us", totals[order(year)])
ent <- as.data.table(dbGetQuery(db, paste(
  "SELECT Federation,tested,valid_total,dq,dd,guest FROM read_parquet(",
  dbQuoteString(db, file.path(src, "entries.parquet")), ") WHERE Equipment='Raw' AND Date >= '2010-01-01'"
)))
au <- ent[Federation %chin% unique(p[fed_mixed == TRUE, Federation]), .(
  inscripciones = .N, pct_total_valido = pct(valid_total),
  pct_dq = pct(dq), pct_dd = pct(dd), pct_invitado = pct(guest)
), keyby = tested]
au[, index := reg(1 - tested)][, tested := NULL]
emit("audit_valid_totals", au)
sw <- m[dir_main == "T->U" & et_main == 0]
emit("audit_counts", data.table(concepto = c(
  "T->U con 1 competencia previa", "T->U con 2", "T->U con 3 o mas", "pct intentos USPA",
  "pct intentos resto", "pct T->U en USPA", "pct T->U en EE. UU."
), valor = c(
  sw[swk_main == 1, .N], sw[swk_main == 2, .N], sw[swk_main >= 3, .N],
  sw[Federation == "USPA", pct(openers)], sw[Federation != "USPA", pct(openers)], pct(sw$Federation == "USPA"), pct(sw$MeetCountry == "USA")
)))
# Power calculations for the proposed experiment
pairs <- p[prev_Federation == Federation & Date > prev_Date & !is.na(TotalKg) & !is.na(prev_TotalKg)]
p0 <- pairs[dir_main == "T->U" & et_main == 0 & prev_untested == 0 & untested == 1 & Date <= max(pairs$Date) - 730L &
  !is.na(next_k) & as.integer(next_Date - Date) <= 730, mean(next_untested)]
experiment <- CJ(d = c(.05, .075, .10, .15), potencia = c(.8, .9))
experiment[, ":="(p1 = p0 + d, z2 = (qnorm(.975) + qnorm(potencia))^2)]
emit("power_experiment", experiment[, .(
  diferencia_pp = d * 100, potencia, tasa_base = 100 * p0,
  por_brazo = ceiling(z2 * (p0 * (1 - p0) + p1 * (1 - p1)) / d^2), por_celda_interaccion = ceiling(z2 * (3 * p0 * (1 - p0) + p1 * (1 - p1)) / d^2)
)])
