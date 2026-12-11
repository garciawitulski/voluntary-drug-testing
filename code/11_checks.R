# 11_checks.R - chequeos de la etapa B sobre la especificacion elegida (columna 4) y escaleras de las versiones con solo
# el intento de sentadilla
# Entradas: output/samples/stageB_analysis.csv (09_bootstrap.py), output/samples/ref_openers.csv (10_opener_passthrough.py)
# Salidas: output/checks_col4.csv (estimacion y error estandar analitico de cada chequeo), output/ladders_B.csv
#   (escaleras de cuatro columnas nuevas), output/passthrough_ladders.csv (chequeo 1)
# Columna 4: controles (sexo, grupo de edad, total previo, numero de competencia, anios desde la competencia previa,
#   cambio del log del peso corporal), efectos fijos de federacion y de anio. Errores analiticos: robustos con una fila
#   por levantador y agrupados por levantador con varias. Los errores finales del texto salen de 09_bootstrap.py.
suppressPackageStartupMessages({library(fixest); library(dplyr); library(readr)}); setFixest_notes(FALSE)
ROOT <- Sys.getenv("PIC_ROOT"); S <- file.path(ROOT, "output", "samples")
a <- read_csv(file.path(S, "stageB_analysis.csv"), show_col_types = FALSE, guess_max = 200000)
ctrl <- "female + age_g + lvl + kbin_f + gap_y + dlbw"
col4 <- function(d, y, x, id, fe = "Federation + year", vc = "hetero") {
  vars <- all.vars(as.formula(paste("~", x)))
  d <- d[complete.cases(d[, c(y, vars)]), ]
  cc <- c("female", "age_g", "lvl", "kbin_f", "gap_y", "dlbw"); cc <- cc[sapply(cc, function(v) length(unique(d[[v]])) > 1)]   # un control sin variacion en la submuestra no entra
  m <- feols(as.formula(sprintf("%s ~ %s + %s | %s", y, x, paste(cc, collapse = " + "), fe)), data = d, vcov = vc, fixef.rm = "none")
  ct <- as.data.frame(coeftable(m)); ct$term <- rownames(ct)
  ct %>% filter(term %in% vars) %>% transmute(modelo = id, termino = term, estimacion = Estimate, ee_analitico = `Std. Error`, p_analitico = `Pr(>|t|)`, n = nobs(m), media_y = mean(d[[y]]))
}
d1 <- a %>% filter(tipo == "d1_tu"); a1 <- d1 %>% filter(elig, again == 1); au <- "antic10 + unexp10"
chk <- bind_rows(
  col4(a1, "leave", au, "L1"),
  col4(a1 %>% filter(n_t_before >= 2), "leave", au, "C2_dos_o_mas_previos"), col4(a1 %>% filter(n_t_before == 1), "leave", au, "C2_un_previo"),
  col4(a1 %>% filter(Federation == "USPA"), "leave", au, "C3_USPA", fe = "year"), col4(a1 %>% filter(Federation != "USPA"), "leave", au, "C3_resto"),
  col4(a1 %>% filter(Federation != "RPS"), "leave", au, "C3_sin_RPS"),
  # RPS no registra los tres intentos iniciales, asi que no entra en la tabla central; el chequeo sin RPS se hace con el realizado neto
  col4(a1, "leave", "res10", "L1r"), col4(a1 %>% filter(Federation != "RPS"), "leave", "res10", "C3_sin_RPS_realizado_neto"),
  col4(a1, "leave", au, "C4_fed_x_anio", fe = "Federation^year"),
  col4(d1 %>% filter(elig), "stay_all", au, "C5_sigue_sin_controles_todos"), col4(d1 %>% filter(elig), "leave_all", au, "C5_vuelve_a_controles_todos"),
  col4(d1 %>% filter(elig), "none", au, "L5"),
  col4(d1 %>% filter(elig12, again12 == 1), "leave12", au, "C5_12_meses"), col4(d1 %>% filter(elig36, again36 == 1), "leave36", au, "C5_36_meses"),
  col4(d1 %>% filter(elig), "stay_all", "antic_s10 + unexp_s10", "C5_sigue_sin_controles_todos_s"),
  col4(a1, "leave", au, "C6_agrupado_por_torneo", vc = ~meet_id))
write_csv(chk, file.path(ROOT, "output", "checks_col4.csv"))
# ---- escaleras de cuatro columnas para las versiones con solo el intento de sentadilla
ladder <- function(d, y, x, id, clus = FALSE) {
  vars <- all.vars(as.formula(paste("~", x)))
  d <- d[complete.cases(d[, c(y, vars, "lvl", "gap_y", "dlbw")]), ]
  f <- c(sprintf("%s ~ %s", y, x), sprintf("%s ~ %s + %s", y, x, ctrl),
         sprintf("%s ~ %s + %s | Federation", y, x, ctrl), sprintf("%s ~ %s + %s | Federation + year", y, x, ctrl))
  bind_rows(lapply(1:4, function(j) {
    m <- if (clus) feols(as.formula(f[j]), data = d, cluster = ~Name, fixef.rm = "none") else feols(as.formula(f[j]), data = d, vcov = "hetero", fixef.rm = "none")
    ct <- as.data.frame(coeftable(m)); ct$term <- rownames(ct)
    ct %>% filter(term %in% vars) %>% transmute(ladder = id, outcome = y, term, spec = j, estimate = Estimate, se = `Std. Error`, p = `Pr(>|t|)`,
                                                 n = nobs(m), lifters = length(unique(d$Name)), mean_y = mean(d[[y]]))
  }))
}
e <- a %>% filter(elig); g <- function(t) e %>% filter(tipo == t, again == 1); sq <- "antic_s10 + unexp_s10"
lad <- bind_rows(
  ladder(g("d1_tu"), "leave", "antic_s10_pos + antic_s10_neg + unexp_s10_pos + unexp_s10_neg", "L2s"),
  ladder(g("d2_ut"), "leave", sq, "L3c_s"), ladder(g("d3_tt"), "leave", sq, "L3a_s", clus = TRUE), ladder(g("d4_uu"), "leave", sq, "L3b_s", clus = TRUE),
  ladder(e %>% filter(tipo == "d1_tu"), "stay_all", au, "U1 sigue sin controles, sin condicionar"),
  ladder(e %>% filter(tipo == "d1_tu"), "leave_all", au, "U2 vuelve a controles, sin condicionar"),
  ladder(e %>% filter(tipo == "d1_tu"), "stay_all", sq, "U1s sigue sin controles, sin condicionar, solo sentadilla"),
  ladder(e %>% filter(tipo == "d1_tu"), "leave_all", sq, "U2s vuelve a controles, sin condicionar, solo sentadilla"),
  ladder(e %>% filter(tipo == "d1_tu"), "none", sq, "L5s sin torneo en 24 meses, solo sentadilla"))
write_csv(lad, file.path(ROOT, "output", "ladders_B.csv"))
# ---- chequeo 1: traspaso de la sorpresa en sentadilla a los intentos iniciales posteriores (escalera de cuatro columnas)
r <- read_csv(file.path(S, "ref_openers.csv"), show_col_types = FALSE, guess_max = 100000)
ctl1 <- "g_s + I(g_s^2) + female + age_g + lvl + kbin_f + gap_y + dlbw"
pt <- function(d, y, id, clus) {
  f <- c(sprintf("%s ~ sq_sur", y), sprintf("%s ~ sq_sur + %s", y, ctl1), sprintf("%s ~ sq_sur + %s | Federation", y, ctl1), sprintf("%s ~ sq_sur + %s | Federation + year", y, ctl1))
  bind_rows(lapply(1:4, function(j) {
    m <- if (clus) feols(as.formula(f[j]), data = d, cluster = ~Name, fixef.rm = "none") else feols(as.formula(f[j]), data = d, vcov = "hetero", fixef.rm = "none")
    ct <- as.data.frame(coeftable(m))["sq_sur", ]
    tibble(muestra = id, resultado = y, spec = j, traspaso = ct$Estimate, se = ct$`Std. Error`, p = ct$`Pr(>|t|)`, n = nobs(m), lifters = length(unique(d$Name)))
  }))
}
rr <- r %>% filter(grupo == "referencia"); r1 <- r %>% filter(grupo == "primer_sin_controles")
ptl <- bind_rows(pt(rr, "g_bd", "pares de referencia", TRUE), pt(rr, "g_b", "pares de referencia", TRUE), pt(rr, "g_d", "pares de referencia", TRUE),
                 pt(r1, "g_bd", "primer torneo sin controles", FALSE), pt(r1, "g_b", "primer torneo sin controles", FALSE), pt(r1, "g_d", "primer torneo sin controles", FALSE))
write_csv(ptl, file.path(ROOT, "output", "passthrough_ladders.csv"))
cat("chequeo 1, traspaso (columna 4):\n"); print(as.data.frame(ptl %>% filter(spec == 4) %>% mutate(across(c(traspaso, se, p), ~round(., 4)))))
cat("\nchequeos, columna 4 (errores analiticos):\n"); print(as.data.frame(chk %>% mutate(across(c(estimacion, ee_analitico, p_analitico, media_y), ~round(., 3)))))
