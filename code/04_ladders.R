# 04_ladders.R - escaleras de cuatro columnas de los modelos centrales (ninguna columna esta elegida como principal)
# Entradas: output/samples/*.csv (03_prepare_ladders.py)   Salida: output/ladders.csv
# Resultado en puntos porcentuales (0/100). Exposiciones en multiplos de 10 kg.
# Columnas: (1) sin ajustar; (2) + controles (sexo, grupo de edad, total previo en 100 kg, numero de competencia,
#   anios desde la competencia previa, cambio del log del peso corporal); (3) + efectos fijos de federacion;
#   (4) + efectos fijos de anio de la competencia indice. Sin interacciones de efectos fijos.
# Inferencia (provisional): errores robustos cuando hay una fila por levantador (d1, d2) y agrupados por levantador
#   cuando hay varias (d3, d4). La misma muestra en las cuatro columnas (fixef.rm = "none").
suppressPackageStartupMessages({library(fixest); library(dplyr); library(readr)}); setFixest_notes(FALSE)
ROOT <- Sys.getenv("PIC_ROOT"); S <- file.path(ROOT, "output", "samples")
rd <- function(f) read_csv(file.path(S, f), show_col_types = FALSE, guess_max = 100000) %>% filter(elig)
d1 <- rd("d1_tu.csv"); d2 <- rd("d2_ut.csv"); d3 <- rd("d3_tt.csv"); d4 <- rd("d4_uu.csv")
ctrl <- "female + age_g + lvl + kbin_f + gap_y + dlbw"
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
a1 <- d1 %>% filter(again == 1); a2 <- d2 %>% filter(again == 1); a3 <- d3 %>% filter(again == 1); a4 <- d4 %>% filter(again == 1)
res <- bind_rows(
  ladder(a1, "leave", "antic10 + unexp10", "L1 T->U: vuelve a controles; anticipado e inesperado (tres intentos)"),
  ladder(a1, "leave", "antic_s10 + unexp_s10", "L1s T->U: vuelve a controles; solo intento de sentadilla"),
  ladder(a1, "leave", "res10", "L1r T->U: vuelve a controles; realizado neto de trayectoria"),
  ladder(a1, "leave", "antic10_pos + antic10_neg + unexp10_pos + unexp10_neg", "L2 T->U: vuelve a controles; partes positiva y negativa"),
  ladder(a2, "leave", "antic10 + unexp10", "L3c U->T: vuelve a sin controles"),
  ladder(a3, "leave", "antic10 + unexp10", "L3a T->T: siguiente sin controles", clus = TRUE),
  ladder(a4, "leave", "antic10 + unexp10", "L3b U->U: siguiente con controles", clus = TRUE),
  ladder(d1, "none", "antic10 + unexp10", "L5 T->U: sin competencia en 24 meses"),
  ladder(d2, "none", "antic10 + unexp10", "L5c U->T: sin competencia en 24 meses"),
  ladder(d3, "none", "antic10 + unexp10", "L5a T->T: sin competencia en 24 meses", clus = TRUE),
  ladder(d4, "none", "antic10 + unexp10", "L5b U->U: sin competencia en 24 meses", clus = TRUE))
# permanencia en competencia con partes positiva y negativa, las cuatro muestras juntas (el tipo de indice entra como control)
pool <- rd("pool.csv"); ctrl0 <- ctrl; ctrl <- paste(ctrl0, "+ tipo")
res <- bind_rows(res, ladder(pool, "none", "antic10_pos + antic10_neg + unexp10_pos + unexp10_neg", "L6 todas: sin competencia en 24 meses; partes positiva y negativa", clus = TRUE))
ctrl <- ctrl0
# entrada: siguiente competencia sin controles segun el nivel de fuerza (Dots en multiplos de 50 puntos); sin total previo entre los controles
d5 <- rd("d5_entry.csv") %>% filter(k >= 1) %>% mutate(lvl = 0, gap_y = 0, dlbw = 0)   # desde la segunda competencia: la muestra exige dos competencias en la primera federacion; ctrl <- "female + age_g + kbin_f"
res <- bind_rows(res, ladder(d5 %>% filter(again == 1), "leave", "dots50", "L4 entrada: siguiente sin controles segun nivel de fuerza", clus = TRUE),
                 ladder(d5, "none", "dots50", "L4n entrada: sin competencia en 24 meses segun nivel de fuerza", clus = TRUE))
ctrl <- ctrl0
write_csv(res, file.path(ROOT, "output", "ladders.csv"))
# prueba de simetria en L2: pendiente de la parte positiva igual a la de la negativa (Wald), por columna
sym <- list()
dd <- a1[complete.cases(a1[, c("leave", "antic10", "unexp10", "lvl", "gap_y", "dlbw")]), ]
x <- "antic10_pos + antic10_neg + unexp10_pos + unexp10_neg"
f <- c(sprintf("leave ~ %s", x), sprintf("leave ~ %s + %s", x, ctrl), sprintf("leave ~ %s + %s | Federation", x, ctrl), sprintf("leave ~ %s + %s | Federation + year", x, ctrl))
for (j in 1:4) {
  m <- feols(as.formula(f[j]), data = dd, vcov = "hetero", fixef.rm = "none"); b <- coef(m); V <- vcov(m)
  for (c in c("antic10", "unexp10")) {
    p_ <- paste0(c, "_pos"); n_ <- paste0(c, "_neg"); dif <- b[p_] - b[n_]; se <- sqrt(V[p_, p_] + V[n_, n_] - 2 * V[p_, n_])
    sym[[length(sym) + 1]] <- tibble(componente = c, spec = j, dif_pos_menos_neg = dif, se = se, p = 2 * pnorm(-abs(dif / se)))
  }
}
write_csv(bind_rows(sym), file.path(ROOT, "output", "ladder_symmetry.csv"))
