# Joint draws preserve covariance across models.
meta <- loadobj("boot_meta")
reps <- loadobj("boot1")$values
stopifnot(all(is.finite(reps)), ncol(reps) == nrow(meta))
lab <- paste(meta$modelo, meta$termino, sep = "|")
colnames(reps) <- lab
summarize_draws <- function(rows, draws) {
  z <- copy(rows)
  z[, ":="(ee_bootstrap = apply(draws, 2, sd), p2_5 = apply(draws, 2, quantile, .025),
    p97_5 = apply(draws, 2, quantile, .975), media_replicas = colMeans(draws), replicas = nrow(draws))]
  z[, z := estimacion / ee_bootstrap]
  z[, p_normal := 2 * pnorm(-abs(z))]
  z
}
emit("boot_summary", summarize_draws(meta, reps))
tmp <- list()
contrast <- function(model, term, left, right) {
  i <- match(left, lab)
  j <- match(right, lab)
  stopifnot(!anyNA(c(i, j)))
  z <- copy(meta[i])
  z[, ":="(modelo = model, termino = term, estimacion = estimacion - meta$estimacion[j], a = left, b = right)]
  tmp[[length(tmp) + 1]] <<- summarize_draws(z, matrix(reps[, i] - reps[, j], ncol = 1))
}
for (m in c(
  "L1", "L3a", "L3b", "L3c", "L5", "L5a", "L5b", "L5c", "C3_USPA", "C3_resto", "C5_sigue_sin_controles_todos",
  "C5_vuelve_a_controles_todos", "L1s", "L3a_s", "L3b_s", "L3c_s", "C5_sigue_sin_controles_todos_s", "C5_vuelve_a_controles_todos_s", "L5_s"
)) {
  suf <- if (endsWith(m, "_s") || m == "L1s") "_s10" else "10"
  contrast(m, "dif_antic_menos_unexp", paste0(m, "|antic", suf), paste0(m, "|unexp", suf))
}
for (m in c("L2", "L2s", "L6")) {
  for (side in c("pos", "neg")) {
    suf <- paste0(if (m == "L2s") "_s10_" else "10_", side)
    contrast(m, paste0("dif_antic_menos_unexp_", side), paste0(m, "|antic", suf), paste0(m, "|unexp", suf))
  }
}
other <- c(L3b = "establecido_sin_controles", L3c = "primer_torneo_con_controles", L3a = "con_controles_nunca_sin")
for (m in names(other)) {
  for (t in c("antic10", "unexp10")) {
    contrast(paste0("L1_vs_", m), paste0("dif_", t, "_primer_sin_controles_menos_", other[[m]]), paste0("L1|", t), paste0(m, "|", t))
  }
}
emit("boot_contrasts", many(tmp))
grid <- list()
for (m in c("L2", "L2s")) {
  for (t in c("antic", "unexp")) {
    x <- seq(-40, 40, 2)
    j <- match(paste0(m, "|", t, if (m == "L2s") "_s10_" else "10_", ifelse(x >= 0, "pos", "neg")), lab)
    v <- sweep(reps[, j], 2, x / 10, "*")
    grid[[length(grid) + 1]] <- data.table(
      version = if (m == "L2") "tres intentos" else "solo sentadilla",
      componente = if (t == "antic") "anticipado" else "inesperado", x_kg = x, est = meta$estimacion[j] * x / 10,
      lo = apply(v, 2, quantile, .025), hi = apply(v, 2, quantile, .975)
    )
  }
}
emit("fig_tent", many(grid))
