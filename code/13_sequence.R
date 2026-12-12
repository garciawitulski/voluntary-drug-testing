# Simulate four successive choices in blocks, sharing the random draws across scenarios.
p <- fread(file.path(out, "sim_model_params.csv"))
q <- setNames(p$estimacion, p$parametro)
gam <- q[["gamma"]]
drift <- q[["delta"]]
sc <- data.table(escenario = c(
  "modelo ajustado", "modelo ajustado sin deriva", "modelo ajustado sin dependencia del ultimo regimen",
  "modelo ajustado con el doble de deriva"
), gamma_verdadero = c(gam, gam, 0, gam), delta_verdadero = c(drift, 0, drift, 2 * drift))
N <- 20000000L
block <- 500000L
set.seed(20261211)
draw <- function(j) if (j == 0) rnorm(block) else runif(block)
tab <- matrix(0, 4, 4)
for (i in 0:(N / block - 1)) {
  th <- q[["mu"]] + q[["sigma"]] * draw(0)
  y1 <- draw(1) < plogis(q[["kappa"]] + q[["lambda"]] * th)
  u <- lapply(2:4, draw)
  for (k in 1:4) {
    g <- sc$gamma_verdadero[k]
    delta <- sc$delta_verdadero[k]
    y2 <- u[[1]] < plogis(th + g * y1)
    y3 <- u[[2]] < plogis(th + g * y2 + delta)
    y4 <- u[[3]] < plogis(th + g * y3 + 2 * delta)
    ok <- y2 != y3 & y1 != y4
    tab[k, ] <- tab[k, ] + tabulate(1 + 2 * y1[ok] + y2[ok], 4)
  }
}

pu <- tab[, 4] / (tab[, 3] + tab[, 4])
pt <- tab[, 1] / (tab[, 1] + tab[, 2])
sc[, ":="(gamma_de_la_prueba = (qlogis(pu) + qlogis(pt)) / 2, deriva_de_la_prueba = (qlogis(pt) - qlogis(pu)) / 2,
  pct_persistente_empieza_sin = 100 * pu, pct_persistente_empieza_con = 100 * pt, en_la_prueba = rowSums(tab), simulados = N)]
sc[, sesgo := gamma_de_la_prueba - gamma_verdadero]
emit("seqtest_montecarlo", sc)
