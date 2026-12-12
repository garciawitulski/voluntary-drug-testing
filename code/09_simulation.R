# Dynamic logit with a normally distributed lifter effect.
u <- loadobj("first_five")
s4 <- as.matrix(na.omit(u[, 2:5, with = FALSE]))
cnt <- tabulate(1 + drop(s4 %*% c(8, 4, 2, 1)), 16)
n <- sum(cnt)
# Golub-Welsch quadrature for a standard normal mixing distribution
J <- matrix(0, 41, 41)
J[cbind(1:40, 2:41)] <- sqrt(1:40)
Q <- eigen(J + t(J), symmetric = TRUE)
nodes <- Q$values
weights <- Q$vectors[1, ]^2
grid <- function(k) as.matrix(expand.grid(rep(list(0:1), k))[, k:1])
seq4 <- grid(4)
seq5 <- grid(5)
prob <- function(q, s = seq4) {
  th <- q[1] + exp(q[2]) * nodes
  a <- plogis(q[5] + q[6] * th)
  b <- rbind(1 - a, a)[s[, 1] + 1L, , drop = FALSE]
  for (t in 2:ncol(s)) {
    v <- plogis(th + q[4] * (t - 2))
    w <- plogis(th + q[3] + q[4] * (t - 2))
    b <- b * rbind(1 - v, v, 1 - w, w)[1L + 2 * s[, t - 1] + s[, t], , drop = FALSE]
  }
  drop(b %*% weights)
}
fit <- function(q, freq = cnt, iter = 2000) {
  optim(q, function(z) -sum(freq * log(pmax(prob(z), 1e-300))),
    method = "BFGS",
    control = list(maxit = iter, reltol = 1e-14, ndeps = rep(1e-5, 6))
  )
}
starts <- list(c(0, .5, .5, 0, 0, 1), c(.5, 1, .3, -.2, .5, .8), c(-.5, .2, 1, 0, 0, 1.2))
fits <- lapply(starts, fit)
best <- fits[[which.min(sapply(fits, function(x) x$value))]]
q <- best$par
pr <- prob(q)
stopifnot(best$convergence == 0, abs(sum(pr) - 1) < 1e-12)
print(c(q, n, -best$value))
emit("sim_model_fit", data.table(
  secuencia = apply(seq4, 1, function(s) paste(c("T", "U")[1 + s], collapse = "")),
  observada_pct = 100 * cnt / n, ajustada_pct = 100 * pr
))
set.seed(20261211)
draws <- rmultinom(200, n, pr)
bs <- vapply(1:ncol(draws), function(i) {
  a <- fit(q, draws[, i], 500)
  stopifnot(a$convergence == 0)
  a$par
}, numeric(6))
sat <- sum(cnt[cnt > 0] * log(cnt[cnt > 0] / n))
pp <- data.table(
  parametro = c("mu", "log_sigma", "gamma", "delta", "kappa", "lambda", "sigma", "razon_de_odds_gamma"),
  estimacion = c(q, exp(q[2:3])), ee = apply(rbind(bs, exp(bs[2:3, ])), 1, sd), levantadores = n, log_verosimilitud = -best$value,
  desvio_respecto_del_saturado = 2 * (sat + best$value), gl = 9
)
emit("sim_model_params", pp)
s5 <- as.matrix(na.omit(u[, 2:6, with = FALSE]))
p5 <- prob(q, seq5)
val <- many(lapply(0:1, function(last) {
  many(lapply(0:4, function(number) {
    a <- s5[, 4] == last & rowSums(s5[, 1:4]) == number
    if (sum(a) < 30) {
      return(NULL)
    }
    b <- seq5[, 4] == last & rowSums(seq5[, 1:4]) == number
    data.table(
      cuarta = if (last) "sin controles" else "con controles", sin_controles_en_las_cuatro = number, n = sum(a),
      observada_pct = pct(s5[a, 5]), predicha_pct = 100 * sum(p5[b & seq5[, 5] == 1]) / sum(p5[b])
    )
  }))
}))
val[, error_abs := abs(observada_pct - predicha_pct)]
emit("sim_validation", val)
set.seed(20261211)
N <- 200000L
Z <- rnorm(N)
U <- matrix(runif(N * 8), N)
sim <- function(par) {
  th <- par[1] + exp(par[2]) * Z
  first <- y <- U[, 1] < plogis(par[5] + par[6] * th)
  changes <- integer(N)
  for (i in 2:8) {
    nxt <- U[, i] < plogis(th + par[3] * y + par[4] * min(i - 2, 2))
    changes <- changes + (nxt != y)
    y <- nxt
  }
  data.table(
    pct_sin_controles_primera = pct(first), pct_sin_controles_octava = pct(y),
    pct_mismo_regimen_siempre = pct(changes == 0), pct_siempre_sin_controles = pct(first & changes == 0),
    pct_siempre_con_controles = pct(!first & changes == 0), cambios_promedio = mean(changes),
    pct_cambia_entre_competencias = 100 * mean(changes) / 7, corr_primera_octava = cor(first, y)
  )
}
target <- function(rate) {
  mu <- uniroot(function(a) sum(weights * plogis(q[5] + q[6] * (a + exp(q[2]) * nodes))) - rate, q[1] + c(-12, 12), tol = 1e-13)$root
  replace(q, 1, mu)
}
pars <- list(
  q, replace(q, 3, 0), replace(q, 3, 2 * q[3]), replace(q, 3, .84), replace(q, 2, q[2] + log(.5)),
  replace(q, 2, log(.001)), replace(q, 4, 0), target(.36), target(.78)
)
sc <- many(lapply(pars, sim))
sc[, escenario := c(
  "Modelo ajustado", "Sin dependencia del regimen previo (gamma = 0)",
  "Dependencia del regimen previo duplicada", "Dependencia como en cualquier federacion (gamma = 0.84)",
  "Mitad de heterogeneidad individual (sigma a la mitad)", "Sin heterogeneidad individual (sigma casi cero)",
  "Sin deriva comun (delta = 0)", "Debut con controles mas frecuente: 36% debuta sin controles",
  "Debut con controles menos frecuente: 78% debuta sin controles"
)]
emit("sim_scenarios", sc)
