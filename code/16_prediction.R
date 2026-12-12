# Logistic models, reinforcement learning, calibration and cluster bootstrap.
ix <- loadobj("prediction_ix")
feds <- loadobj("feds")
F1 <- "cur_u"
F2 <- c(F1, "prev_u", "hist_u", "ln_n", "female", "age_lt24", "age_40p", "age_miss", "lvl", "dots", "gap_y", "dlbw", "sup", "sup_miss", "usa")
F3 <- c(F2, "res", "antic", "unexp", "op_miss", "res_x_u", "antic_x_u", "unexp_x_u")
logloss <- function(y, p) -mean(ifelse(y == 1, log(pmax(p, .Machine$double.eps)), log1p(-pmin(p, 1 - .Machine$double.eps))))
logit <- function(X, y, C = 1e4) {
  n <- length(y)
  X <- cbind(X, 1)
  l2 <- c(rep(1 / C, ncol(X) - 1), 0)
  loss <- function(b) {
    t <- drop(X %*% b)
    (sum(pmax(t, 0) - t * y + log1p(exp(-abs(t)))) + .5 * sum(b * b * l2)) / n
  }
  grad <- function(b) (drop(crossprod(X, plogis(drop(X %*% b)) - y)) + b * l2) / n
  opt <- optim(numeric(ncol(X)), loss, grad, method = "L-BFGS-B", control = list(lmm = 10, pgtol = 1e-4, factr = 64, maxit = 5000))
  stopifnot(opt$convergence == 0)
  opt$par
}
auc <- function(y, p) (mean(frank(p, ties.method = "average")[y == 1]) - (sum(y) + 1) / 2) / sum(y == 0)
metrics <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  cal <- logit(matrix(qlogis(p)), y, 1e6)
  data.table(
    auc = auc(y, p), brier = mean((p - y)^2), logloss = logloss(y, p), media_predicha = mean(p), media_observada = mean(y),
    cal_pendiente = cal[1], cal_ordenada = cal[2]
  )
}
grid <- c(0, .1, .25, .5, .75, 1)
rates <- CJ(ap = grid, an = grid)
z <- loadobj("perf0")
# Update only the value of the current regime. The input is in lifter-meet order.
rl <- function(ap, an) {
  reward <- pmin(6, pmax(-6, z$res))
  u <- ix$cur_u + 1
  g <- ix$id
  dv <- numeric(length(g))
  for (i in seq_along(g)) {
    if (i == 1 || g[i] != g[i - 1]) v <- c(0, 0)
    j <- u[i]
    e <- reward[i] - v[j]
    v[j] <- v[j] + if (e > 0) ap * e else an * e
    dv[i] <- v[2] - v[1]
  }
  dv
}
dvs <- vapply(seq_len(nrow(rates)), function(i) rl(rates$ap[i], rates$an[i]), numeric(nrow(ix)))
M <- G <- C <- BT <- CAL <- AGG <- list()
for (i in 0:(length(feds) + 2)) {
  j <- if (i < 2) "0" else if (i == length(feds) + 2) "USA" else as.character(i - 1)
  scheme <- if (i == 0) "temporal estricto (indices hasta 2018)" else if (i == 1) "temporal fijado de antemano (indices hasta 2020)" else if (j == "USA") "entrenamiento EE. UU., prueba resto de los paises" else paste("sin la federacion", feds[i - 1])
  message(scheme)
  dat <- cbind(ix[, ..F2], loadobj(paste0("perf", j)))
  training <- if (i < 2) ix$year <= 2018 + 2 * i else if (j == "USA") ix$usa == 1 else ix$Federation != feds[i - 1]
  testing <- if (i < 2) ix$year >= 2021 else !training
  for (target in c("y_u", "y_none", if (i < 2) "y_ret")) {
    y <- ix[[target]]
    ok <- ix$elig & is.finite(y)
    tr <- which(training & ok)
    te <- which(testing & ok)
    ytr <- y[tr]
    yte <- y[te]
    X <- as.matrix(dat[, ..F3])
    for (k in which(colSums(is.na(X)) > 0)) X[is.na(X[, k]), k] <- median(X[tr, k], na.rm = TRUE)
    center <- colMeans(X[tr, , drop = FALSE])
    X <- sweep(X, 2, center)
    scale <- sqrt(colMeans(X[tr, , drop = FALSE]^2))
    scale[scale < 1e-12] <- 1
    X <- sweep(X, 2, scale, "/")
    preds <- list(M0 = rep(mean(ytr), length(te)))
    impact <- list()
    for (m in c("M1", "M2", "M3")) {
      f <- switch(m,
        M1 = F1,
        M2 = F2,
        M3 = F3
      )
      b <- logit(X[tr, f, drop = FALSE], ytr)
      test <- X[te, f, drop = FALSE]
      preds[[m]] <- plogis(drop(cbind(test, 1) %*% b))
      if (m == "M3") {
        if (i < 2) C[[length(C) + 1]] <- data.table(esquema = scheme, objetivo = target, variable = f, coef_estandarizado = head(b, -1))
        q <- setdiff(f, c(F2, "op_miss"))
        test[, q] <- matrix(-center[q] / scale[q], nrow(test), length(q), byrow = TRUE)
        impact[[m]] <- 100 * abs(preds[[m]] - plogis(drop(cbind(test, 1) %*% b)))
      }
    }
    preds$M4 <- loadobj(paste0("boost", i, "_", target))
    if (i < 2) {
      ll <- numeric(ncol(dvs))
      for (k in seq_along(ll)) {
        v <- dvs[, k]
        mu <- mean(v[tr])
        s <- sqrt(mean((v[tr] - mu)^2))
        if (s == 0) s <- 1
        v <- (v - mu) / s
        train <- cbind(X[tr, F2], v[tr])
        b <- logit(train, ytr)
        ll[k] <- -length(ytr) * logloss(ytr, plogis(drop(cbind(train, 1) %*% b)))
        if (k == 1 || ll[k] > ll[best]) {
          best <- k
          preds$M5 <- plogis(drop(cbind(X[te, F2], v[te], 1) %*% b))
          impact$M5 <- 100 * abs(preds$M5 - plogis(drop(cbind(X[te, F2], -mu / s, 1) %*% b)))
        }
      }
      G[[length(G) + 1]] <- data.table(esquema = scheme, objetivo = target, alfa_pos = rates$ap, alfa_neg = rates$an, loglik_entrenamiento = ll)
    }
    for (m in names(preds)) {
      r <- metrics(yte, preds[[m]])
      r[, ":="(esquema = scheme, objetivo = target, modelo = m, n_entrenamiento = length(tr), n_prueba = length(te))]
      if (m == "M5") r[, ":="(alfa_pos = rates$ap[best], alfa_neg = rates$an[best])]
      if (m %in% names(impact)) r[, ":="(cambio_abs_medio_pp = mean(impact[[m]]), cambio_abs_p90_pp = quantile(impact[[m]], .9))]
      M[[length(M) + 1]] <- r
    }
    if (i == 0) {
      yr <- ix$year[te]
      if (target == "y_u") {
        AGG[[1]] <- data.table(anio = yr, yte, preds$M1, preds$M2, preds$M3)[, .(
          n = .N, observada = 100 * mean(yte),
          predicha_M1 = 100 * mean(V3), predicha_M2 = 100 * mean(V4), predicha_M3 = 100 * mean(V5)
        ), keyby = anio]
      }
      for (m in c("M2", "M3")) {
        ph <- preds[[m]]
        q <- as.integer(cut(ph, unique(quantile(ph, 0:10 / 10)), include.lowest = TRUE))
        CAL[[length(CAL) + 1]] <- data.table(ph, yte, decil = q)[, .(objetivo = target, modelo = m, n = .N, predicha = mean(ph), observada = mean(yte)), keyby = decil]
      }
      # Weighted Mann-Whitney representation avoids re-sorting each resample.
      g <- match(ix$id[te], sort(unique(ix$id[te])))
      n <- max(g)
      set.seed(20261211)
      W <- rmultinom(300, n, rep(1, n))
      ordered <- lapply(preds[-1], function(p) {
        o <- order(p)
        list(o = o, k = match(p[o], unique(p[o])))
      })
      err <- sapply(preds, function(p) (p - yte)^2)
      bt <- t(vapply(1:300, function(b) {
        w <- W[g, b]
        aa <- vapply(ordered, function(r) {
          u <- r$o
          tot <- rowsum(cbind(w[u] * yte[u], w[u] * (1 - yte[u])), r$k, reorder = FALSE)
          sum(tot[, 1] * (cumsum(tot[, 2]) - .5 * tot[, 2])) / prod(colSums(tot))
        }, numeric(1))
        bb <- drop(crossprod(w, err)) / sum(w)
        c(aa, bb, aa[3] - aa[2], aa[5] - aa[2], aa[4] - aa[3], bb[4] - bb[3], bb[6] - bb[3])
      }, numeric(16)))
      label <- c(paste0("auc_M", 1:5), paste0("brier_M", 0:5), "auc_M3_menos_M2", "auc_M5_menos_M2", "auc_M4_menos_M3", "brier_M3_menos_M2", "brier_M5_menos_M2")
      BT[[target]] <- data.table(esquema = scheme, objetivo = target, cantidad = label, p2_5 = apply(bt, 2, quantile, .025), p97_5 = apply(bt, 2, quantile, .975), ee = apply(bt, 2, sd))
    }
  }
  if (i == 1 || i == length(feds) + 2) {
    emit("prediction_metrics", many(M))
    emit("prediction_boot", many(BT))
    emit("prediction_coefs", many(C))
    emit("prediction_calibration", many(CAL))
    emit("prediction_aggregate", many(AGG))
    emit("prediction_rl_grid", many(G))
  }
}
