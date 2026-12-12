# Every performance model is refitted using only the training period or geography.
d <- loadobj("pairs")
p <- loadobj("panel")
supply <- p[, .(sup = mean(untested)), by = .(Federation, year)]
supply[, year := year + 1L]
rm(p)
gc()
pos <- which(d$in_main)
ix <- d[pos]
ix[supply, on = .(Federation, year), sup := i.sup]
ix[, ":="(elig = Date <= loadobj("end_date") - 730L, again = !is.na(next_k) & as.integer(next_Date - Date) <= 730,
  cur_u = as.numeric(untested), prev_u = as.numeric(prev_untested), hist_u = n_u_before / (n_t_before + n_u_before),
  ln_n = log(n_t_before + n_u_before), female = as.numeric(Sex == "F"), age_lt24 = as.numeric(age_g == "<24"),
  age_40p = as.numeric(age_g == "40+"), age_miss = as.numeric(age_g == "sin dato"),
  dots = readBin(writeBin(as.double(Dots / 100), raw(), size = 4), "double", .N, size = 4),
  usa = as.numeric(MeetCountry == "USA"), sup_miss = as.numeric(is.na(sup)))]
ix[, ":="(y_u = ifelse(again, next_untested, NA_real_), y_none = as.numeric(!again),
  y_ret = ifelse(again & tipo == "d1_tu", 1 - next_untested, NA_real_))]
feds <- ix[elig == TRUE & again == TRUE, .N, by = Federation][N >= 200][order(-N), Federation]
saveobj(ix, "prediction_ix")
saveobj(feds, "feds")
fo <- function(id) {
  g <- match(id, sort(unique(id)))
  w <- tabulate(g)
  f <- integer(length(w))
  n <- integer(5)
  for (i in rev(order(w, method = "radix"))) {
    j <- which.min(n)
    f[i] <- j
    n[j] <- n[j] + w[i]
  }
  f[g]
}
fit <- function(X, rows, te) {
  # QR on the active columns. Use SVD for rank deficient folds.
  x <- X[rows, , drop = FALSE]
  y <- d$dY[rows]
  q <- qr(x, tol = 1e-10)
  if (q$rank == ncol(x)) {
    return(drop(X[te, , drop = FALSE] %*% qr.coef(q, y)))
  }
  r <- qr.R(q)
  v <- svd(r)
  ok <- v$d > max(v$d) * max(dim(x)) * .Machine$double.eps
  b <- v$v[, ok, drop = FALSE] %*% (crossprod(v$u[, ok, drop = FALSE], qr.qty(q, y)[seq_len(nrow(r))]) / v$d[ok])
  drop(X[te, q$pivot, drop = FALSE] %*% b)
}
extra <- c("g_s", "g_s2", "g_b", "g_b2", "g_d", "g_d2")
allop <- complete.cases(d[, ..extra])
perf <- function(ref, cross = FALSE) {
  base <- cbind(1, as.matrix(d[, .(gap_y, gap_y2, lvl_F, lvl_M, dlbw, bw_miss)]))
  for (j in c("kbin", "sex_age", "Federation", "year")) {
    base <- cbind(base, outer(d[[j]], sort(unique(d[[j]][ref]))[-1], "=="))
  }
  predict_y <- function(X, use) {
    rows <- which(ref & use)
    pred <- rep(NA_real_, nrow(d))
    te <- which(use & d$in_main & (!ref | !cross))
    pred[te] <- fit(X, rows, te)
    if (cross) {
      folds <- fo(d$id[rows])
      for (j in 1:5) pred[rows[folds == j]] <- fit(X, rows[folds != j], rows[folds == j])
    }
    pred[pos]
  }
  t <- predict_y(base, rep(TRUE, nrow(d)))
  a <- predict_y(cbind(base, as.matrix(d[, ..extra])), allop)
  to <- predict_y(base, allop)
  z <- data.table(res = (ix$dY - t) / 10, antic = (a - to) / 10, unexp = (ix$dY - a) / 10, op_miss = as.numeric(is.na(a)))
  z[op_miss == 1, ":="(antic = 0, unexp = 0)]
  for (k in c("res", "antic", "unexp")) z[, (paste0(k, "_x_u")) := get(k) * ix$cur_u]
  z
}
saveobj(perf(d$is_ref & d$year <= 2020, TRUE), "perf0")
for (i in seq_along(feds)) {
  message(feds[i])
  saveobj(perf(d$is_ref & d$Federation != feds[i]), paste0("perf", i))
}
saveobj(perf(d$is_ref & d$MeetCountry == "USA"), "perfUSA")
