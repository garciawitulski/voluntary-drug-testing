# Resample lifters jointly in the two regression stages. Keep the original folds fixed.
library(Matrix)
d <- loadobj("pairs")

ids <- unique(c(d[is_ref == TRUE, Name], d[tipo != "", Name]))
L <- length(ids)
d[, li := match(Name, ids)]
a <- d[tipo != ""]
dates <- as.integer(a$next_Date - a$Date)
end <- loadobj("end_date")
for (w in c(365, 730, 1095)) {
  suf <- switch(as.character(w),
    "365" = "12",
    "730" = "",
    "1095" = "36"
  )
  ret <- !is.na(dates) & dates <= w
  leave_w <- 100 * (a$next_untested != a$untested)
  a[, (paste0(c("elig", "again", "leave"), suf)) := list(Date <= end - w, ret, ifelse(ret, leave_w, NA_real_))]
}
a[, ":="(stay_all = ifelse(again, 100 - leave, 0), leave_all = ifelse(again, leave, 0), none = 100 * !again,
  female = as.numeric(Sex == "F"), kbin_f = paste0("k", kbin))]
# Use sparse design matrices, retaining the reference ordering of dummy levels.
design <- function(x, num, cat, levels = x) {
  m <- cbind(1, as.matrix(x[, ..num]))
  for (j in cat) m <- cbind(m, outer(x[[j]], sort(unique(levels[[j]]))[-1], "=="))
  Matrix(m, sparse = TRUE)
}
foldid <- function(id) {
  g <- match(id, sort(unique(id)))
  w <- tabulate(g)
  f <- integer(length(w))
  n <- integer(5)
  for (i in rev(order(w, method = "radix"))) {
    k <- which.min(n)
    f[i] <- k
    n[k] <- n[k] + w[i]
  }
  f[g]
}
base <- design(d, c("gap_y", "gap_y2", "lvl_F", "lvl_M", "dlbw", "bw_miss"), c("kbin", "sex_age", "Federation", "year"), d[is_ref == TRUE])
grp <- function(extra) {
  use <- if (length(extra)) complete.cases(d[, ..extra]) else rep(TRUE, nrow(d))
  tr <- which(use & d$is_ref)
  ix <- which(d$tipo != "")
  test <- ix[use[ix]]
  fo <- integer(nrow(d))
  fo[tr] <- foldid(d$li[tr])
  x <- if (length(extra)) cbind(base, as.matrix(d[, ..extra])) else base
  s <- sqrt(colMeans(x[tr, ]^2))
  s[s == 0] <- 1
  x <- x %*% Diagonal(x = 1 / s)
  list(
    train = lapply(split(tr, fo[tr]), function(j) list(x = x[j, ], id = d$li[j], y = d$dY[j])),
    test = lapply(split(test, fo[test]), function(j) list(x = x[j, ], r = match(j, ix), fold = fo[j[1]]))
  )
}
gs <- c("g_s", "g_s2")
G <- list(grp(NULL), grp(c(gs, "g_b", "g_b2", "g_d", "g_d2")), grp(gs))
# Exclude empty columns before solving. Use the Moore-Penrose inverse for singular designs.
lsfit_w <- function(H, b) {
  keep <- which(diag(H) > 0)
  z <- H[keep, keep, drop = FALSE]
  ch <- tryCatch(chol(z), error = function(e) NULL)
  if (!is.null(ch) && min(diag(ch)) > 1e-5 * max(diag(ch))) {
    v <- backsolve(ch, forwardsolve(t(ch), b[keep]))
  } else {
    ev <- eigen(z, symmetric = TRUE)
    good <- ev$values > max(ev$values) * 1e-10
    V <- ev$vectors[, good, drop = FALSE]
    v <- V %*% (drop(crossprod(V, b[keep])) / ev$values[good])
  }
  replace(numeric(length(b)), keep, as.numeric(v))
}
predict_group <- function(gr, w, extra) {
  Hs <- lapply(gr$train, function(t) {
    wt <- w[t$id]
    x <- t$x
    cbind(as.matrix(crossprod(x, Diagonal(x = wt) %*% x)), as.numeric(crossprod(x, wt * t$y)))
  })
  H <- Reduce("+", Hs)
  nc <- ncol(H)
  k <- 1:(nc - 1)
  b <- seq_len(ncol(base))
  full <- small <- rep(NA_real_, nrow(a))
  for (te in gr$test) {
    h <- if (te$fold == 0) H else H - Hs[[te$fold]]
    full[te$r] <- as.numeric(te$x %*% lsfit_w(h[, k], h[, nc]))
    if (extra) small[te$r] <- as.numeric(te$x[, b] %*% lsfit_w(h[b, b], h[b, nc]))
  }
  list(full = full, small = small)
}
components <- function(w) {
  t <- predict_group(G[[1]], w, FALSE)
  o <- predict_group(G[[2]], w, TRUE)
  s <- predict_group(G[[3]], w, TRUE)
  cbind(antic = o$full - o$small, unexp = a$dY - o$full, antic_s = s$full - s$small, unexp_s = a$dY - s$full, res = a$dY - t$full) / 10
}
stored <- as.matrix(a[, .(antic, unexp, antic_s, unexp_s, res)]) / 10
exposure <- function(x, kind) {
  if (kind == "res") {
    return(x[, 5, drop = FALSE])
  }
  h <- if (endsWith(kind, "_s")) x[, 3:4] else x[, 1:2]
  if (!startsWith(kind, "pw")) {
    return(h)
  }
  cbind(pmax(h[, 1], 0), pmin(h[, 1], 0), pmax(h[, 2], 0), pmin(h[, 2], 0))
}
specs <- list()
add <- function(id, whichgroup = 1, y = "leave", kind = "au", cond = TRUE, window = "", interact = FALSE) {
  rows <- which(a$tipo %in% c("d1_tu", "d2_ut", "d3_tt", "d4_uu")[whichgroup] & a[[paste0("elig", window)]] &
    cond & is.finite(a[[y]]) & complete.cases(exposure(stored, kind)))
  z <- a[rows]
  z[, fy := paste(Federation, year, sep = "_")]
  mat <- design(z, c("female", "lvl", "gap_y", "dlbw"), c("age_g", "kbin_f", if (length(whichgroup) > 1) "tipo", if (interact) "fy" else c("Federation", "year")))
  lab <- if (kind == "res") "res10" else paste0(c("antic", "unexp"), if (endsWith(kind, "_s")) "_s10" else "10")
  if (startsWith(kind, "pw")) lab <- c(paste0(rep(lab, each = 2), c("_pos", "_neg")), "dif_antic_pos_menos_neg", "dif_unexp_pos_menos_neg")
  specs[[id]] <<- list(
    r = rows, Z = mat, id = z$li, y = z[[y]], kind = kind,
    meta = data.table(modelo = id, termino = lab, n = nrow(z), levantadores = nu(z$li), media_y = mean(z[[y]]), federaciones = nu(z$Federation))
  )
}
add("L1")
add("L1s", kind = "au_s")
add("L1r", kind = "res")
add("L2", kind = "pw")
add("L2s", kind = "pw_s")
for (s in c("", "_s")) for (j in 2:4) add(paste0(c("", "L3c", "L3a", "L3b")[j], s), j, kind = paste0("au", s))
for (j in 1:4) add(c("L5", "L5c", "L5a", "L5b")[j], j, "none")
add("L6", 1:4, "none", "pw")
add("C2_dos_o_mas_previos", cond = a$n_t_before >= 2)
add("C2_un_previo", cond = a$n_t_before == 1)
add("C3_USPA", cond = a$Federation == "USPA")
add("C3_resto", cond = a$Federation != "USPA")
add("C3_sin_RPS", cond = a$Federation != "RPS")
add("C4_fed_x_anio", interact = TRUE)
for (s in c("", "_s")) {
  add(paste0("C5_sigue_sin_controles_todos", s), y = "stay_all", kind = paste0("au", s))
  add(paste0("C5_vuelve_a_controles_todos", s), y = "leave_all", kind = paste0("au", s))
  if (s == "") for (w in c("12", "36")) add(paste0("C5_", w, "_meses"), y = paste0("leave", w), window = w)
}
add("L5_s", y = "none", kind = "au_s")
meta <- many(lapply(specs, "[[", "meta"))
second <- function(sp, x, w) {
  X <- exposure(x[sp$r, , drop = FALSE], sp$kind)
  Z <- sp$Z
  wt <- w[sp$id]
  wy <- wt * sp$y
  ZX <- as.matrix(crossprod(Z, wt * X))
  H <- rbind(cbind(crossprod(X, wt * X), t(ZX)), cbind(ZX, as.matrix(crossprod(Z, Diagonal(x = wt) %*% Z))))
  b <- lsfit_w(H, c(crossprod(X, wy), as.numeric(crossprod(Z, wy))))[1:ncol(X)]
  if (length(b) == 4) c(b, b[1] - b[2], b[3] - b[4]) else b
}
calc <- function(w, x = components(w)) {
  force(x)
  unlist(lapply(specs, second, x = x, w = w), use.names = FALSE)
}
point <- calc(rep(1, L), stored)
print(max(abs(point - calc(rep(1, L)))))
meta[, estimacion := point]
saveobj(meta, "boot_meta")
neff <- function(v, lab) {
  n <- sort(table(v), decreasing = TRUE)
  p <- as.numeric(n) / sum(n)
  data.table(muestra = lab, federaciones = length(n), mayor = names(n)[1], participacion_mayor = 100 * p[1], grupos_efectivos = 1 / sum(p^2))
}
emit("effective_clusters", many(list(neff(a$Federation[specs[[1]]$r], "tabla central (L1)"), neff(d[in_main == TRUE, Federation], "muestra principal, competencias"))))
B <- as.integer(Sys.getenv("PIC_B", "999"))
set.seed(20261211)
weights <- rmultinom(B, L, rep(1, L))
idx <- seq_len(B)
res <- matrix(NA_real_, length(idx), length(point))
start <- proc.time()[3]
for (i in seq_along(idx)) {
  w <- as.numeric(weights[, idx[i]])
  stopifnot(sum(w) == L)
  res[i, ] <- calc(w)
  if (i %% 25 == 0 || i == 1 || i == length(idx)) {
    message(i, " of ", length(idx), " in ", round(proc.time()[3] - start, 2), " s")
    saveobj(list(idx = idx, values = res), "boot1")
  }
}
