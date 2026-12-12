# History is truncated at the first day of the decision month.
cls <- function(s, w) ifelse(s == "M", findInterval(w, c(59, 66, 74, 83, 93, 105, 120)), findInterval(w, c(47, 52, 57, 63, 69, 76, 84)))
e <- loadobj("panel")[Sex %in% c("M", "F") & TotalKg > 0 & is.finite(BodyweightKg), .(Name, Sex, Federation, Date, meet_id, TotalKg, BodyweightKg, Age, tested = 1L - untested)]
e[, ":="(cls = cls(Sex, BodyweightKg), ageband = fcase(is.na(Age), "missing", Age <= 23.999, "<=23", Age <= 39.999, "24-39", default = ">=40"))]
x <- loadobj("decisions")[forced_fed == 0 & Sex %in% c("M", "F") & is.finite(prev_bw) & is.finite(prev_total)]
x[, ":="(cls = cls(Sex, prev_bw), mon = as.IDate(format(Date, "%Y-%m-01")), P = prev_total, did = .I)]
fees <- unique(c(e$Federation, x$Federation))
for (z in list(e, x)) {
  z[, f := match(Federation, fees) * 2L + (Sex == "F")]
  z[, fc := 10L * f + cls]
  z[, fca := 10L * fc + match(ageband, c("<=23", "24-39", ">=40", "missing"))]
}
ch <- x[, .(year, exp_bin, change = TotalKg - P)]
x[, c("mu", "sdc") := {
  b0 <- exp_bin[1]
  y0 <- year[1]
  vals <- ch[exp_bin == b0 & year < y0, change]
  if (length(vals) < 30) vals <- ch[exp_bin == b0 & year <= y0, change]
  list(mean(vals), sd(vals))
}, by = .(year, exp_bin)]
setorder(e, Date)
# Integer ranks avoid lossy numerical comparisons even for small differences between totals.
allvals <- sort(unique(c(e$TotalKg, x$P)))
base <- length(allvals) + 1
e[, v := as.numeric(match(TotalKg, allvals))]
x[, pv := as.numeric(match(P, allvals))]
div <- e[, .(nd = .N), by = .(Date, tested, meet_id, f, fc)]
records <- e[, .(high = max(TotalKg)), keyby = .(tested, fc, Date)]
records[, high := cummax(high), by = .(tested, fc)]
setkey(records, tested, fc, Date)
x[, prior := mon - 1L]
for (r in 1:0) {
  tag <- if (r) "T" else "U"
  idx <- records[data.table(tested = r, fc = x$fc, Date = x$prior), on = .(tested, fc, Date), roll = Inf, high]
  rec <- pnorm((idx - x$P - x$mu) / x$sdc, lower.tail = FALSE)
  rec[is.na(idx)] <- 1
  ans <- rep(NA_real_, nrow(x))
  field <- ans
  lev <- rep(-1L, nrow(x))
  used <- ans
  rr <- e[tested == r, .(Name, Date, f, fc, fca, v)]
  dv <- div[tested == r]
  for (ii in split(x$did, x$mon)) {
    w <- x$mon[ii[1]]
    a <- rr[Date >= w - 730L & Date < w]
    if (!nrow(a)) next
    ds <- dv[Date >= w - 730L & Date < w]
    fs <- ds[, .(med = median(as.numeric(nd))), by = fc][data.table(fc = x$fc[ii]), on = "fc", med]
    fs2 <- ds[, .(med = median(as.numeric(nd))), by = f][data.table(f = x$f[ii]), on = "f", med]
    field[ii] <- fcoalesce(fs, fs2, as.numeric(median(ds$nd)))
    own <- a[Name %chin% x$Name[ii]]
    for (j in 1:3) {
      ids <- ii[lev[ii] < 0]
      if (!length(ids)) break
      keycol <- c("fca", "fc", "f")[j]
      key <- x[[keycol]][ids]
      v <- x$pv[ids]
      # Count strictly smaller and tied values in each cell, then remove the lifter's own history.
      rk <- a[[keycol]]
      n <- tabulate(rk, nbins = max(c(rk, key)))[key]
      vals <- sort(rk * base + a$v, method = "radix")
      below <- findInterval(key * base, vals)
      lt <- findInterval(key * base + v - 1, vals) - below
      eq <- findInterval(key * base + v, vals) - below - lt
      if (nrow(own)) {
        me <- data.table(Name = x$Name[ids], keyval = key, pv = v, ix = seq_along(ids))
        q <- own[, .(Name, keyval = get(keycol), v)][me, on = .(Name, keyval), nomatch = 0L, allow.cartesian = TRUE]
        if (nrow(q)) {
          u <- q[, .(cnt = .N, less = sum(v < pv), ties = sum(v == pv)), by = ix]
          n[u$ix] <- n[u$ix] - u$cnt
          lt[u$ix] <- lt[u$ix] - u$less
          eq[u$ix] <- eq[u$ix] - u$ties
        }
      }
      ok <- n >= 15
      dst <- ids[ok]
      lev[dst] <- j - 1L
      used[dst] <- n[ok]
      ans[dst] <- (lt[ok] + eq[ok] / 2) / n[ok]
    }
  }
  rec[is.na(ans)] <- NA_real_
  x[, (paste0(c("pct_", "win_", "rec_", "n_", "lvl_", "power_"), tag)) := list(ans, ans^pmax(round(field) - 1, 0), rec, used, lev, pmax(round(field) - 1, 0))]
}
metrics <- c("pct", "win", "rec")
for (i in metrics) {
  delta <- 100 * (x[[paste0(i, "_T")]] - x[[paste0(i, "_U")]])
  x[, (paste0("d_", i, c("", "10"))) := list(delta, delta / 10)]
}
x[, support := !is.na(pct_T) & !is.na(pct_U)]
saveobj(x, "prospects")
m <- x[support == TRUE & main_event == 1]
# For strict win comparisons only, resolve ties between unequal bases before
# rounding the powers to double precision. Dekker split gives the residual
# of a product of two binary64 values, including (1/6)^2 versus 1/36.
residual <- function(x, k) {
  hi <- function(v) {
    a <- v * (2^27 + 1)
    a - (a - v)
  }
  y <- 1
  err <- 0
  xh <- hi(x)
  xl <- x - xh
  for (j in seq_len(k)) {
    yh <- hi(y)
    yl <- y - yh
    prod <- y * x
    err <- err * x + ((((yh * xh - prod) + yh * xl) + yl * xh) + yl * xl)
    y <- prod
  }
  c(value = y, error = err)
}
positive <- m$d_win > 0
for (ii in which(m$d_win == 0 & m$pct_T != m$pct_U & m$win_T > 0 & m$win_T < 1)) {
  u <- residual(m$pct_U[ii], m$power_U[ii])
  t <- residual(m$pct_T[ii], m$power_T[ii])
  positive[ii] <- (t[1] - u[1]) + (t[2] - u[2]) > 0
}
stats <- list()
for (i in metrics) {
  for (tag in c("T", "U")) {
    nm <- paste0(i, "_", tag)
    v <- m[[nm]]
    stats[[nm]] <- data.table(measure = nm, mean = 100 * mean(v), sd = 100 * sd(v))
  }
  v <- m[[paste0("d_", i)]]
  stats[[i]] <- data.table(
    measure = paste0("delta_", i), mean = mean(v), sd = sd(v),
    sd_within_person = sd(v - ave(v, m$Name)), sd_within_event = sd(v - ave(v, m$event_id)), pct_positive = if (i == "win") pct(positive) else pct(v > 0)
  )
}
stats$other <- data.table(
  measure = c(
    "decisions with support (main sample)", "share of main-sample decisions with support",
    "share with own cell (federation x sex x class x age), tested", "share with own cell (federation x sex x class x age), untested"
  ),
  mean = c(nrow(m), 100 * nrow(m) / sum(x$main_event), pct(m$lvl_T == 0), pct(m$lvl_U == 0))
)
emit("e1_summary", many(stats))
m[, bin := as.integer(cut(d_pct, unique(quantile(d_pct, 0:10 / 10)), include.lowest = TRUE)) - 1L]
emit("e1_bins", m[, .(d_pct = mean(d_pct), pct_tested = pct(tested), decisions = .N), keyby = bin])
ms <- drop1s(m, "event_id")
cs <- drop1s(x[support == TRUE & avail_region30 == 1], "Name")
pers <- sub("factor(Sex) + ", "", main, fixed = TRUE)
fes <- list(NULL, NULL, "Name", c("Name", "year"), "event_id")
lad <- comp <- list()
for (i in metrics) {
  term <- paste0("d_", i, "10")
  for (j in 1:5) {
    rhs <- if (j == 1) term else paste(term, "+", if (j %in% 3:4) pers else main)
    a <- model(ms, rhs, fes[[j]])
    z <- est(a, term)
    z[, ":="(measure = i, column = sprintf("(%d)", j), fe = c("none", "none", "person", "person + year", "event")[j], lifters = nu(ms$Name), events = nu(ms$event_id))]
    lad[[length(lad) + 1]] <- z
    if (j %in% 3:4) {
      z <- est(model(cs, rhs, fes[[j]]), term)
      z[, ":="(measure = i, fe = paste(fes[[j]], collapse = " + "), lifters = nu(cs$Name))]
      comp[[length(comp) + 1]] <- z
    }
  }
}
lad <- many(lad)
emit("e1_ladder", lad)
res <- lad[column == "(5)"][, p_holm := p.adjust(p, "holm")]
emit("e1_main", res)
print(res)
emit("e1_complement", many(comp))
