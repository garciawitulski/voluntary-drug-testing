# 01_who_opts_out.R - who opts out of drug testing among lifters who start competing under testing
# (Table 3, Figure 2 and Appendix Tables C.7 and C.8).
#
# Population. Lifters whose first full-power appearance in the release, in any equipment category and whatever its
# result, is on or after 1 January 2010; every entry of that day is in a division flagged as tested; the lifter has a
# Raw entry with a valid total that day; and the federation of that Raw entry runs both regimes (between 2% and 98% of
# its panel lifter-meets untested, as for the main sample). Lifters observed at a single meet are kept.
#
# Destinations within 365 and 730 days after the first meet, mutually exclusive and exhaustive:
#   stays tested   at least one later Raw meet with a valid total within the window, and every such meet tested;
#   opts out       at least one later Raw meet with a valid total within the window in which the lifter entered an
#                  untested division, in any federation;
#   no later meet  no later Raw meet with a valid total within the window.
# A lifter enters the sample of a window only if the whole window ends by 30 June 2026, the end of observation.
#
# Regressors, measured at the first meet: quintile of Dots points within sex; sex; age group (under 24, 24 to 39, 40 or
# older, or not recorded), from the recorded age or, when missing, the OpenPowerlifting age class; quintile of body
# mass within sex; federation and year of the first meet. Quintile cut-offs come from the 12-month sample.
#
# Linear probability models of each destination, scaled 0 to 100, in four columns on the same observations:
# (1) Dots quintiles; (2) adds sex, age group and body-mass quintiles; (3) adds federation fixed effects; (4) adds year
# fixed effects. Heteroskedasticity-robust (HC1) standard errors. Adjusted probabilities set the group of interest for
# every lifter and average the predictions, with delta-method standard errors. The share of the untested among lifters
# who compete again is the ratio of the adjusted probabilities of opting out and of opting out or staying tested, with
# a delta-method standard error that uses the covariance of the two equations.
#
# Output: who_opts_out_sample.csv, who_opts_out_shares.csv, who_opts_out_ladder.csv, who_opts_out_adjusted.csv and
# who_opts_out_checks.csv in selection/work/.
# Usage, from the repository folder: Rscript selection/01_who_opts_out.R
source(file.path("selection", "release.R"))
END <- as.IDate("2026-06-30")
WINDOWS <- c(`12` = 365L, `24` = 730L)
DEST <- c("stays_tested", "opts_out", "no_later_meet")

d <- read_release(columns = c("Name", "Sex", "Event", "Equipment", "AgeClass", "Place", "Tested", "Federation", "Date",
  "MeetName", "Age", "BodyweightKg", "TotalKg", "Dots"))
check_release(d)
lm <- raw_lifter_meets(d)

# ---------------------------------------------------------------------------------------------- federations
p <- lm[status %in% c("T", "U") & Date >= START]
ref <- fread(file.path("output_stata", "panel_counts.csv"))
ref <- setNames(ref$value, ref$item)
stopifnot(nrow(p) == ref[["panel_rows"]], nu(p$Name) == ref[["panel_lifters"]])
share <- p[, .(u = mean(status == "U")), by = Federation]
mixed <- share[u > 0.02 & u < 0.98, Federation]
note("Raw panel: ", nrow(p), " lifter-meets, ", nu(p$Name), " lifters; federations that run both regimes: ", length(mixed))

# ---------------------------------------------------------------------------------------------- starters
age_group <- function(age, age_class) {
  lo <- suppressWarnings(as.numeric(sub("^(\\d+)-.*$", "\\1", age_class)))
  lo[!grepl("^\\d+-", age_class)] <- NA_real_
  a <- fifelse(is.na(age), lo, age)
  fifelse(is.na(a), "not recorded", fifelse(a < 24, "under 24", fifelse(a < 40, "24 to 39", "40 or older")))
}

steps <- list()
step <- function(label, n) steps[[length(steps) + 1L]] <<- data.table(step = label, lifters = n)
first <- d[, .(d0 = min(Date)), by = Name]
step("lifters with a full-power entry", nrow(first))
first <- first[d0 >= START]
step("first full-power entry on or after 1 January 2010", nrow(first))
day <- d[first, on = "Name", nomatch = NULL][Date == d0]
all_tested <- day[, .(ok = all(tested)), by = Name]
first <- first[Name %in% all_tested[ok == TRUE, Name]]
step("every entry of the first day in a tested division", nrow(first))
raw0 <- lm[first, on = "Name", nomatch = NULL][Date == d0]
setorder(raw0, Name, meet_id)
setorder(raw0, Name, -TotalKg)
step("a Raw entry with a valid total that day", nu(raw0$Name))
raw0[, mixed_fed := Federation %in% mixed]
ok <- raw0[, .(ok = all(mixed_fed)), by = Name]
s <- first_valid(raw0, "Name", c("d0", "meet_id", "Date", "Federation", "Sex", "Age", "AgeClass", "BodyweightKg", "Dots", "TotalKg"))
s <- s[Name %in% ok[ok == TRUE, Name]]
step("first-day federation runs both regimes", nrow(s))
s <- s[Sex %in% c("M", "F")]
step("sex recorded as male or female", nrow(s))
s <- s[!is.na(Dots) & Dots > 0]
step("Dots points recorded at the first meet", nrow(s))
s[, `:=`(female = as.numeric(Sex == "F"), age_group = age_group(Age, fifelse(is.na(AgeClass), "", AgeClass)), year = year(d0))]
setkey(s, Name)

# later Raw meets with a valid total, in any federation and with any status
later <- lm[s[, .(Name, d0)], on = "Name", nomatch = NULL][Date > d0, .(Name, status, days = as.integer(Date - d0))]
s[later[, .N, by = Name], on = "Name", n_later_raw := i.N]
s[is.na(n_later_raw), n_later_raw := 0L]
# any later full-power entry, in any equipment category and whatever its result (check of the destinations)
broad <- d[s[, .(Name, d0)], on = "Name", nomatch = NULL][Date > d0, .(Name, tested, days = as.integer(Date - d0))]
for (w in names(WINDOWS)) {
  lw <- later[days <= WINDOWS[[w]], .(n = .N, opt = any(status %in% c("U", "M"))), by = Name]
  bw <- broad[days <= WINDOWS[[w]], .(untested = any(!tested)), by = Name]
  s[, c("n", "opt", "b_any", "b_unt") := .(0L, FALSE, FALSE, FALSE)]
  s[lw, on = "Name", `:=`(n = i.n, opt = i.opt)]
  s[bw, on = "Name", `:=`(b_any = TRUE, b_unt = i.untested)]
  s[, paste0("dest", w) := fifelse(opt, "opts_out", fifelse(n > 0L, "stays_tested", "no_later_meet"))]
  s[, paste0("obs", w) := d0 + WINDOWS[[w]] <= END]
  s[, paste0(c("broad_any", "broad_untested"), w) := .(b_any, b_unt)]
  step(sprintf("whole %s-month window observed by 30 June 2026", w), sum(s[[paste0("obs", w)]]))
}
s[, c("n", "opt", "b_any", "b_unt") := NULL]
steps <- rbindlist(steps)
print(steps)

# ---------------------------------------------------------------------------------------------- estimation
# Quintile within sex, with the cut-offs of the 12-month sample.
quintiles <- function(x, sex, base) {
  out <- integer(length(x))
  for (g in c("M", "F")) {
    edges <- quantile(x[base & sex == g], c(0.2, 0.4, 0.6, 0.8), names = FALSE, type = 7)
    out[sex == g] <- 1L + findInterval(x[sex == g], edges)
  }
  out
}
stopifnot(!anyNA(s$BodyweightKg))
s[, q_dots := quintiles(Dots, Sex, obs12)]
s[, q_bw := quintiles(BodyweightKg, Sex, obs12)]

dummies <- function(x, ref, prefix) {
  levels <- setdiff(sort(unique(as.character(x)), method = "radix"), as.character(ref))
  m <- sapply(levels, function(l) as.numeric(as.character(x) == l))
  colnames(m) <- paste0(prefix, levels)
  m
}
design <- function(df, column) {
  X <- cbind(const = 1, dummies(df$q_dots, 1, "q"))
  if (column >= 2) X <- cbind(X, female = df$female, dummies(df$age_group, "24 to 39", "age:"), dummies(df$q_bw, 1, "bw"))
  if (column >= 3) {
    top <- df[, .N, by = Federation][order(-N)][1L, Federation]
    X <- cbind(X, dummies(df$Federation, top, "fed:"))
  }
  if (column >= 4) X <- cbind(X, dummies(df$year, min(df$year), "year:"))
  X[, colSums(abs(X)) > 0, drop = FALSE]
}
# Least squares of each column of Y on X, with the HC1 covariance of every pair of equations.
ols_hc1 <- function(Y, X) {
  n <- nrow(X)
  k <- ncol(X)
  stopifnot(qr(X)$rank == k)
  bread <- solve(crossprod(X))
  B <- bread %*% crossprod(X, Y)
  E <- Y - X %*% B
  V <- list()
  for (j in seq_len(ncol(Y))) for (m in j:ncol(Y)) {
    v <- bread %*% crossprod(X * (E[, j] * E[, m]), X) %*% bread * n / (n - k)
    V[[paste(j, m)]] <- V[[paste(m, j)]] <- v
  }
  r2 <- 1 - colSums(E^2) / colSums(sweep(Y, 2, colMeans(Y))^2)
  list(B = B, V = V, r2 = r2)
}
# Mean regressors with one group set for every lifter: the average prediction is this vector times the coefficients.
group_vector <- function(X, columns, one = NULL, value = 1) {
  Z <- X
  Z[, columns] <- 0
  if (!is.null(one) && one %in% colnames(Z)) Z[, one] <- value
  colMeans(Z)
}
groups <- function(X) {
  q <- grep("^q", colnames(X), value = TRUE)
  out <- lapply(1:5, function(i) list(type = "Dots quintile", name = paste0("Q", i), v = group_vector(X, q, if (i > 1) paste0("q", i))))
  if ("female" %in% colnames(X)) {
    out <- c(out, list(list(type = "sex", name = "men", v = group_vector(X, "female")),
      list(type = "sex", name = "women", v = group_vector(X, "female", "female"))))
    a <- grep("^age:", colnames(X), value = TRUE)
    for (l in c("under 24", "24 to 39", "40 or older", "not recorded")) {
      out <- c(out, list(list(type = "age group", name = l, v = group_vector(X, a, paste0("age:", l)))))
    }
  }
  out
}

checks <- lm[Date >= as.IDate("2025-01-01"), .(value = .N), keyby = .(group = format(Date, "%Y-%m"))]
checks <- checks[, .(check = "raw_lifter_meets_month", group, value = as.numeric(value))]
shares <- ladder <- adjusted <- list()
add <- function(name, ...) assign(name, c(get(name), list(data.table(...))), inherits = TRUE)
for (w in names(WINDOWS)) {
  df <- s[get(paste0("obs", w)) == TRUE]
  for (o in DEST) set(df, j = o, value = 100 * (df[[paste0("dest", w)]] == o))
  # raw shares
  for (g in list(c("all", NA), c("Dots quintile", "q_dots"), c("sex", "Sex"), c("age group", "age_group"))) {
    by <- if (is.na(g[2])) rep("all", nrow(df)) else as.character(df[[g[2]]])
    z <- df[, .(n = .N, stays_tested = mean(stays_tested), opts_out = mean(opts_out), no_later_meet = mean(no_later_meet),
      untested_among_competing = 100 * sum(opts_out) / sum(opts_out + stays_tested), mean_dots = mean(Dots)), keyby = .(group = by)]
    add("shares", window = as.integer(w), group_type = g[1], z)
  }
  # destinations against any later full-power entry
  for (o in DEST) {
    g <- df[get(paste0("dest", w)) == o]
    checks <- rbind(checks, data.table(check = sprintf("w%s_%s_share_%s", w, o, c("any_fullpower_entry", "any_untested_fullpower_entry")),
      group = "", value = c(mean(g[[paste0("broad_any", w)]]), mean(g[[paste0("broad_untested", w)]]))))
  }
  Y <- as.matrix(df[, ..DEST])
  jo <- match("opts_out", DEST)
  js <- match("stays_tested", DEST)
  for (column in 1:4) {
    X <- design(df, column)
    f <- ols_hc1(Y, X)
    B <- f$B
    common <- data.table(window = as.integer(w), column = column, n = nrow(Y), n_federations = nu(df$Federation),
      n_years = nu(df$year), fed_fe = column >= 3, year_fe = column >= 4)
    shown <- grep("^(const$|q|female|age:|bw)", colnames(X))
    for (j in seq_along(DEST)) {
      Vj <- f$V[[paste(j, j)]]
      add("ladder", common, outcome = DEST[j], term = colnames(X)[shown], coef = B[shown, j], se = sqrt(diag(Vj))[shown],
        mean_y = mean(Y[, j]), r2 = f$r2[j])
      # top minus bottom quintile
      add("ladder", common, outcome = DEST[j], term = "Q5 minus Q1", coef = B["q5", j], se = sqrt(Vj["q5", "q5"]),
        mean_y = mean(Y[, j]), r2 = f$r2[j])
    }
    # share of the untested among lifters who compete again: top minus bottom quintile, delta method on the stacked
    # coefficients of the two equations
    Om <- rbind(cbind(f$V[[paste(jo, jo)]], f$V[[paste(jo, js)]]), cbind(f$V[[paste(js, jo)]], f$V[[paste(js, js)]]))
    G <- groups(X)
    ratio <- lapply(G[c(1, 5)], function(g) {
      po <- sum(g$v * B[, jo])
      ps <- sum(g$v * B[, js])
      list(value = 100 * po / (po + ps), grad = 100 * c(g$v * ps, -g$v * po) / (po + ps)^2)
    })
    gd <- ratio[[2]]$grad - ratio[[1]]$grad
    add("ladder", common, outcome = "untested_among_competing", term = "Q5 minus Q1", coef = ratio[[2]]$value - ratio[[1]]$value,
      se = sqrt(drop(gd %*% Om %*% gd)), mean_y = NA_real_, r2 = NA_real_)
    for (g in G) {
      prob <- drop(g$v %*% B)
      for (j in seq_along(DEST)) {
        add("adjusted", common, outcome = DEST[j], group_type = g$type, group = g$name, adj_prob = prob[j],
          se = sqrt(drop(g$v %*% f$V[[paste(j, j)]] %*% g$v)))
      }
      po <- prob[jo]
      ps <- prob[js]
      h <- c(ps, -po) / (po + ps)^2
      S <- matrix(c(g$v %*% f$V[[paste(jo, jo)]] %*% g$v, g$v %*% f$V[[paste(jo, js)]] %*% g$v,
        g$v %*% f$V[[paste(js, jo)]] %*% g$v, g$v %*% f$V[[paste(js, js)]] %*% g$v), 2, 2)
      add("adjusted", common, outcome = "untested_among_competing", group_type = g$type, group = g$name,
        adj_prob = 100 * po / (po + ps), se = 100 * sqrt(drop(h %*% S %*% h)))
    }
  }
  note(sprintf("%s months: %d lifters, %d federations, first meets %d to %d", w, nrow(df), nu(df$Federation), min(df$year), max(df$year)))
}
emit("who_opts_out_sample", steps)
emit("who_opts_out_shares", rbindlist(shares))
emit("who_opts_out_ladder", rbindlist(ladder))
emit("who_opts_out_adjusted", rbindlist(adjusted))
emit("who_opts_out_checks", checks)
note("who opts out: done")
