source("code/validation.R", local = TRUE)
# Logistic histogram boosting, maximum 15 leaves, Newton step with L2 penalty.
library(Matrix)
boost <- function(X, y, test, tag) {
  n <- length(y)
  val <- validation_rows(y)
  tr <- setdiff(seq_len(n), val)
  nte <- nrow(test)
  z <- rbind(X, test)
  P <- ncol(z)
  # Bins are constructed on training observations only.
  bins <- matrix(0L, nrow(z), P)
  ns <- integer(P)
  for (j in 1:P) {
    x <- na.omit(z[tr, j])
    v <- sort(unique(x))
    if (length(v) > 255) {
      th <- unique(as.numeric(quantile(x, (1:254) / 255, type = 2)))
    } else {
      th <- (v[-1] + v[-length(v)]) / 2
    }
    ns[j] <- length(th) + 1L
    bins[, j] <- findInterval(z[, j], th, left.open = TRUE) + 1L
  }
  start <- cumsum(c(0L, head(ns, -1)))
  feature <- rep(seq_len(P), ns)
  before <- start[feature]
  cut <- seq_along(feature) - before
  na_features <- which(colSums(is.na(bins[tr, , drop = FALSE])) > 0)
  miss <- which(feature %in% na_features)
  ii <- sweep(bins[tr, , drop = FALSE], 2, start, "+")
  ok <- !is.na(ii)
  H <- sparseMatrix(i = ii[ok], j = rep(seq_along(tr), P)[ok], x = 1, dims = c(sum(ns), length(tr)))
  raw <- rep(qlogis(mean(y[tr])), nrow(z))
  loss <- numeric()
  score <- function() {
    eta <- raw[val]
    mean(pmax(eta, 0) - eta * y[val] + log1p(exp(-abs(eta))))
  }
  if (length(val)) loss <- score()
  for (iter in 1:200) {
    ph <- plogis(raw[tr])
    v <- readBin(writeBin(c(y[tr] - ph, ph * (1 - ph)), raw(), size = 4), "double", 2 * length(ph), size = 4)
    grad <- cbind(1, matrix(v, ncol = 2))
    h <- as.matrix(H %*% grad)
    histogram <- function(idx) as.matrix(H[, idx, drop = FALSE] %*% grad[idx, , drop = FALSE])
    node <- function(r, others, h, s) {
      ans <- list(r = r, others = others, h = h, s = s, gain = 0, value = s[2] / (s[3] + 1))
      if (length(r) < 40) {
        return(ans)
      }
      cumul <- function(v) {
        q <- c(0, cumsum(v))
        q[-1] - q[before + 1]
      }
      N <- cumul(h[, 1])
      G <- cumul(h[, 2])
      B <- cumul(h[, 3])
      if (length(miss)) {
        last <- before[miss] + ns[feature[miss]]
        N <- c(N, N[miss] + s[1] - N[last])
        G <- c(G, G[miss] + s[2] - G[last])
        B <- c(B, B[miss] + s[3] - B[last])
      }
      gain <- G^2 / (B + 1) + (s[2] - G)^2 / (s[3] - B + 1) - s[2]^2 / (s[3] + 1)
      gain[N < 20 | s[1] - N < 20 | B < .001 | s[3] - B < .001] <- 0
      k <- which.max(gain)
      if (gain[k] <= 0) {
        return(ans)
      }
      kk <- if (k > length(feature)) miss[k - length(feature)] else k
      j <- feature[kk]
      ans$gain <- gain[k]
      ans$j <- j
      ans$cut <- cut[kk]
      ans$left <- if (j %in% na_features) k > length(feature) else N[k] > s[1] / 2
      ans
    }
    nodes <- list(node(seq_along(tr), c(val, n + seq_len(nte)), h, colSums(grad)))
    for (depth in 1:14) {
      gains <- vapply(nodes, function(z) z$gain, numeric(1))
      if (max(gains) <= 0) break
      k <- which.max(gains)
      z1 <- nodes[[k]]
      goleft <- function(id) {
        v <- bins[id, z1$j] <= z1$cut
        v[is.na(v)] <- z1$left
        v
      }
      a <- goleft(tr[z1$r])
      b <- goleft(z1$others)
      if (sum(a) > length(a) / 2) {
        a <- !a
        b <- !b
      }
      r <- z1$r[a]
      ss <- colSums(grad[r, , drop = FALSE])
      hh <- histogram(r)
      nodes[[k]] <- node(r, z1$others[b], hh, ss)
      nodes[[length(nodes) + 1]] <- node(z1$r[!a], z1$others[!b], z1$h - hh, z1$s - ss)
    }
    for (leaf in nodes) {
      rows <- c(tr[leaf$r], leaf$others)
      raw[rows] <- raw[rows] + .05 * leaf$value
    }
    if (length(val)) {
      loss <- c(loss, score())
      if (length(loss) > 10 && min(tail(loss, 10)) >= loss[length(loss) - 10] - 1e-7) break
    }
  }
  message("M4 ", tag, ": ", iter, " iterations")
  plogis(tail(raw, nte))
}
ix <- loadobj("prediction_ix")
feds <- loadobj("feds")
fields <- c("cur_u", "prev_u", "hist_u", "ln_n", "female", "age_lt24", "age_40p", "age_miss", "lvl", "dots", "gap_y", "dlbw", "sup", "sup_miss", "usa")
for (i in 0:(length(feds) + 2)) {
  j <- if (i < 2) "0" else if (i == length(feds) + 2) "USA" else as.character(i - 1)
  X <- as.matrix(cbind(ix[, ..fields], loadobj(paste0("perf", j))))
  tr <- if (i < 2) ix$year <= 2018 + 2 * i else if (j == "USA") ix$usa == 1 else ix$Federation != feds[i - 1]
  te <- if (i < 2) ix$year >= 2021 else !tr
  for (target in c("y_u", "y_none", if (i < 2) "y_ret")) {
    tag <- paste0(i, "_", target)
    y <- ix[[target]]
    ok <- ix$elig & is.finite(y)
    pred <- boost(X[tr & ok, , drop = FALSE], y[tr & ok], X[te & ok, , drop = FALSE], tag)
    saveobj(pred, paste0("boost", tag))
  }
}
