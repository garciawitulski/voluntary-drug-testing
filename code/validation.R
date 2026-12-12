# The tree model reserves a stratified tenth of each large training sample.
# Use the original MT19937 initialization and integer shuffle for the split.
mt_draws <- function(seed, n) {
  old <- .Random.seed
  on.exit(assign(".Random.seed", old, envir = .GlobalEnv))
  mt <- numeric(624)
  mt[1] <- seed
  for (i in 2:624) {
    x <- mt[i - 1]
    upper <- as.integer(x %/% 65536)
    lower <- bitwXor(as.integer(x %% 65536), as.integer(x %/% 2^30))
    mt[i] <- ((1812433253 %% 65536) * upper * 65536 + 1812433253 * lower + i - 1) %% 2^32
  }
  mt[mt >= 2^31] <- mt[mt >= 2^31] - 2^32
  assign(".Random.seed", c(10403L, 624L, as.integer(mt)), envir = .GlobalEnv)
  floor(runif(n) * 2^32)
}

validation_rows <- function(y) {
  n <- length(y)
  if (n <= 10000) return(integer())
  set.seed(20261211)
  seed <- mt_draws(20261211, 1)
  u <- mt_draws(seed, 4 * n)
  next_draw <- 0L
  shuffle <- function(x) {
    for (i in length(x):2) {
      bound <- 2^ceiling(log2(i))
      repeat {
        next_draw <<- next_draw + 1L
        j <- 1L + u[next_draw] %% bound
        if (j <= i) break
      }
      tmp <- x[i]
      x[i] <- x[j]
      x[j] <- tmp
    }
    x
  }
  groups <- split(seq_len(n), y)
  expected <- lengths(groups) / n * (n - ceiling(n / 10))
  keep <- floor(expected)
  if (sum(keep) < n - ceiling(n / 10)) {
    residual <- expected - keep
    which_group <- which(residual == max(residual))
    if (length(which_group) > 1) which_group <- shuffle(which_group)[1]
    keep[which_group] <- keep[which_group] + 1
  }
  unlist(Map(function(g, k) tail(shuffle(g), length(g) - k), groups, keep), use.names = FALSE)
}
