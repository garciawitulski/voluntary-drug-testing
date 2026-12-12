suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
  library(DBI)
  library(duckdb)
})
setDTthreads(3)
setFixest_nthreads(3)
options(warn = 1, digits = 15)
Sys.setlocale("LC_COLLATE", "C")
src <- file.path("data", "source")
work <- Sys.getenv("PIC_WORK", "work")
out <- file.path(work, "results")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
db <- dbConnect(duckdb(shared_home = FALSE))
dbExecute(db, "SET threads=3")
pq <- function(f) as.data.table(dbGetQuery(db, sprintf("SELECT * FROM read_parquet(%s)", dbQuoteString(db, f))))
saveobj <- function(x, n) saveRDS(x, file.path(work, paste0(n, ".rds")), compress = FALSE)
loadobj <- function(n) readRDS(file.path(work, paste0(n, ".rds")))
emit <- function(n, x) fwrite(x, file.path(out, paste0(n, ".csv")), na = "")
many <- function(l) rbindlist(l, use.names = TRUE, fill = TRUE)
pct <- function(x) 100 * mean(x, na.rm = TRUE)
nu <- uniqueN
drop1s <- function(x, fe) {
  repeat{
    n <- nrow(x)
    for (j in fe) x <- x[!is.na(get(j)) & (duplicated(get(j)) | duplicated(get(j), fromLast = TRUE))]
    if (nrow(x) == n) {
      return(x)
    }
  }
}
adj <- "factor(Sex) + factor(ageband) + factor(exp_bin) + factor(dotsq_c) + factor(gap_bin)"
main <- paste("prev_tested +", adj)
model <- function(x, rhs = main, fe = "event_id", cl = "Name", y = "tested") {
  f <- as.formula(paste(y, "~", rhs, if (length(fe)) paste("|", paste(fe, collapse = "+")) else ""))
  a <- feols(f,
    data = x, vcov = as.formula(paste0("~", cl)), fixef.rm = "none", notes = FALSE, fixef.tol = 1e-9,
    ssc = ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE)
  )
  stopifnot(nobs(a) == nrow(x))
  a$clusters <- nu(x[[cl]])
  a
}
est <- function(a, term = "prev_tested") {
  z <- coeftable(a)[term, , drop = FALSE]
  data.table(coef = z[, 1], se = z[, 2], p = z[, 4], N = nobs(a), G = a$clusters)
}
lin <- function(a, terms, w = rep(1, length(terms))) {
  b <- sum(coef(a)[terms] * w)
  se <- sqrt(drop(w %*% vcov(a)[terms, terms, drop = FALSE] %*% w))
  data.table(coef = b, se = se, p = 2 * pt(-abs(b / se), a$clusters - 1))
}
joint <- function(a, terms) {
  b <- coef(a)[terms]
  k <- length(b)
  v <- vcov(a)[terms, terms, drop = FALSE]
  stat <- sum(b * solve(v, b)) / k
  data.table(F = stat, df1 = k, df2 = a$clusters - 1, p = pf(stat, k, a$clusters - 1, lower.tail = FALSE))
}
steps <- commandArgs(TRUE)
primary <- c(
  "code/01_panel", "persistence/code/02_decisions", "persistence/code/03_persistence",
  "persistence/code/04_heterogeneity", "persistence/code/05_prospects", "persistence/code/06_rules", "persistence/code/table1"
)
additional <- paste0("code/", c(
  "08_history", "09_simulation", "10_performance", "11_bootstrap", "12_contrasts", "13_sequence",
  "14_prediction_data", "15_boost", "16_prediction", "17_event_study"
))
if (!length(steps) || identical(steps, "main")) steps <- c(primary, "code/07_compare")
if (identical(steps, "all")) steps <- c(primary, additional, "code/07_compare")
if (identical(steps, "figures")) {
  for (dir in c("output", "persistence/output")) {
    files <- list.files(dir, pattern = "[.]csv$", full.names = TRUE)
    missing <- files[!file.exists(file.path(out, basename(files)))]
    if (length(missing)) stop("Run Rscript run.R all before drawing the figures.")
  }
  steps <- c("code/18_figures", "persistence/code/figures")
}
if (identical(steps, "check")) steps <- "code/07_compare"
stopifnot(all(file.exists(file.path(src, c("panel_raw.parquet", "entries.parquet", "meets.parquet")))))
for (step in steps) {
  message("Running ", step)
  source(paste0(step, ".R"), local = new.env(parent = globalenv()), encoding = "UTF-8")
  gc()
}
dbDisconnect(db, shutdown = TRUE)
