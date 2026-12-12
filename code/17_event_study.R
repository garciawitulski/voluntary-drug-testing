# First switch into untested competition, with and without RPS.
suppressPackageStartupMessages({
  library(lmtest)
  library(sandwich)
})
lag <- dplyr::lag
ginv <- Ginv <- MASS::ginv
pdata.frame <- function(df, index) as.data.table(df)
make.pbalanced <- function(df, balance.type) df[CJ(group_XX = unique(df$group_XX), time_XX = unique(df$time_XX)), on = .(group_XX, time_XX)]
source("code/did/did_multiplegt_main.R", local = TRUE, encoding = "UTF-8")
source("code/did/did_multiplegt_dyn_core.R", local = TRUE, encoding = "UTF-8")
p <- loadobj("panel")[in_main == TRUE, .(
  gid = id, k, untested = as.numeric(untested), TotalKg,
  fed_id = match(Federation, unique(Federation)), date_years = as.numeric(Date - as.IDate("2010-01-01")) / 365.25, Federation, dir_main
)]
for (i in 1:2) {
  d <- p[i == 1 | Federation != "RPS"]
  d[, c("Federation", "dir_main") := NULL]
  start <- proc.time()[3]
  ans <- did_multiplegt_main(
    as.data.frame(d), "TotalKg", "gid", "k", "untested", 4, 3, 95, "in", FALSE, "fed_id", NULL,
    "date_years", FALSE, FALSE, NULL, FALSE, FALSE, FALSE, NULL, FALSE, NULL, FALSE, FALSE, NULL
  )
  saveobj(ans$mat_res_XX, paste0("did", i))
  saveobj(round(proc.time()[3] - start), paste0("elapsed", i))
  rm(ans)
  gc()
}
source("code/did/event_output.R", local = TRUE)
