# compare.R - compares the estimates in selection/work/ with the archived estimates in selection/output/.
# Rows are matched on their text columns; the largest relative difference of each file is reported.
# Usage, from the repository folder: Rscript selection/compare.R
suppressPackageStartupMessages(library(data.table))
options(warn = 1)
old <- file.path("selection", "output")
new <- file.path("selection", "work")
keys <- list(
  who_opts_out_sample = "step", who_opts_out_shares = c("window", "group_type", "group"),
  who_opts_out_ladder = c("window", "column", "outcome", "term"),
  who_opts_out_adjusted = c("window", "column", "outcome", "group_type", "group"),
  who_opts_out_checks = c("check", "group"), dd_entries = "item",
  replication_contrast = c("panel", "outcome", "col"), replication_event_study = c("analysis", "block"),
  sens_exclusion = c("analysis", "variant", "block"), sens_counts = "item", sens_rps = c("variant", "analysis", "block"),
  sens_strict_events = c("analysis", "variant", "block"), sens_balance = "variable", sens_overlap = "group",
  sens_support = c("analysis", "block", "stratum"), sens_pooled_fd = "col", sens_openers = "horizon"
)
report <- rbindlist(lapply(names(keys), function(f) {
  if (!file.exists(file.path(new, paste0(f, ".csv")))) return(data.table(file = f, rows = NA_integer_, unmatched = NA_integer_, largest_relative_difference = NA_real_))
  a <- fread(file.path(old, paste0(f, ".csv")), na.strings = "")
  b <- fread(file.path(new, paste0(f, ".csv")), na.strings = "")
  k <- keys[[f]]
  for (x in list(a, b)) for (j in k) set(x, j = j, value = fifelse(is.na(x[[j]]), "", as.character(x[[j]])))
  m <- merge(a, b, by = k, all = TRUE, suffixes = c(".old", ".new"))
  worst <- 0
  for (v in setdiff(names(a), k)) {
    x <- as.numeric(m[[paste0(v, ".old")]])
    y <- as.numeric(m[[paste0(v, ".new")]])
    if (any(is.na(x) != is.na(y))) worst <- Inf
    worst <- max(worst, abs(x - y) / pmax(1e-12, abs(x)), na.rm = TRUE)
  }
  data.table(file = f, rows = nrow(a), unmatched = nrow(m) - nrow(a) + (nrow(m) - nrow(b)), largest_relative_difference = worst)
}))
print(report)
if (any(is.na(report$rows))) message("Files not found in selection/work/ were not compared.")
if (any(report$unmatched > 0 | report$largest_relative_difference > 1e-6, na.rm = TRUE)) stop("The estimates differ from the archived ones.")
