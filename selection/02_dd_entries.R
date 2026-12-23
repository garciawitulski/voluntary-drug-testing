# 02_dd_entries.R - entries disqualified for doping in the OpenPowerlifting release.
# Counts the full-power entries whose place code is DD, a disqualification for doping: how many there are, the share in
# divisions flagged as tested and the share that keep the three best lifts although the total is not recorded.
# Output: dd_entries.csv in selection/work/.
# Usage, from the repository folder: Rscript selection/02_dd_entries.R
source(file.path("selection", "release.R"))
d <- read_release(columns = c("Name", "Event", "Place", "Tested", "Federation", "Date", "MeetName", "Best3SquatKg",
  "Best3BenchKg", "Best3DeadliftKg", "TotalKg"))
check_release(d)
dd <- d[Place %in% "DD"]
three <- dd[, sum(!is.na(Best3SquatKg) & Best3SquatKg > 0 & !is.na(Best3BenchKg) & Best3BenchKg > 0 &
  !is.na(Best3DeadliftKg) & Best3DeadliftKg > 0)]
no_total <- dd[, sum(is.na(TotalKg) | TotalKg <= 0)]
out <- data.table(
  item = c("rows_sbd_without_noshow", "dd_entries", "dd_tested", "dd_share_tested", "dd_three_best_lifts",
    "dd_share_three_best_lifts", "dd_without_total", "dd_share_without_total"),
  value = c(attr(d, "counts")[["rows_sbd_without_noshow"]], nrow(dd), sum(dd$tested), mean(dd$tested), three, three / nrow(dd),
    no_total, no_total / nrow(dd))
)
print(out)
emit("dd_entries", out)
