# release.R - reads the OpenPowerlifting release and builds the entry-level table that the steps in selection/ share.
# The filters are those of stata/01_build.do: full-power (SBD) entries, no-shows dropped; a valid total is positive and
# is not a disqualification, a doping disqualification or a guest entry; a meet is a federation, date and meet name,
# numbered in order of first appearance in the release.
suppressPackageStartupMessages(library(data.table))
options(warn = 1, digits = 15)

ZIP <- Sys.getenv("OPL_ZIP", file.path("data", "raw", "openpowerlifting-latest.zip"))
OUT <- file.path("selection", "work")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
START <- as.IDate("2010-01-01")

TEXT <- c("Name", "Sex", "Event", "Equipment", "AgeClass", "Division", "Place", "Tested", "Federation", "Date",
  "MeetCountry", "MeetState", "MeetTown", "MeetName")
NUMBERS <- c("Age", "BodyweightKg", "Squat1Kg", "Bench1Kg", "Deadlift1Kg", "Best3SquatKg", "Best3BenchKg",
  "Best3DeadliftKg", "TotalKg", "Dots")

emit <- function(name, x) fwrite(x, file.path(OUT, paste0(name, ".csv")), na = "")
note <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", ...)
nu <- uniqueN

# Entries of the release, one row per full-power entry that is not a no-show. row is the position in the release.
read_release <- function(zip = ZIP, columns = c(TEXT, NUMBERS)) {
  if (!file.exists(zip)) stop("Save the OpenPowerlifting release as ", zip)
  files <- unzip(zip, list = TRUE)
  files <- files[grepl("[.]csv$", files$Name), ]
  member <- files$Name[which.max(files$Length)]
  dir <- tempfile("opl")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  unzip(zip, files = member, exdir = dir)
  classes <- c(setNames(rep("character", length(TEXT)), TEXT), setNames(rep("numeric", length(NUMBERS)), NUMBERS))
  d <- fread(file.path(dir, member), select = classes[columns], na.strings = "", encoding = "UTF-8", showProgress = FALSE)
  counts <- c(rows_raw = nrow(d))
  d[, row := .I - 1L]
  towns <- NULL
  if ("MeetTown" %in% columns) {
    # Town of each meet, read from every row of the release as stata/19b_events.do does: the last town in string order
    # (town), and for meets in the United States the first town recorded (town_usa).
    tw <- d[, .(Federation, Date, MeetName, MeetCountry, MeetTown, row)]
    tw[is.na(MeetTown), MeetTown := ""]
    setorder(tw, Federation, Date, MeetName, MeetTown)
    towns <- tw[, .(town = MeetTown[.N]), by = .(Federation, Date, MeetName)]
    usa <- tw[MeetCountry %in% "USA" & MeetTown != ""]
    setorder(usa, row)
    towns[usa[!duplicated(usa, by = c("Federation", "Date", "MeetName"))], on = .(Federation, Date, MeetName), town_usa := i.MeetTown]
    towns[, Date := as.IDate(Date, format = "%Y-%m-%d")]
    rm(tw, usa)
    d[, MeetTown := NULL]
  }
  d <- d[!is.na(Event) & Event == "SBD" & (is.na(Place) | Place != "NS")]
  d[, Event := NULL]
  for (j in intersect(TEXT, names(d))) set(d, which(d[[j]] == ""), j, NA_character_)
  counts["rows_sbd_without_noshow"] <- nrow(d)
  d[, Date := as.IDate(Date, format = "%Y-%m-%d")]
  counts["rows_bad_date"] <- sum(is.na(d$Date))
  d <- d[!is.na(Date)]
  d[, tested := !is.na(Tested) & Tested == "Yes"]
  d[, valid := !is.na(TotalKg) & TotalKg > 0 & !(Place %in% c("DQ", "DD", "G"))]
  stopifnot(!anyNA(d$Federation), !anyNA(d$MeetName), !anyNA(d$Name))
  d[, meet_id := .GRP, by = .(Federation, Date, MeetName)]
  counts["rows_valid_total"] <- sum(d$valid)
  counts["rows_dq"] <- sum(d$Place %in% c("DQ", "DD"))
  counts["rows_dd"] <- sum(d$Place %in% "DD")
  counts["lifters_valid"] <- nu(d[valid == TRUE, Name])
  counts["meets_valid"] <- nu(d[valid == TRUE, meet_id])
  attr(d, "release") <- member
  attr(d, "towns") <- towns
  attr(d, "counts") <- counts
  d
}

# The release must reproduce the counts that stata/01_build.do saved.
check_release <- function(d) {
  ref <- fread(file.path("output_stata", "build_counts.csv"))
  got <- attr(d, "counts")
  cmp <- data.table(item = names(got), r = as.numeric(got))[ref, on = "item", stata := i.value]
  print(cmp)
  if (any(cmp$r != cmp$stata)) stop("The release does not reproduce output_stata/build_counts.csv")
  invisible(cmp)
}

# First value of each column that is not missing within each group, in the current order of the rows.
first_valid <- function(x, by, columns) {
  out <- unique(x[, by, with = FALSE])
  for (j in columns) {
    v <- x[!is.na(x[[j]]), c(by, j), with = FALSE]
    v <- v[!duplicated(v, by = by)]
    out[v, on = by, (j) := get(paste0("i.", j))]
  }
  out
}

# Raw entries with a valid total, one row per lifter and meet. The status is T, U or M (mixed) from all the Raw
# entries of the lifter at the meet, and the characteristics come from the entry with the highest total, with ties
# broken by the order of the release.
raw_lifter_meets <- function(d, columns = c("Date", "Federation", "Sex", "Age", "AgeClass", "BodyweightKg", "Dots", "TotalKg")) {
  r <- d[valid == TRUE & Equipment %in% "Raw"]
  setorder(r, Name, meet_id, -TotalKg, row)
  lm <- first_valid(r, c("Name", "meet_id"), columns)
  st <- r[, .(n = .N, n_t = sum(tested)), by = .(Name, meet_id)]
  lm[st, on = .(Name, meet_id), `:=`(n = i.n, n_t = i.n_t)]
  lm[, status := fifelse(n_t == n, "T", fifelse(n_t == 0L, "U", "M"))]
  lm[]
}
