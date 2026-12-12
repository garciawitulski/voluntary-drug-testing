# Link attempts to the highest valid Raw total for each lifter and meet.
read_src <- function(a) pq(file.path(src, paste0(a, ".parquet")))
p <- read_src("panel_raw")
e <- read_src("entries")
mt <- read_src("meets")
p[, Date := as.IDate(Date, tz = "UTC")]
e <- e[valid_total == 1 & Equipment == "Raw"]
setorder(e, Name, meet_id, -TotalKg, na.last = TRUE)
e <- unique(e, by = c("Name", "meet_id"))
att <- c("Division", "Place", paste0(rep(c("Squat", "Bench", "Deadlift"), each = 3), 1:3, "Kg"))
p[e, on = .(Name, meet_id), (att) := mget(paste0("i.", att))]
rm(e)
gc()
for (j in c("Squat", "Bench", "Deadlift")) {
  v <- p[[paste0(j, "1Kg")]]
  v[v == 0] <- NA_real_
  k <- tolower(substr(j, 1, 1))
  p[, (paste0("o_", k)) := abs(v)]
  p[, (paste0("ok1_", k)) := as.integer(v > 0)]
}
p[, o_sum := o_s + o_b + o_d][, openers := as.integer(!is.na(o_sum))]
meta <- c("MeetCountry", "MeetState", "MeetName", "cid", "n_t", "n_u")
stopifnot(!anyDuplicated(mt$meet_id))
p[mt, on = "meet_id", (meta) := mget(paste0("i.", meta))]
setorder(p, Name, k)
p[, fed_mixed := {
  r <- mean(untested)
  r > .02 & r < .98
}, by = Federation]
p[, id := rleid(Name)]
first <- which(!duplicated(p$id))
p[, ":="(fed0 = Federation[first[id]], mixed0 = fed_mixed[first[id]], first_regime = untested[first[id]], n_meets = tabulate(id)[id])]
p[Federation != fed0, firstmove := k]
moves <- p[!is.na(firstmove), .(mig_k = min(k)), by = id]
p[moves, on = "id", mig_k := i.mig_k]
p[, in_main := mixed0 & (is.na(mig_k) | k < mig_k)]
counts <- tabulate(p[in_main == TRUE, id], nbins = length(first))
p[, in_main := in_main & counts[id] >= 2]
sw <- p[in_main == TRUE & untested != first_regime, .(swk_main = min(k)), by = id]
p[sw, on = "id", swk_main := i.swk_main]
p[, ":="(et_main = k - swk_main, r0_main = ifelse(in_main, first_regime, NA_integer_),
  dir_main = fcase(!in_main, "", is.na(swk_main), "never", first_regime == 0, "T->U", default = "U->T"))]
for (j in c("untested", "Date", "Federation", "TotalKg", "k")) {
  for (side in c("prev", "next")) {
    z <- shift(p[[j]], type = if (side == "next") "lead" else "lag")
    z[if (side == "next") !duplicated(p$id, fromLast = TRUE) else !duplicated(p$id)] <- NA
    set(p, j = paste0(side, "_", j), value = z)
  }
}
p[, n_u_before := cumsum(untested) - untested, by = id]
p[, ":="(n_t_before = k - n_u_before, ever_u_before = as.integer(n_u_before > 0), firstmove = NULL)]
print(p[, .(rows = .N, lifters = nu(id), feds = nu(Federation)), by = in_main])
saveobj(p, "panel")
