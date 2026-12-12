# This step alone reads the reference tables. Counts and labels must match exactly.
ref <- file.path("persistence", "output")
files <- list.files(ref, pattern = "[.]csv$")
stopifnot(length(files) == 38L)
keys <- list(v1_federation_status = "Federation", v1_switch_timing = "Federation", r1_stacks = "venue")
check <- function(f) {
  nm <- sub("[.]csv$", "", f)
  read <- function(path) fread(file.path(path, f), na.strings = c("", "NA", "NaN"), encoding = "UTF-8", check.names = FALSE)
  x <- read(ref)
  y <- read(out)
  if (nm == "dcdh_rps") {
    x[, segundos := NULL]
    y[, segundos := NULL]
  }
  if (nrow(x) != nrow(y) || !setequal(names(x), names(y))) stop("Unexpected schema or row count: ", f)
  if (nm %in% names(keys)) {
    bycol <- keys[[nm]]
    stopifnot(!anyDuplicated(x[[bycol]]), !anyDuplicated(y[[bycol]]))
    setorderv(x, bycol)
    setorderv(y, bycol)
  }
  many(lapply(names(x), function(j) {
    a <- x[[j]]
    b <- y[[j]]
    if (is.numeric(a) && is.numeric(b) && !inherits(a, "Date")) {
      ok <- is.finite(a) & is.finite(b)
      exact <- j %in% c("n", "N", "G", "events", "lifters", "groups", "venues", "stacks", "clusters", "year", "df1", "df2", "decisions", "n_nf", "n_noloc", "n_noloc_both", "treated_lifters", "control_lifters", "control_venues", "control_person_stacks", "switches", "into_tested", "inscripciones", "cambios", "decisiones", "city_days", "combined_city_days", "fed_years", "rel", "controls", "reference")
      if (j %in% c("levantadores", "indices", "reaparecen", "entradas_n", "anio", "sl", "spec", "gl", "q", "cambio_numero") ||
        (j == "debutantes" && nm == "first_meet_regime_by_strength")) {
        exact <- TRUE
      }
      if (j %in% c("en_la_prueba", "simulados", "replicas", "n_entrenamiento", "n_prueba", "Switchers", "Switchers.w", "N.w", "switchers_TU", "decil")) exact <- TRUE
      if (nm == "v1_sample_counts") exact <- !grepl("%|medianos", x$concepto)
      tol <- 1e-8 + 1e-8 * abs(a)
      tol[exact] <- 0
      dif <- abs(a - b)
      bad <- which(xor(is.na(a), is.na(b)) | xor(is.infinite(a), is.infinite(b)) | (is.infinite(a) & is.infinite(b) & sign(a) != sign(b)) | (ok & dif > tol))
      err <- max(c(0, dif[ok]))
    } else {
      a <- as.character(a)
      b <- as.character(b)
      a[a == ""] <- NA_character_
      b[b == ""] <- NA_character_
      bad <- which(xor(is.na(a), is.na(b)) | a != b)
      err <- NA_real_
    }
    data.table(
      file = f, field = j, cells = length(a), mismatches = length(bad), max_difference = err,
      first_row = bad[1], reference = as.character(a[bad[1]]), R = as.character(b[bad[1]])
    )
  }))
}
audit <- many(lapply(files, check))
fwrite(audit, file.path(work, "audit.csv"))
print(audit[mismatches > 0])
print(audit[, .(files = nu(file), cells = sum(cells), mismatches = sum(mismatches), max_abs = max(max_difference, na.rm = TRUE))])
ref <- "output"
extra <- list.files(ref, pattern = "[.]csv$")
found <- intersect(extra, list.files(out, pattern = "[.]csv$"))
if (length(found) == 43L || "code/17_event_study" %in% steps) {
  if (length(extra) != 43L || length(found) != 43L) stop("Incomplete first stage: ", paste(setdiff(extra, found), collapse = ", "))
  audit2 <- many(lapply(extra, check))
  fwrite(audit2, file.path(work, "audit_stage1.csv"))
  print(audit2[, .(files = nu(file), cells = sum(cells), mismatches = sum(mismatches))])
  combined <- rbindlist(list(audit[, stage := "persistence"], audit2[, stage := "first_stage"]))
  summary <- combined[, .(cells = sum(cells), mismatches = sum(mismatches), max_difference = max(c(0, max_difference), na.rm = TRUE)), by = .(stage, file)]
  fwrite(summary, file.path(work, "comparison.csv"))
  if (any(audit2$mismatches)) message("See audit_stage1.csv for differences, including those due to resampling and prediction.")
}
if (any(audit$mismatches)) stop("Main analysis differs from the reference.")
if (Sys.getenv("STRICT") == "1" && length(found) == 43L && any(audit2$mismatches)) stop("First stage differs from the reference.")
