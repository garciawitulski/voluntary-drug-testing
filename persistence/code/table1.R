# Table 1. The estimation sample is held fixed across columns.
d <- fread(file.path(out, "p1_ladder.csv"))
stopifnot(identical(d$column, sprintf("(%d)", 1:5)))
lines <- readLines("persistence/code/table1.tex.in")
row_tex <- function(label, values) {
  paste0(paste(c(label, values), collapse = " & "), " \\\\")
}
count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
stars <- fcase(d$p < .01, "$^{***}$", d$p < .05, "$^{**}$", d$p < .10, "$^{*}$", default = "")
lines[lines == "@estimates@"] <- row_tex("Previous meet tested", paste0(sprintf("%.2f", 100 * d$coef), stars))
lines[lines == "@errors@"] <- row_tex("", sprintf("(%.2f)", 100 * d$se))
lines[lines == "@observations@"] <- row_tex("Observations", count(d$N))
lines[lines == "@lifters@"] <- row_tex("Lifters (clusters)", count(d$lifters))
lines[lines == "@events@"] <- row_tex("Events", count(d$events))
lines[lines == "@fit@"] <- row_tex("$R^2$", sprintf("%.3f", d$r2))
table_dir <- file.path(work, "persistence", "tables")
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
writeLines(lines, file.path(table_dir, "t1_ladder.tex"))
