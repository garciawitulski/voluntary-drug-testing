# 03_replicate.R - reproduces in R the Stata estimates that the sensitivity analyses modify: the main event study
# (Table 4, column 1), the event study by type of switch event (Table 6) and the within-event contrast (Table 5), and
# writes each estimate next to the Stata value.
# Output: replication_event_study.csv and replication_contrast.csv in selection/work/.
# Usage, from the repository folder: Rscript selection/03_replicate.R
source(file.path("selection", "panel.R"))
s <- prepare()
m <- s$m

# within-event contrast: Panels A to C on the whole Raw panel and Panel D on the lifters of the main sample
a <- contrast_sample(s$pan)
dd <- contrast_sample(s$mp, same_fed = FALSE)
ct <- rbind(cbind(panel = "A", ladder(a, "dtot")), cbind(panel = "B", ladder(a, "dtot365")), cbind(panel = "C", ladder(a, "dtot_pre")),
  cbind(panel = "D", ladder(dd, "dtot")))
st <- rbind(cbind(main = FALSE, fread(file.path("output_stata", "revision_event_contrast.csv"))),
  cbind(main = TRUE, fread(file.path("output_stata", "revision_event_contrast_main.csv")), fill = TRUE), fill = TRUE)
ct[, main := panel == "D"]
ct[st, on = .(main, outcome, col), `:=`(stata_b = i.b, stata_se = i.se)]
ct[, main := NULL]
print(ct)
emit("replication_contrast", ct)

# event studies
g <- by_switch_event(m)
es <- rbind(event_study(m, label = "main sample"),
  event_study(g$both, effects = 2L, placebo = 1L, label = "switch at an event with both regimes"),
  event_study(g$other, effects = 2L, placebo = 1L, label = "switch elsewhere"))
st <- rbind(fread(file.path("output_stata", "event_study_dcdh.csv"))[analysis == "main|T->U|raw", .(analysis = "main sample", block, estimate, se)],
  fread(file.path("output_stata", "revision_reconcile_dcdh.csv"))[, .(analysis = fcase(analysis == "switch_at_both|T->U|raw", "switch at an event with both regimes",
    analysis == "switch_elsewhere|T->U|raw", "switch elsewhere", default = NA_character_), block, estimate, se)])
es[st, on = .(analysis, block), `:=`(stata = i.estimate, stata_se = i.se)]
print(es)
emit("replication_event_study", es)
note("replication: done")
