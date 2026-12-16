# From the third meet onward, relate untested entry (0 or 100) to the previous
# choice (lag_u) and the share of earlier meets entered untested (hist_u).
# Column 4 includes controls and federation and year fixed effects. Cluster by lifter.
# The lag coefficient measures an association. Earlier choices may leave individual
# differences unobserved, so the coefficient alone cannot establish state dependence.
suppressPackageStartupMessages({
  library(fixest)
  library(dplyr)
  library(readr)
})
setFixest_notes(FALSE)
ROOT <- Sys.getenv("PIC_ROOT")
d <- read_csv(file.path(ROOT, "output", "samples", "dyn_panel.csv"), show_col_types = FALSE, guess_max = 100000)
ctrl <- "female + age_g + lvl + kbin_f + gap_y"
x <- "lag_u + hist_u"
f <- c(sprintf("y ~ %s", x), sprintf("y ~ %s + %s", x, ctrl), sprintf("y ~ %s + %s | Federation", x, ctrl), sprintf("y ~ %s + %s | Federation + year", x, ctrl))
res <- bind_rows(lapply(1:4, function(j) {
  m <- feols(as.formula(f[j]), data = d, cluster = ~Name, fixef.rm = "none")
  ct <- as.data.frame(coeftable(m))
  ct$term <- rownames(ct)
  ct %>%
    filter(term %in% c("lag_u", "hist_u")) %>%
    transmute(
      ladder = "D1 regimen actual segun el previo y la historia", outcome = "y", term, spec = j, estimate = Estimate, se = `Std. Error`,
      p = `Pr(>|t|)`, n = nobs(m), lifters = length(unique(d$Name)), mean_y = mean(d$y)
    )
}))
write_csv(res, file.path(ROOT, "output", "ladders_dynamic.csv"))
print(as.data.frame(res %>% mutate(across(c(estimate, se), ~ round(., 2)))))
