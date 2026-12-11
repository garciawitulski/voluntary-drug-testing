# 13_dynamic.R - escalera del modelo dinamico de eleccion de regimen
# Entrada: output/samples/dyn_panel.csv (12_persistence.py)   Salida: output/ladders_dynamic.csv
# Unidad: competencias de la muestra principal desde la tercera del levantador. Resultado: la competencia es sin controles
# (0/100). Exposiciones: regimen de la competencia previa (lag_u, 0/1) y proporcion de competencias sin controles antes de
# la previa (hist_u, 0 a 1). Columnas: (1) sin ajustar; (2) + controles (sexo, grupo de edad, total previo, numero de
# competencia, anios desde la previa); (3) + efectos fijos de federacion; (4) + efectos fijos de anio. Errores agrupados
# por levantador. La columna 4 es la principal. El coeficiente de lag_u no identifica
# dependencia de estado: la historia anterior no agota la heterogeneidad individual.
suppressPackageStartupMessages({library(fixest); library(dplyr); library(readr)}); setFixest_notes(FALSE)
ROOT <- Sys.getenv("PIC_ROOT")
d <- read_csv(file.path(ROOT, "output", "samples", "dyn_panel.csv"), show_col_types = FALSE, guess_max = 100000)
ctrl <- "female + age_g + lvl + kbin_f + gap_y"; x <- "lag_u + hist_u"
f <- c(sprintf("y ~ %s", x), sprintf("y ~ %s + %s", x, ctrl), sprintf("y ~ %s + %s | Federation", x, ctrl), sprintf("y ~ %s + %s | Federation + year", x, ctrl))
res <- bind_rows(lapply(1:4, function(j) {
  m <- feols(as.formula(f[j]), data = d, cluster = ~Name, fixef.rm = "none")
  ct <- as.data.frame(coeftable(m)); ct$term <- rownames(ct)
  ct %>% filter(term %in% c("lag_u", "hist_u")) %>% transmute(ladder = "D1 regimen actual segun el previo y la historia", outcome = "y", term, spec = j, estimate = Estimate, se = `Std. Error`,
                                                             p = `Pr(>|t|)`, n = nobs(m), lifters = length(unique(d$Name)), mean_y = mean(d$y))
}))
write_csv(res, file.path(ROOT, "output", "ladders_dynamic.csv"))
print(as.data.frame(res %>% mutate(across(c(estimate, se), ~round(., 2)))))
