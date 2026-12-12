p <- loadobj("panel")
p <- p[, .(Name, Sex, Federation, Date, meet_id, TotalKg, Dots, BodyweightKg, Age, k, untested, year, Division, MeetCountry, MeetState, MeetName, cid, fed_mixed, in_main, next_Date, next_k)]
end <- max(p$Date)
p[, tested := 1L - untested]
p[, ageband := fcase(is.na(Age), "missing", Age <= 23.999, "<=23", Age <= 39.999, "24-39", default = ">=40")]
p[, dots_q := ceiling(frank(Dots, na.last = "keep", ties.method = "average") / sum(!is.na(Dots)) * 5), by = .(Sex, year)]
p[, venue := fifelse(cid != "", cid, fifelse(is.na(MeetState), NA_character_, paste(MeetCountry, MeetState, sep = "|")))]
p[, region := fifelse(MeetCountry == "USA", fifelse(is.na(MeetState), NA_character_, paste0("USA|", MeetState)), MeetCountry)]
mk <- p[, .(Federation = Federation[1], Date = Date[1], MeetName = MeetName[1], MeetCountry = MeetCountry[1], MeetState = MeetState[1], cid = cid[1], n = .N, n_t = sum(tested), loc = venue[1]), keyby = meet_id]
reg <- "(*UCP)\\b(drug[\\s-]*tested|drug[\\s-]*free|non[\\s-]*tested|untested|tested|open)\\b"
mk[, name_key := gsub("[^a-z0-9]", "", gsub(reg, " ", tolower(MeetName), perl = TRUE), perl = TRUE)]
mk[!is.na(loc), event_id := .GRP - 1L, by = .(Federation, Date, loc, name_key)]
mk[, cell_id := as.character(.GRP - 1L), by = .(Federation, Date, cid)]
mk[cid == "", cell_id := fifelse(is.na(event_id), NA_character_, paste0("e", event_id))]
mk[, rec_kind := fcase(n_t == 0, "untested", n_t == n, "tested", default = "mixed")]
mk[!is.na(event_id), ":="(ev_records = .N, ev_n = sum(n), ev_t = sum(n_t), ev_mixed_record = as.integer(any(rec_kind == "mixed"))), by = event_id]
mk[, ev_both := as.integer(!is.na(ev_t) & ev_t > 0 & ev_t < ev_n)]
mk[, ev_type := fcase(ev_both == 0, "one regime", ev_records == 1, "single record", ev_mixed_record == 1, "pair with mixed record", default = "pair of single-regime records")]
saveobj(mk, "events")
mk[, champ := as.integer(grepl("national|world|international|european|continental|pan am|commonwealth|asia|oceania", MeetName, ignore.case = TRUE))]
p[mk, on = "meet_id", ":="(event_id = i.event_id, cell_id = i.cell_id, ev_type = i.ev_type, champ = i.champ)]
p[!is.na(event_id), same_event := as.integer(max(tested) != min(tested)), by = .(event_id, Sex)]
p[, same_meet := as.integer(max(tested) != min(tested)), by = .(meet_id, Sex)]
p[!is.na(cell_id), city_date_fed := as.integer(max(tested) != min(tested)), by = .(cell_id, Sex)]
p[, same_event_age := 0L]
p[!is.na(event_id) & ageband != "missing", same_event_age := as.integer(max(tested) != min(tested)), by = .(event_id, Sex, ageband)]
md <- p[!is.na(region), .(t = max(tested), u = 1 - min(tested)), keyby = .(Federation, region, Date)]
md[, avail_region30 := {
  a <- as.integer(Date)
  left <- findInterval(a - 31, a) + 1L
  right <- findInterval(a + 30, a) + 1L
  has <- function(x) {
    s <- c(0, cumsum(x))
    s[right] > s[left]
  }
  as.integer(has(t) & has(u))
}, by = .(Federation, region)]
p[md, on = .(Federation, region, Date), avail_region30 := i.avail_region30]
st <- p[fed_mixed == TRUE, .(
  inscripciones = .N, pct_con_controles = pct(tested),
  pct_sin_controles_en_pro_elite = pct(grepl("(^|[^a-z])pro([^a-z]|$)|elite", Division[tested == 0], ignore.case = TRUE)),
  pct_con_controles_en_amateur = pct(grepl("amateur", Division[tested == 1], ignore.case = TRUE))
), keyby = Federation]
st[, asignacion_obligatoria := as.integer(Federation == "RPS" | pct_sin_controles_en_pro_elite >= 50 | pct_con_controles_en_amateur >= 50)]
st[, motivo := fcase(Federation == "RPS", "regla documentada (total Pro)", asignacion_obligatoria == 1, "division de estatus", default = "")]
emit("v1_federation_status", st[order(-inscripciones)])
forced <- st[asignacion_obligatoria == 1, Federation]
p[, ":="(forced_fed = as.integer(Federation %in% forced), female = as.integer(Sex == "F"))]
p[, main_event := as.integer(!is.na(same_event) & same_event == 1 & forced_fed == 0)]
m <- p[in_main == TRUE]
m[, pos := seq_len(.N) - 1L, by = Name]
lagcols <- c("tested", "dots_q", "champ", "TotalKg", "BodyweightKg", "Date", "meet_id", "same_event")
lagout <- c("prev_tested", "prev_dots_q", "champ_prev", "prev_total", "prev_bw", "prev_Date_m", "prev_meet_id", "prev_event_both")
m[, (lagout) := shift(.SD), by = Name, .SDcols = lagcols]
d <- m[pos > 0]
d[, ":="(exp_bin = as.character(cut(pos, c(0, 1, 3, 9, Inf), labels = c("1", "2-3", "4-9", ">=10"))),
  gap_m = as.integer(Date - prev_Date_m) / 30.44, stay = as.integer(tested == prev_tested),
  dotsq_c = fifelse(is.na(prev_dots_q), "missing", as.character(prev_dots_q)))]
d[, gap_bin := as.character(cut(gap_m, c(-Inf, 3, 6, 12, Inf), labels = c("<=3", "4-6", "7-12", ">12")))]
saveobj(d, "decisions")
tim <- d[stay == 0,
  {
    a <- gap_m[tested == 1]
    z <- gap_m[tested == 0]
    list(
      cambios = .N, pct_a_con_controles = pct(tested), pct_sin_a_con_en_6m = pct(a <= 6), pct_sin_a_con_en_12m = pct(a <= 12),
      pct_con_a_sin_en_6m = pct(z <= 6), pct_con_a_sin_en_12m = pct(z <= 12), mediana_meses_sin_a_con = median(a),
      mediana_meses_con_a_sin = median(z), asignacion_obligatoria = forced_fed[1]
    )
  },
  keyby = Federation
]
emit("v1_switch_timing", tim[order(-cambios)])
b <- p[k == 0 & fed_mixed == TRUE]
b[, ":="(elig24 = as.integer(Date <= end - 730), again24 = as.integer(!is.na(next_Date) & as.integer(next_Date - Date) <= 730),
  one_timer = as.integer(is.na(next_k)), dotsq_c = fifelse(is.na(dots_q), "missing", as.character(dots_q)), fed_year = paste(Federation, year, sep = "|"))]
saveobj(b, "debuts")
s <- d[main_event == 1]
emit("v1_event_types", s[, .(decisiones = .N), keyby = ev_type][, pct := 100 * decisiones / sum(decisiones)])
concepto <- c(
  "decisiones de la muestra principal", "levantadores con decisiones", "decisiones en eventos con ambos regimenes (mismo sexo)",
  "decisiones en eventos con ambos regimenes, sin federaciones con asignacion obligatoria (muestra principal)",
  "levantadores en la muestra principal", "eventos en la muestra principal", "federaciones en la muestra principal", "decisiones principales en USPA (%)",
  "decisiones con ambos regimenes en el registro unico (mismo sexo)", "decisiones con coincidencia de ciudad, fecha y federacion",
  "decisiones con ambos regimenes en el evento por sexo y franja de edad", "decisiones con ambos regimenes en la region +-30 dias",
  "federaciones con asignacion obligatoria", "meses medianos entre competencias, sin cambio de regimen", "debuts en federaciones con ambos regimenes",
  "debuts en eventos con ambos regimenes, sin asignacion obligatoria", "de ellos, una sola competencia en el panel"
)
valor <- c(
  nrow(d), nu(d$Name), sum(d$same_event, na.rm = TRUE), nrow(s), nu(s$Name), nu(s$event_id), nu(s$Federation), pct(s$Federation == "USPA"),
  sum(d$same_meet), sum(d$city_date_fed, na.rm = TRUE), sum(d$same_event_age), sum(d$avail_region30, na.rm = TRUE), length(forced), median(d[stay == 1, gap_m]),
  nrow(b), sum(b$main_event), sum(b[main_event == 1, one_timer])
)
print(valor)
emit("v1_sample_counts", data.table(concepto, valor))
