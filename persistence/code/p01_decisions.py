"""p01_decisions.py - decisiones de la muestra principal con opciones de cambio en el mismo evento y elegibilidad.

Entrada: data/base_panel.parquet del proyecto (01_build_base.py; una fila por levantador y competencia Raw, 2010 a 22/11/2026).
Salidas (persistence/data/, se regeneran):
  events.parquet     un registro de competencia por fila con su evento (registro o par "Tested X" / "X" de la misma federacion,
                     fecha y sede) y su celda de ciudad, fecha y federacion
  decisions.parquet  una fila por competencia desde la segunda de la secuencia principal (in_main), con regimen previo,
                     opciones (evento; ciudad, fecha y federacion; registro unico; region +-30 dias), elegibilidad y
                     variables de heterogeneidad
  debuts.parquet     primera competencia Raw del panel de todos los levantadores en federaciones con ambos regimenes (incluye a
                     quienes compitieron una sola vez)
Salidas (persistence/output/): v1_federation_status.csv, v1_switch_timing.csv, v1_event_types.csv, v1_sample_counts.csv
Definiciones: la preespecificacion (Supplementary Note 1), secciones 1 a 3, 6 y 7, y enmienda 1 (puntos 1 a 5).
"""
import os, re
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(os.environ.get("PERSISTENCE_ROOT", Path(__file__).resolve().parents[1]))
PIC = Path(os.environ.get("PIC_ROOT", ROOT.parent)); DATA = ROOT / "data"; OUT = ROOT / "output"
DATA.mkdir(exist_ok=True); OUT.mkdir(exist_ok=True)
CHAMP = re.compile(r"national|world|international|european|continental|pan am|commonwealth|asia|oceania", re.I)
STATUS_U = re.compile(r"(^|[^a-z])pro([^a-z]|$)|elite", re.I)
STATUS_T = re.compile(r"amateur", re.I)
REGIME_WORDS = re.compile(r"\b(drug[\s-]*tested|drug[\s-]*free|non[\s-]*tested|untested|tested|open)\b", re.I)

def name_key(s):
    return re.sub(r"[^a-z0-9]", "", REGIME_WORDS.sub(" ", s.lower()))

cols = ["Name", "Sex", "Federation", "Date", "meet_id", "TotalKg", "Dots", "BodyweightKg", "Age", "k", "untested", "year", "Division",
        "MeetCountry", "MeetState", "MeetName", "cid", "fed_mixed", "in_main", "next_Date", "next_k"]
p = pd.read_parquet(PIC / "data" / "base_panel.parquet", columns=cols)
for c in ["Name", "Sex", "Federation", "Division", "MeetCountry", "MeetState", "MeetName", "cid"]:
    p[c] = p[c].astype(str).replace({"nan": "", "None": ""})
END = p.Date.max()
p["tested"] = 1 - p.untested.astype(int)
p["ageband"] = pd.cut(p.Age, [-np.inf, 23.999, 39.999, np.inf], labels=["<=23", "24-39", ">=40"]).astype(object).fillna("missing")
p["dots_q"] = np.ceil(p.groupby(["Sex", "year"]).Dots.rank(pct=True) * 5).clip(1, 5)   # quintil dentro de sexo y anio, todo el panel
p["champ"] = p.MeetName.str.contains(CHAMP).astype(int)
p["venue"] = np.where(p.cid != "", p.cid, p.MeetCountry + "|" + p.MeetState)
p["region"] = np.where(p.MeetCountry == "USA", "USA|" + p.MeetState, p.MeetCountry)

# ---------- eventos: registro unico, o registros de la misma federacion, fecha y sede con el mismo nombre sin palabras de regimen
mk = p.groupby("meet_id").agg(Federation=("Federation", "first"), Date=("Date", "first"), MeetName=("MeetName", "first"),
                              MeetCountry=("MeetCountry", "first"), MeetState=("MeetState", "first"), cid=("cid", "first"),
                              n=("Name", "size"), n_t=("tested", "sum")).reset_index()
mk["loc"] = np.where(mk.cid != "", mk.cid, mk.MeetCountry + "|" + mk.MeetState)
mk["name_key"] = mk.MeetName.map(name_key)
mk["event_id"] = mk.groupby(["Federation", "Date", "loc", "name_key"], sort=False).ngroup()
mk["cell_id"] = np.where(mk.cid != "", mk.groupby(["Federation", "Date", "cid"], sort=False).ngroup().astype(str), "e" + mk.event_id.astype(str))
mk["rec_kind"] = np.select([(mk.n_t > 0) & (mk.n_t < mk.n), mk.n_t > 0], ["mixed", "tested"], "untested")
ev = mk.groupby("event_id").agg(ev_records=("meet_id", "size"), ev_n=("n", "sum"), ev_t=("n_t", "sum"),
                                ev_mixed_record=("rec_kind", lambda s: int((s == "mixed").any()))).reset_index()
mk = mk.merge(ev, on="event_id", how="left")
mk["ev_both"] = ((mk.ev_t > 0) & (mk.ev_t < mk.ev_n)).astype(int)
mk["ev_type"] = np.select([mk.ev_both == 0, mk.ev_records == 1, mk.ev_mixed_record == 1], ["one regime", "single record", "pair with mixed record"], "pair of single-regime records")
mk.to_parquet(DATA / "events.parquet", index=False)
p = p.merge(mk[["meet_id", "event_id", "cell_id", "ev_type"]], on="meet_id", how="left")

# ---------- opciones por sexo (y por sexo y franja de edad) en el evento, en el registro y en la celda de ciudad, fecha y federacion
def both(df, keys, name):
    g = df.groupby(keys).tested.agg(t="sum", n="size").reset_index()
    g[name] = ((g.t > 0) & (g.t < g.n)).astype(int)
    return g[keys + [name]]
p = p.merge(both(p, ["event_id", "Sex"], "same_event"), on=["event_id", "Sex"], how="left")
p = p.merge(both(p, ["meet_id", "Sex"], "same_meet"), on=["meet_id", "Sex"], how="left")
p = p.merge(both(p, ["cell_id", "Sex"], "city_date_fed"), on=["cell_id", "Sex"], how="left")
p = p.merge(both(p[p.ageband != "missing"], ["event_id", "Sex", "ageband"], "same_event_age"), on=["event_id", "Sex", "ageband"], how="left")
p["same_event_age"] = p.same_event_age.fillna(0).astype(int)

# ---------- disponibilidad regional (federacion y region, +-30 dias), para el modelo complementario de expectativas
md = p.groupby(["Federation", "region", "Date"]).tested.agg(n_t="sum", n="size").reset_index().sort_values(["Federation", "region", "Date"])
md["has_t"] = (md.n_t > 0).astype(int); md["has_u"] = (md.n_t < md.n).astype(int)
def window_any(df, col, days=30):
    out = pd.Series(False, index=df.index)
    for _, g in df.groupby(["Federation", "region"], sort=False):
        d = g.Date.values.astype("datetime64[D]").astype(np.int64); cs = np.concatenate([[0], np.cumsum(g[col].values)])
        out.loc[g.index] = (cs[np.searchsorted(d, d + days, "right")] - cs[np.searchsorted(d, d - days, "left")]) > 0
    return out
md["avail_region30"] = (window_any(md, "has_t") & window_any(md, "has_u")).astype(int)
p = p.merge(md[["Federation", "region", "Date", "avail_region30"]], on=["Federation", "region", "Date"], how="left")

# ---------- federaciones con asignacion obligatoria de regimen (regla fijada en la seccion 3)
rows = []
for f, g in p[p.fed_mixed == 1].groupby("Federation"):
    gu, gt = g[g.tested == 0], g[g.tested == 1]
    rows.append(dict(Federation=f, inscripciones=len(g), pct_con_controles=100 * g.tested.mean(),
                     pct_sin_controles_en_pro_elite=100 * gu.Division.str.contains(STATUS_U).mean() if len(gu) else np.nan,
                     pct_con_controles_en_amateur=100 * gt.Division.str.contains(STATUS_T).mean() if len(gt) else np.nan))
st = pd.DataFrame(rows)
st["asignacion_obligatoria"] = ((st.Federation == "RPS") | (st.pct_sin_controles_en_pro_elite >= 50) | (st.pct_con_controles_en_amateur >= 50)).astype(int)
st["motivo"] = np.where(st.Federation == "RPS", "regla documentada (total Pro)", np.where(st.asignacion_obligatoria == 1, "division de estatus", ""))
st = st.sort_values("inscripciones", ascending=False); st.to_csv(OUT / "v1_federation_status.csv", index=False)
forced = set(st[st.asignacion_obligatoria == 1].Federation)

# ---------- decisiones de la muestra principal
m = p[p.in_main].sort_values(["Name", "k"]).copy()
m["pos"] = m.groupby("Name").cumcount()
g = m.groupby("Name")
for c, s in [("prev_tested", "tested"), ("prev_dots_q", "dots_q"), ("prev_champ", "champ"), ("prev_total", "TotalKg"), ("prev_bw", "BodyweightKg"),
             ("prev_Date_m", "Date"), ("prev_meet_id", "meet_id"), ("prev_age", "Age"), ("prev_event_both", "same_event")]:
    m[c] = g[s].shift(1)
d = m[m.pos >= 1].copy()
d["prev_tested"] = d.prev_tested.astype(int)
d["exp_bin"] = pd.cut(d.pos, [0, 1, 3, 9, np.inf], labels=["1", "2-3", "4-9", ">=10"]).astype(str)
d["gap_m"] = (d.Date - d.prev_Date_m).dt.days / 30.44
d["gap_bin"] = pd.cut(d.gap_m, [-np.inf, 3, 6, 12, np.inf], labels=["<=3", "4-6", "7-12", ">12"]).astype(str)
d["dotsq_c"] = d.prev_dots_q.fillna(0).astype(int).astype(str).replace({"0": "missing"})
d["champ_prev"] = d.prev_champ.fillna(0).astype(int)
d["female"] = (d.Sex == "F").astype(int)
d["stay"] = (d.tested == d.prev_tested).astype(int)
d["forced_fed"] = d.Federation.isin(forced).astype(int)
d["main_event"] = ((d.same_event == 1) & (d.forced_fed == 0)).astype(int)
keep = ["Name", "Sex", "female", "Federation", "Date", "year", "meet_id", "event_id", "cell_id", "ev_type", "prev_meet_id", "venue", "region",
        "MeetCountry", "MeetState", "cid", "tested", "prev_tested", "stay", "pos", "exp_bin", "ageband", "Age", "dotsq_c", "prev_dots_q",
        "champ_prev", "champ", "gap_m", "gap_bin", "same_event", "same_meet", "city_date_fed", "same_event_age", "avail_region30", "forced_fed",
        "main_event", "TotalKg", "prev_total", "prev_bw", "BodyweightKg", "Division", "Dots", "prev_event_both"]
d[keep].to_parquet(DATA / "decisions.parquet", index=False)

# ---------- verificacion empirica de elegibilidad: tiempo hasta cada cambio de regimen dentro de la federacion
rows = []
for f, gg in d[d.stay == 0].groupby("Federation"):
    ut, tu = gg[gg.tested == 1], gg[gg.tested == 0]
    rows.append(dict(Federation=f, cambios=len(gg), pct_a_con_controles=100 * gg.tested.mean(),
                     pct_sin_a_con_en_6m=100 * (ut.gap_m <= 6).mean() if len(ut) else np.nan, pct_sin_a_con_en_12m=100 * (ut.gap_m <= 12).mean() if len(ut) else np.nan,
                     pct_con_a_sin_en_6m=100 * (tu.gap_m <= 6).mean() if len(tu) else np.nan, pct_con_a_sin_en_12m=100 * (tu.gap_m <= 12).mean() if len(tu) else np.nan,
                     mediana_meses_sin_a_con=ut.gap_m.median() if len(ut) else np.nan, mediana_meses_con_a_sin=tu.gap_m.median() if len(tu) else np.nan))
tim = pd.DataFrame(rows).merge(st[["Federation", "asignacion_obligatoria"]], on="Federation", how="left").sort_values("cambios", ascending=False)
tim.to_csv(OUT / "v1_switch_timing.csv", index=False)

# ---------- debuts: primera competencia Raw del panel en una federacion con ambos regimenes (incluye una sola competencia)
b = p[(p.k == 0) & (p.fed_mixed == 1)].copy()
b["forced_fed"] = b.Federation.isin(forced).astype(int)
b["elig24"] = (b.Date <= END - pd.Timedelta(days=730)).astype(int)
b["again24"] = (b.next_Date.notna() & ((b.next_Date - b.Date).dt.days <= 730)).astype(int)
b["one_timer"] = b.next_k.isna().astype(int)
b["dotsq_c"] = b.dots_q.fillna(0).astype(int).astype(str).replace({"0": "missing"})
b["female"] = (b.Sex == "F").astype(int)
b["main_event"] = ((b.same_event == 1) & (b.forced_fed == 0)).astype(int)
b["fed_year"] = b.Federation + "|" + b.year.astype(str)
b[["Name", "Sex", "female", "Federation", "Date", "year", "fed_year", "meet_id", "event_id", "ev_type", "venue", "tested", "ageband", "Age", "dotsq_c",
   "champ", "same_event", "same_meet", "city_date_fed", "forced_fed", "main_event", "elig24", "again24", "one_timer", "in_main"]].to_parquet(DATA / "debuts.parquet", index=False)

# ---------- tipos de evento entre las decisiones principales y conteos
et = d[d.main_event == 1].groupby(["ev_type"]).size().rename("decisiones").reset_index()
et["pct"] = 100 * et.decisiones / et.decisiones.sum()
et.to_csv(OUT / "v1_event_types.csv", index=False)
fedmain = d[d.main_event == 1].Federation.value_counts()
rows = [("decisiones de la muestra principal", len(d)), ("levantadores con decisiones", d.Name.nunique()),
        ("decisiones en eventos con ambos regimenes (mismo sexo)", int(d.same_event.sum())),
        ("decisiones en eventos con ambos regimenes, sin federaciones con asignacion obligatoria (muestra principal)", int(d.main_event.sum())),
        ("levantadores en la muestra principal", d[d.main_event == 1].Name.nunique()),
        ("eventos en la muestra principal", d[d.main_event == 1].event_id.nunique()),
        ("federaciones en la muestra principal", d[d.main_event == 1].Federation.nunique()),
        ("decisiones principales en USPA (%)", 100 * fedmain.get("USPA", 0) / fedmain.sum()),
        ("decisiones con ambos regimenes en el registro unico (mismo sexo)", int(d.same_meet.sum())),
        ("decisiones con coincidencia de ciudad, fecha y federacion", int(d.city_date_fed.sum())),
        ("decisiones con ambos regimenes en el evento por sexo y franja de edad", int(d.same_event_age.sum())),
        ("decisiones con ambos regimenes en la region +-30 dias", int(d.avail_region30.fillna(0).sum())),
        ("federaciones con asignacion obligatoria", len(forced)),
        ("meses medianos entre competencias, sin cambio de regimen", float(d[d.stay == 1].gap_m.median())),
        ("debuts en federaciones con ambos regimenes", len(b)), ("debuts en eventos con ambos regimenes, sin asignacion obligatoria", int(b.main_event.sum())),
        ("de ellos, una sola competencia en el panel", int(b[b.main_event == 1].one_timer.sum()))]
cnt = pd.DataFrame(rows, columns=["concepto", "valor"]); cnt.to_csv(OUT / "v1_sample_counts.csv", index=False)
print(cnt.to_string(index=False))
print(et.round(1).to_string(index=False))
print(st.head(25).round(1).to_string(index=False))
print(tim.head(12).round(1).to_string(index=False))
print("forced:", sorted(forced))
print("rows without meet_id in the panel:", int(p.meet_id.isna().sum()), "| decisions with missing age band:", int((d.ageband == "missing").sum()))
