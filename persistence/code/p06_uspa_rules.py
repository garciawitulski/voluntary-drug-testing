"""p06_uspa_rules.py - cambios reglamentarios de USPA (1/1/2023 y 13/3/2024) como ampliaciones de la opcion de cambiar.

Primera etapa: proporcion trimestral de eventos de USPA con ambos regimenes el mismo dia en la misma ciudad y de decisiones de la
muestra principal en USPA con ambos regimenes en el evento. Diseno principal: estudio de eventos apilado por sede (ciudad). La fecha
de tratamiento de cada sede es su primer dia, desde el 1/1/2023, con competencias de USPA de ambos regimenes en la ciudad; se excluyen
las sedes con un dia asi antes de 2023. Cohorte tratada: levantadores de la muestra principal con primera federacion USPA cuya ultima
competencia de USPA antes de la fecha fue en la sede, dentro de los 365 dias previos. Controles: las mismas cohortes de sedes sin dia
combinado hasta 365 dias despues de la fecha (incluidas las que nunca lo tuvieron). Resultados por persona y semestre relativo
(-2, -1, 0, 1): compite (cualquier competencia Raw del panel); compite en el regimen opuesto al de su ultima competencia de USPA previa;
compite con controles; compite sin controles. Efectos fijos de persona por pila y de semestre por pila; errores agrupados por sede.
Estimando principal: promedio de los semestres 0 y 1; Holm sobre los cuatro resultados; diagnostico: semestre -2.
Entrada: data/base_panel.parquet del proyecto, data/events.parquet, data/decisions.parquet.
Salidas (output/): r1_first_stage.csv, r1_combined_days.csv, r1_adoption.csv, r1_stacks.csv, r1_event_study.csv, r1_main.csv
Especificacion: la preespecificacion (Supplementary Note 1), seccion 9, y enmienda 1 (punto 7).
"""
import os, sys, warnings
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *
import pyfixest as pf
warnings.filterwarnings("ignore", category=UserWarning)
R1, R2 = pd.Timestamp("2023-01-01"), pd.Timestamp("2024-03-13")

p = pd.read_parquet(PIC / "data" / "base_panel.parquet", columns=["Name", "Federation", "Date", "meet_id", "untested", "cid", "in_main", "MeetCountry"])
for c in ["Name", "Federation", "cid", "MeetCountry"]:
    p[c] = p[c].astype(str).replace({"nan": "", "None": ""})
p["tested"] = 1 - p.untested.astype(int)
END = p.Date.max()
ev = pd.read_parquet(DATA / "events.parquet")
d = pd.read_parquet(DATA / "decisions.parquet")

# ---------- primera etapa por trimestre
u = p[p.Federation == "USPA"]
day = u[u.cid != ""].groupby(["Date", "cid"]).tested.agg(t="sum", n="size").reset_index()
day["combined"] = ((day.t > 0) & (day.t < day.n)).astype(int); day["q"] = day.Date.dt.to_period("Q")
uev = ev[ev.Federation == "USPA"].drop_duplicates("event_id").assign(q=lambda x: x.Date.dt.to_period("Q"))
du = d[(d.Federation == "USPA")].assign(q=lambda x: x.Date.dt.to_period("Q"))
fs = day.groupby("q").agg(city_days=("combined", "size"), pct_city_days_combined=("combined", "mean")).join(
     uev.groupby("q").agg(events=("ev_both", "size"), pct_events_both=("ev_both", "mean"))).join(
     du.groupby("q").agg(decisions=("same_event", "size"), pct_decisions_same_event=("same_event", "mean"), pct_tested=("tested", "mean"), stay_rate=("stay", "mean"))).reset_index()
for c in ["pct_city_days_combined", "pct_events_both", "pct_decisions_same_event", "pct_tested", "stay_rate"]:
    fs[c] *= 100
fs["q"] = fs.q.astype(str); fs.to_csv(OUT / "r1_first_stage.csv", index=False)
day[day.combined == 1].groupby(day.Date.dt.year).size().rename("combined_city_days").reset_index().rename(columns={"Date": "year"}).to_csv(OUT / "r1_combined_days.csv", index=False)

# ---------- fechas de tratamiento por sede
first = day[day.combined == 1].groupby("cid").Date.min()
pre = set(first[first < R1].index)
T = day[(day.combined == 1) & (day.Date >= R1) & ~day.cid.isin(pre)].groupby("cid").Date.min()
adopt = pd.DataFrame({"year": T.dt.year}).value_counts().rename("venues").reset_index().sort_values("year")
adopt.loc[len(adopt)] = ["before 2023 (excluded)", len(pre)]; adopt.to_csv(OUT / "r1_adoption.csv", index=False)
venues_all = set(u[u.cid != ""].cid) - pre

# ---------- cohortes: levantadores de la muestra principal con primera federacion USPA
main_uspa = set(p[p.in_main & (p.Federation == "USPA")].Name)
uu = u[u.Name.isin(main_uspa) & (u.cid != "")].sort_values(["Name", "Date"])
allm = p[p.Name.isin(main_uspa)][["Name", "Date", "tested"]]
stacks, rows = [], []
for v, tv in T.sort_values().items():
    if tv > END - pd.Timedelta(days=365):
        continue
    ctrl_venues = {w for w in venues_all if w != v and (w not in T.index or T[w] > tv + pd.Timedelta(days=365))}
    last = uu[(uu.Date < tv) & (uu.Date >= tv - pd.Timedelta(days=365))].groupby("Name").tail(1)
    tr = last[last.cid == v]; co = last[last.cid.isin(ctrl_venues)]
    if tr.empty or co.empty:
        continue
    coh = pd.concat([tr.assign(treat=1), co.assign(treat=0)])[["Name", "cid", "tested", "treat"]].rename(columns={"tested": "r0", "cid": "anchor"})
    mm = allm[allm.Name.isin(coh.Name) & (allm.Date >= tv - pd.Timedelta(days=365)) & (allm.Date < tv + pd.Timedelta(days=365))].copy()
    mm["rel"] = np.floor((mm.Date - tv).dt.days / 182.5).astype(int).clip(-2, 1)
    mm = mm.merge(coh[["Name", "r0"]], on="Name")
    mm["unt"] = 1 - mm.tested; mm["opp"] = (mm.tested != mm.r0).astype(int)
    agg = mm.groupby(["Name", "rel"]).agg(tested=("tested", "max"), untested=("unt", "max"), switch=("opp", "max")).reset_index()
    grid = coh.assign(key=1).merge(pd.DataFrame({"rel": [-2, -1, 0, 1], "key": 1}), on="key").drop(columns="key")
    g = grid.merge(agg, on=["Name", "rel"], how="left")
    g["compete"] = g.tested.notna().astype(int)
    for c in ["tested", "untested", "switch"]:
        g[c] = g[c].fillna(0).astype(int)
    g["stk"] = v; g["tv"] = tv; stacks.append(g)
    rows.append(dict(venue=v, date=tv.date(), treated_lifters=len(tr), control_lifters=len(co), control_venues=len(ctrl_venues)))
S = pd.concat(stacks, ignore_index=True)
pd.DataFrame(rows).to_csv(OUT / "r1_stacks.csv", index=False)
S["pid_stack"] = S.Name + "|" + S["stk"]; S["rel_stack"] = S.rel.astype(str) + "|" + S["stk"]
for k, nm in [(-2, "D_m2"), (0, "D_0"), (1, "D_1")]:
    S[nm] = S.treat * (S.rel == k)
es, main = [], []
for y in ["switch", "compete", "tested", "untested"]:
    fit = pf.feols(f"{y} ~ D_m2 + D_0 + D_1 | pid_stack + rel_stack", data=S, vcov={"CRV1": "anchor"}, fixef_rm="none")
    for nm, k in [("D_m2", -2), ("D_0", 0), ("D_1", 1)]:
        r = est(fit, nm); r.update(outcome=y, rel=k); es.append(r)
    es.append(dict(outcome=y, rel=-1, coef=0.0, se=0.0))
    lc = lincom(fit, {"D_0": 0.5, "D_1": 0.5})
    pre_mean = S[(S.treat == 1) & (S.rel == -1)][y].mean()
    main.append(dict(outcome=y, coef=lc["coef"], se=lc["se"], p=lc["p"], N=int(fit._N), clusters=int(min(fit._G)), pre_mean_treated=pre_mean,
                     stacks=S["stk"].nunique(), treated_lifters=S[S.treat == 1].pid_stack.nunique(), control_person_stacks=S[S.treat == 0].pid_stack.nunique()))
main = pd.DataFrame(main); main["p_holm"] = holm(main.p)
pd.DataFrame(es).to_csv(OUT / "r1_event_study.csv", index=False); main.to_csv(OUT / "r1_main.csv", index=False)
print(fs.tail(20).round(1).to_string(index=False)); print(adopt.to_string(index=False))
print(pd.DataFrame(rows).describe().round(1).to_string()); print(len(rows), "stacks")
print(pd.DataFrame(es).round(4).to_string(index=False)); print(main.round(4).to_string(index=False))
