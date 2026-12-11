"""p02_persistence.py - persistencia donde cambiar de regimen es accesible y dependencia de estado.

Entrada: data/decisions.parquet (p01_decisions.py) y data/base_panel.parquet del proyecto (secuencias de la prueba de cuatro competencias).
Salidas (output/): p1_stay_rates.csv, p1_stay_rates_year.csv, p1_opportunity_series.csv, p1_ladder.csv, p1_robustness.csv, p1_seq4.csv
Especificacion: la preespecificacion (Supplementary Note 1), secciones 4 y 5, y enmienda 1 (puntos 1 y 2). Principal = columna (5) de la escalera: modelo lineal
de probabilidad de competir con controles sobre el regimen previo, efectos fijos de evento y controles fijados de antemano, errores
agrupados por levantador, decisiones en eventos con ambos regimenes para el sexo del levantador, sin federaciones con asignacion obligatoria.
"""
import os, sys, warnings
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *
import pyfixest as pf
warnings.filterwarnings("ignore", category=UserWarning)

d = pd.read_parquet(DATA / "decisions.parquet")
nf = d[d.forced_fed == 0]
s0 = d[d.main_event == 1]
s = drop_singletons(s0, "event_id")          # muestra comun de la escalera: eventos con dos o mas decisiones

# ---------- tasas de permanencia por regimen previo
rows = []
for lab, sub in [("same-event options", s0), ("other decisions", nf[nf.same_event == 0]), ("all decisions", nf)]:
    for prev, v in [("tested", 1), ("untested", 0), ("any", None)]:
        x = sub if v is None else sub[sub.prev_tested == v]
        mm, se, n = prop_cluster(x.stay, x.Name)
        rows.append(dict(sample=lab, previous=prev, stay_rate=100 * mm, se=100 * se, n=n, lifters=x.Name.nunique()))
pd.DataFrame(rows).to_csv(OUT / "p1_stay_rates.csv", index=False)
yr = s0.groupby(["year", "prev_tested"]).agg(n=("stay", "size"), stay_rate=("stay", "mean")).reset_index()
yr["stay_rate"] *= 100; yr.to_csv(OUT / "p1_stay_rates_year.csv", index=False)
ser = nf.groupby("year").agg(decisions=("stay", "size"), pct_same_event=("same_event", "mean"), pct_tested=("tested", "mean"), stay_rate=("stay", "mean")).reset_index()
for c in ["pct_same_event", "pct_tested", "stay_rate"]:
    ser[c] *= 100
ser.to_csv(OUT / "p1_opportunity_series.csv", index=False)

# ---------- escalera (1) a (5) en la muestra comun
specs = [("(1)", "tested ~ prev_tested", "none"), ("(2)", f"tested ~ prev_tested + {CONTROLS}", "none"),
         ("(3)", f"tested ~ prev_tested + {CONTROLS} | venue", "venue"), ("(4)", f"tested ~ prev_tested + {CONTROLS} | venue + year", "venue + year"),
         ("(5)", f"tested ~ prev_tested + {CONTROLS} | event_id", "event")]
lad = []
for col, fml, fe in specs:
    fit = pf.feols(fml, data=s, vcov={"CRV1": "Name"}, fixef_rm="none")
    r = est(fit, "prev_tested"); r.update(column=col, fe=fe, controls=int("C(Sex)" in fml), lifters=s.Name.nunique(), events=s.event_id.nunique(),
                                           r2=float(fit._r2), r2_within=float(fit._r2_within) if fit._has_fixef else np.nan)
    lad.append(r)
lad = pd.DataFrame(lad); lad.to_csv(OUT / "p1_ladder.csv", index=False)

# ---------- robustez fijada de antemano (y exploratorios rotulados)
def run(label, data, fe, vc="Name", kind="pre-specified"):
    data = drop_singletons(data, [f.strip() for f in fe.split("+")])
    fit = pf.feols(f"tested ~ prev_tested + {CONTROLS} | {fe}", data=data, vcov={"CRV1": vc}, fixef_rm="none")
    r = est(fit, "prev_tested"); r.update(check=label, kind=kind, fe=fe, cluster=vc, lifters=data.Name.nunique(), groups=data[fe.split("+")[0].strip()].nunique(),
                                           stay_tested=100 * data[data.prev_tested == 1].stay.mean(), stay_untested=100 * data[data.prev_tested == 0].stay.mean())
    return r
rob = [run("main specification (column 5)", s0, "event_id"),
       run("same city, date and federation", nf[nf.city_date_fed == 1], "cell_id"),
       run("single records with both regimes", nf[nf.same_meet == 1], "meet_id"),
       run("both regimes for the same sex and age band", nf[nf.same_event_age == 1], "event_id"),
       run("including federations with forced assignment", d[d.same_event == 1], "event_id"),
       run("errors clustered by event", s0, "event_id", vc="event_id"),
       run("event and person fixed effects (biased towards zero)", s0, "event_id + Name"),
       run("USPA only", s0[s0.Federation == "USPA"], "event_id", kind="exploratory"),
       run("federations other than USPA", s0[s0.Federation != "USPA"], "event_id", kind="exploratory"),
       run("Tested/Open pairs only", s0[s0.ev_type == "pair of single-regime records"], "event_id", kind="exploratory")]
rob = pd.DataFrame(rob); rob.to_csv(OUT / "p1_robustness.csv", index=False)

# ---------- prueba de cuatro competencias: original y restringida a opciones en el mismo evento en las competencias 2 a 4
pm = pd.read_parquet(PIC / "data" / "base_panel.parquet", columns=["Name", "k", "untested", "in_main"])
pm = pm[pm.in_main].sort_values(["Name", "k"]); pm["pos"] = pm.groupby("Name").cumcount()
u = pm[pm.pos <= 3].pivot(index="Name", columns="pos", values="untested")[[0, 1, 2, 3]].dropna().astype(int)
flag = d[d.pos <= 3].pivot(index="Name", columns="pos", values="main_event").reindex(u.index)[[1, 2, 3]].fillna(0).astype(int)
sq = pd.DataFrame(seq4(u, "within federation, all sequences (original)") + seq4(u[flag.all(axis=1)], "meets 2 to 4 at same-event options"))
sq.to_csv(OUT / "p1_seq4.csv", index=False)

print(pd.read_csv(OUT / "p1_stay_rates.csv").round(2).to_string(index=False))
print(lad[["column", "coef", "se", "p", "N", "G", "lifters", "events", "r2"]].round(4).to_string(index=False))
print(rob[["check", "kind", "coef", "se", "p", "N", "lifters", "groups", "stay_tested", "stay_untested"]].round(3).to_string(index=False))
print(sq.round(3).to_string(index=False))
print(ser.round(1).to_string(index=False))
