"""p03_stay_decomposition.py - chequeos descriptivos agregados despues de ver los resultados (EXPLORATORIO, no preespecificado).

1. Descomposicion del aumento de la proporcion de decisiones que mantienen el regimen previo (serie de p1_opportunity_series.csv).
   Celdas: tipo de decision (evento con ambos regimenes para el sexo del levantador / otra decision / sin lugar registrado, que no se puede
   asignar a un evento) x regimen de la competencia previa, en las decisiones fuera de federaciones con asignacion obligatoria (la misma base
   que la serie, de modo que el agregado coincide con ella). Desplazamiento y participacion con ponderaciones de punto medio:
   composicion = sum (w1 - w0)(s0 + s1)/2; dentro de celdas = sum (s1 - s0)(w0 + w1)/2; la suma reproduce exactamente el cambio agregado.
2. Brecha bruta de persistencia (permanencia tras testeada + permanencia tras no testeada - 100) en eventos con ambos regimenes y en las
   demas decisiones, y direccion de los cambios de regimen (proporcion de cambios que son hacia el regimen testeado).
3. Decisiones sin lugar registrado: cuantas son y cuantas ocurren en un unico registro de competencia con ambos regimenes; robustez del
   modelo principal agregando esos registros unicos como eventos propios (la definicion escrita cuenta todo registro unico como evento).
Entrada: data/decisions.parquet. Salidas: output/p1_stay_cells.csv, p1_stay_shiftshare.csv, p1_stay_gap_raw.csv, p1_switch_direction.csv,
p1_noloc_counts.csv, p1_robust_noloc.csv.
"""
import os, sys, warnings
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *
import pyfixest as pf
warnings.filterwarnings("ignore", category=UserWarning)

d = pd.read_parquet(DATA / "decisions.parquet")
nf = d[d.forced_fed == 0].copy()
s0 = d[d.main_event == 1].copy()
nf["vtype"] = nf.same_event.fillna(-1).astype(int)          # 1 ambos regimenes, 0 otra decision, -1 sin lugar registrado

# ---------- 1. descomposicion de la permanencia agregada
cells = nf.groupby(["year", "vtype", "prev_tested"]).agg(n=("stay", "size"), stay=("stay", "mean")).reset_index()
cells["w"] = cells.n / cells.groupby("year").n.transform("sum"); cells["stay"] *= 100
cells.to_csv(OUT / "p1_stay_cells.csv", index=False)
rows = []
for y0, y1 in [(2022, 2026), (2023, 2026)]:
    a = cells[cells.year == y0].set_index(["vtype", "prev_tested"]); b = cells[cells.year == y1].set_index(["vtype", "prev_tested"])
    a, b = a.align(b, fill_value=0)
    S0, S1 = (a.w * a.stay).sum(), (b.w * b.stay).sum()
    comp = ((b.w - a.w) * (a.stay + b.stay) / 2).sum(); within = ((b.stay - a.stay) * (a.w + b.w) / 2).sum()
    rows += [dict(period=f"{y0}-{y1}", component=k, value=v) for k, v in
             [("stay_start", S0), ("stay_end", S1), ("change", S1 - S0), ("composition", comp), ("within", within),
              ("composition_share_pct", 100 * comp / (S1 - S0))]]
pd.DataFrame(rows).to_csv(OUT / "p1_stay_shiftshare.csv", index=False)

# ---------- 2. brecha bruta y direccion de los cambios
st = pd.read_csv(OUT / "p1_stay_rates.csv").set_index(["sample", "previous"])
pd.DataFrame([dict(sample=s_, raw_gap=st.loc[(s_, "tested"), "stay_rate"] + st.loc[(s_, "untested"), "stay_rate"] - 100)
              for s_ in ["same-event options", "other decisions"]]).to_csv(OUT / "p1_stay_gap_raw.csv", index=False)
dirn = []
for lab, sub in [("same-event options", s0), ("other decisions", nf[nf.same_event == 0])]:
    sw = sub[sub.stay == 0]
    dirn.append(dict(sample=lab, switches=len(sw), into_tested=int((sw.prev_tested == 0).sum()), pct_into_tested=100 * (sw.prev_tested == 0).mean(),
                     pct_prev_tested=100 * sub.prev_tested.mean()))
pd.DataFrame(dirn).to_csv(OUT / "p1_switch_direction.csv", index=False)

# ---------- 3. decisiones sin lugar registrado y robustez con registros unicos sin lugar
noloc = nf[nf.event_id.isna()]
pd.DataFrame([dict(n_nf=len(nf), n_noloc=len(noloc), pct_noloc=100 * len(noloc) / len(nf), n_noloc_both=int((noloc.same_meet == 1).sum()))]
             ).to_csv(OUT / "p1_noloc_counts.csv", index=False)
extra = noloc[noloc.same_meet == 1].copy(); extra["ev2"] = "m" + extra.meet_id.astype(str)
s0["ev2"] = "e" + s0.event_id.astype(str)
data = drop_singletons(pd.concat([s0, extra], ignore_index=True), ["ev2"])
fit = pf.feols(f"tested ~ prev_tested + {CONTROLS} | ev2", data=data, vcov={"CRV1": "Name"}, fixef_rm="none")
r = est(fit, "prev_tested")
r.update(check="main definition plus single records without a recorded location", kind="exploratory", fe="event_id", cluster="Name",
         lifters=data.Name.nunique(), groups=data.ev2.nunique(), stay_tested=100 * data[data.prev_tested == 1].stay.mean(),
         stay_untested=100 * data[data.prev_tested == 0].stay.mean())
pd.DataFrame([r]).to_csv(OUT / "p1_robust_noloc.csv", index=False)

print(pd.read_csv(OUT / "p1_stay_shiftshare.csv").round(2).to_string(index=False))
print(pd.read_csv(OUT / "p1_stay_gap_raw.csv").round(2).to_string(index=False))
print(pd.DataFrame(dirn).round(2).to_string(index=False))
print(pd.read_csv(OUT / "p1_noloc_counts.csv").round(2).to_string(index=False))
print(pd.DataFrame([r]).round(4).to_string(index=False))
