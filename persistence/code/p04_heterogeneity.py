"""p04_heterogeneity.py - heterogeneidad de la persistencia y primeras elecciones de los debutantes.

Entrada: data/decisions.parquet y data/debuts.parquet (p01_decisions.py).
Salidas (output/): h1_gaps.csv (brecha de persistencia por grupo), h1_tests.csv (pruebas conjuntas por dimension con Holm),
  h1_contrasts.csv (diferencias respecto del grupo de referencia con valores q de Benjamini-Hochberg), h1_stay_by_group.csv,
  h2_debut_model.csv, h2_debut_tests.csv, h2_debut_means.csv, h2_debut_return.csv, h2_debut_level.csv, h2_debut_2013.csv,
  h2_novice_vs_experienced.csv
Especificacion: la preespecificacion (Supplementary Note 1), secciones 6 y 7, y enmienda 1 (punto 5).
"""
import os, re, sys, warnings
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *
import pyfixest as pf
warnings.filterwarnings("ignore", category=UserWarning)

d = pd.read_parquet(DATA / "decisions.parquet")
s = drop_singletons(d[d.main_event == 1], "event_id")          # misma muestra que la columna (5)
s["dots"] = s.dotsq_c
s["level"] = np.where(s.champ_prev == 1, "championship", "other")
DIMS = [("sex", "Sex", "M", ["F"]), ("age", "ageband", "24-39", ["<=23", ">=40"]), ("experience", "exp_bin", "1", ["2-3", "4-9", ">=10"]),
        ("strength", "dots", "1", ["2", "3", "4", "5"]), ("competitive level", "level", "other", ["championship"])]
LAB = {"M": "men", "F": "women", "<=23": "23 or younger", "24-39": "24 to 39", ">=40": "40 or older", "1": "1 previous meet", "2-3": "2 to 3",
       "4-9": "4 to 9", ">=10": "10 or more", "championship": "previous meet a championship", "other": "other previous meet"}
gaps, tests, contr = [], [], []
for dim, var, ref, levels in DIMS:
    x = s[s[var].isin([ref] + levels)].copy()                       # sin Mx (4 decisiones), sin edad o fuerza faltante en su dimension
    terms = []
    for L in levels:
        t = "ix_" + re.sub(r"[^a-z0-9]", "_", f"{var}_{L}".lower()); x[t] = x.prev_tested * (x[var] == L); terms.append(t)
    extra = " + C(level)" if var == "level" else ""
    fit = pf.feols(f"tested ~ prev_tested + {' + '.join(terms)} + {CONTROLS}{extra} | event_id", data=x, vcov={"CRV1": "Name"}, fixef_rm="none")
    w = wald(fit, terms); tests.append(dict(dimension=dim, F=w["F"], df1=w["df1"], df2=w["df2"], p=w["p"], N=int(fit._N)))
    r = est(fit, "prev_tested")
    gaps.append(dict(dimension=dim, group=LAB.get(ref, ref), level=ref, gap=r["coef"], se=r["se"], n=int((x[var] == ref).sum()), reference=1))
    for L, t in zip(levels, terms):
        lc = lincom(fit, {"prev_tested": 1, t: 1}); e = est(fit, t)
        gaps.append(dict(dimension=dim, group=LAB.get(L, f"quintile {L}" if var == "dots" else L), level=L, gap=lc["coef"], se=lc["se"], n=int((x[var] == L).sum()), reference=0))
        lab = f"quintile {L} vs quintile {ref}" if var == "dots" else f"{LAB.get(L, L)} vs {LAB.get(ref, ref)}"
        contr.append(dict(dimension=dim, contrast=lab, level=L, diff=e["coef"], se=e["se"], p=e["p"]))
gaps = pd.DataFrame(gaps); gaps.loc[gaps.dimension == "strength", "group"] = "quintile " + gaps.loc[gaps.dimension == "strength", "level"]
tests = pd.DataFrame(tests); tests["p_holm"] = holm(tests.p)
contr = pd.DataFrame(contr); contr["q_bh"] = bh(contr.p)
gaps.to_csv(OUT / "h1_gaps.csv", index=False); tests.to_csv(OUT / "h1_tests.csv", index=False); contr.to_csv(OUT / "h1_contrasts.csv", index=False)
rows = []
for dim, var, ref, levels in DIMS:
    for L in [ref] + levels:
        for v in [1, 0]:
            y = s[(s[var] == L) & (s.prev_tested == v)]
            rows.append(dict(dimension=dim, level=L, previous="tested" if v else "untested", stay_rate=100 * y.stay.mean(), n=len(y)))
pd.DataFrame(rows).to_csv(OUT / "h1_stay_by_group.csv", index=False)

# ---------- debutantes (incluye a quienes compitieron una sola vez)
b0 = pd.read_parquet(DATA / "debuts.parquet")
b0 = b0[b0.main_event == 1].copy()
def debut_fit(bb):
    bb = drop_singletons(bb[bb.Sex.isin(["M", "F"])], "event_id")
    fit = pf.feols("tested ~ C(Sex, Treatment('M')) + C(ageband, Treatment('24-39')) + C(dotsq_c, Treatment('1')) | event_id", data=bb,
                   vcov={"CRV1": "event_id"}, fixef_rm="none")
    return fit, bb
fit, b = debut_fit(b0)
co = pd.DataFrame(dict(term=fit._coefnames, coef=fit.coef().values, se=fit.se().values, p=fit.pvalue().values)); co["N"] = fit._N; co["events"] = b.event_id.nunique()
co.to_csv(OUT / "h2_debut_model.csv", index=False)
nm = list(fit._coefnames)
groups = {"sex": [t for t in nm if "Sex" in t], "age": [t for t in nm if "ageband" in t and "missing" not in t],
          "strength": [t for t in nm if "dotsq_c" in t and "missing" not in t]}
dt = []
for k, ts in groups.items():
    w = wald(fit, ts); dt.append(dict(characteristic=k, F=w["F"], df1=w["df1"], df2=w["df2"], p=w["p"]))
dt = pd.DataFrame(dt); dt["p_holm"] = holm(dt.p); dt["N"] = fit._N; dt["events"] = b.event_id.nunique(); dt.to_csv(OUT / "h2_debut_tests.csv", index=False)
# nivel competitivo del evento de debut: modelo complementario con efectos fijos de federacion por anio (descriptivo)
bl = drop_singletons(b0[b0.Sex.isin(["M", "F"])], "fed_year")
fl = pf.feols("tested ~ champ + C(Sex) + C(ageband) + C(dotsq_c) | fed_year", data=bl, vcov={"CRV1": "event_id"}, fixef_rm="none")
r = est(fl, "champ"); r.update(N=int(fl._N), fed_years=bl.fed_year.nunique(), share_champ=100 * bl.champ.mean()); pd.DataFrame([r]).to_csv(OUT / "h2_debut_level.csv", index=False)
# robustez: debuts desde 2013
f13, b13 = debut_fit(b0[b0.year >= 2013])
pd.DataFrame(dict(term=f13._coefnames, coef=f13.coef().values, se=f13.se().values, p=f13.pvalue().values, N=f13._N)).to_csv(OUT / "h2_debut_2013.csv", index=False)
# proporcion que debuta con controles por grupo (descriptiva)
rows = [dict(characteristic="all", level="all", pct_tested=100 * b.tested.mean(), n=len(b))]
for k, var in [("sex", "Sex"), ("age", "ageband"), ("strength", "dotsq_c"), ("level", "champ"), ("year", "year")]:
    for L, gg in b.groupby(var):
        rows.append(dict(characteristic=k, level=str(L), pct_tested=100 * gg.tested.mean(), n=len(gg)))
pd.DataFrame(rows).to_csv(OUT / "h2_debut_means.csv", index=False)
# vuelta a competir en 24 meses segun el regimen del debut (debuts con 24 meses de seguimiento posible)
e = b[b.elig24 == 1]
rows = []
for v in [1, 0]:
    gg = e[e.tested == v]; rows.append(dict(debut="tested" if v else "untested", pct_return24=100 * gg.again24.mean(), pct_one_timer=100 * gg.one_timer.mean(), n=len(gg)))
ee = drop_singletons(e, "event_id")
fr = pf.feols("again24 ~ tested + C(Sex) + C(ageband) + C(dotsq_c) | event_id", data=ee, vcov={"CRV1": "event_id"}, fixef_rm="none")
r = est(fr, "tested"); rows.append(dict(debut="difference tested minus untested, event fixed effects", pct_return24=100 * r["coef"], se=100 * r["se"], p=r["p"], n=r["N"]))
pd.DataFrame(rows).to_csv(OUT / "h2_debut_return.csv", index=False)
# debutantes frente a experimentados en los mismos eventos: proporcion con controles por experiencia y regimen previo
rows = [dict(group="debut (first meet)", pct_tested=100 * b.tested.mean(), n=len(b))]
for L in ["1", "2-3", "4-9", ">=10"]:
    for v in [1, 0]:
        gg = s[(s.exp_bin == L) & (s.prev_tested == v)]
        rows.append(dict(group=f"{L} previous meets, last {'tested' if v else 'untested'}", pct_tested=100 * gg.tested.mean(), n=len(gg)))
pd.DataFrame(rows).to_csv(OUT / "h2_novice_vs_experienced.csv", index=False)

print(gaps.round(3).to_string(index=False)); print(tests.round(4).to_string(index=False)); print(contr.round(4).to_string(index=False))
print(co.round(4).to_string(index=False)); print(dt.round(4).to_string(index=False)); print(pd.read_csv(OUT / "h2_debut_level.csv").round(4).to_string(index=False))
print(pd.read_csv(OUT / "h2_debut_means.csv").round(1).to_string(index=False)); print(pd.read_csv(OUT / "h2_debut_return.csv").round(3).to_string(index=False))
print(pd.read_csv(OUT / "h2_novice_vs_experienced.csv").round(1).to_string(index=False))
print(pd.read_csv(OUT / "h2_debut_2013.csv").round(4).to_string(index=False))
