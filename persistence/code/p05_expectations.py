"""p05_expectations.py - posicion competitiva esperada en cada regimen y eleccion del regimen.

Adapta el calculo del estudio de factibilidad del proyecto a la muestra principal (dentro de la federacion). Para cada decision el
rendimiento predicho es el total de la competencia anterior. La distribucion de referencia de cada regimen son los totales de otras
personas de la misma federacion en los 730 dias previos al mes de la decision, del mismo sexo, categoria de peso IPF (por el peso de la
competencia anterior) y franja de edad; con menos de 15 totales se usa federacion x sexo x categoria y luego federacion x sexo. Se
excluyen los totales propios. Medidas por regimen: percentil esperado; probabilidad de ganar con el tamanio mediano de las divisiones
(competencia x sexo x categoria) de ese regimen en la federacion y la ventana; probabilidad de record (superar el mejor total previo
del regimen en la federacion para sexo y categoria, con el total ~ Normal(total previo + cambio medio, desvio del cambio) por tramo de
experiencia, estimados con los anios anteriores al de la decision). Delta = con controles - sin controles, en puntos porcentuales.
Entrada: data/base_panel.parquet del proyecto, data/decisions.parquet. Salidas: data/e1_decisions.parquet; output/e1_summary.csv,
  e1_main.csv, e1_ladder.csv, e1_complement.csv, e1_bins.csv
Especificacion: la preespecificacion (Supplementary Note 1), seccion 8, y enmienda 1 (punto 6).
"""
import os, sys, warnings
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *
import pyfixest as pf
from scipy.stats import norm
warnings.filterwarnings("ignore", category=UserWarning)
MIN_CELL, WIN = 15, 730
BINS = {"M": [0, 59, 66, 74, 83, 93, 105, 120, np.inf], "F": [0, 47, 52, 57, 63, 69, 76, 84, np.inf]}
AGE = {"<=23": 0, "24-39": 1, ">=40": 2, "missing": 3}

def wclass(sex, bw):
    out = np.full(len(bw), -1)
    for s_, b in BINS.items():
        ix = (sex == s_) & np.isfinite(bw); out[ix] = np.digitize(bw[ix], b[1:-1])
    return out

e = pd.read_parquet(PIC / "data" / "base_panel.parquet", columns=["Name", "Sex", "Federation", "Date", "meet_id", "TotalKg", "BodyweightKg", "Age", "untested"])
for c in ["Name", "Sex", "Federation"]:
    e[c] = e[c].astype(str)
e = e[e.Sex.isin(["M", "F"]) & e.TotalKg.notna() & (e.TotalKg > 0) & e.BodyweightKg.notna()].copy()
e["tested"] = 1 - e.untested.astype(int)
e["cls"] = wclass(e.Sex.values, e.BodyweightKg.astype(float).values)
e["ageband"] = pd.cut(e.Age, [-np.inf, 23.999, 39.999, np.inf], labels=["<=23", "24-39", ">=40"]).astype(object).fillna("missing")
e = e[e.cls >= 0].reset_index(drop=True); e["_i"] = np.arange(len(e))

d = pd.read_parquet(DATA / "decisions.parquet")
d = d[(d.forced_fed == 0) & d.Sex.isin(["M", "F"]) & d.prev_total.notna() & d.prev_bw.notna()].copy().reset_index(drop=True)
d["cls"] = wclass(d.Sex.values, d.prev_bw.astype(float).values)
d = d[d.cls >= 0].reset_index(drop=True)
d["mon"] = d.Date.dt.to_period("M"); d["did"] = np.arange(len(d)); d["P"] = d.prev_total.astype(float)
FED = {f: i for i, f in enumerate(sorted(set(e.Federation) | set(d.Federation)))}
def codes(df):
    return (df.Federation.map(FED).values.astype(np.int64), (df.Sex.values == "F").astype(np.int64), df.cls.values.astype(np.int64),
            df.ageband.map(AGE).fillna(3).values.astype(np.int64))
def cellkey(c, li):
    fd, sx, cl, ag = c
    ag = ag if li == 0 else np.full_like(ag, 9); cl = cl if li in (0, 1) else np.full_like(cl, 9)
    return ((fd * 10 + sx) * 10 + cl) * 10 + ag
e_codes = codes(e); d_codes = codes(d)

def rank_counts(ref_keys, ref_vals, dec_keys, dec_vals):
    """Para cada decision: n de referencia en su celda, cuantos totales son menores y cuantos iguales (como en f05)."""
    rk = pd.Series(ref_keys); dk = pd.Series(dec_keys)
    cds, uniq = pd.factorize(pd.concat([rk, dk], ignore_index=True)); rc, dc = cds[:len(rk)], cds[len(rk):]
    n = np.bincount(rc, minlength=len(uniq))[dc]
    def cnt(side):
        kv = np.concatenate([rc, dc]); vv = np.concatenate([ref_vals, dec_vals])
        tp = np.concatenate([np.zeros(len(rc)), np.ones(len(dc))]) if side == "le" else np.concatenate([np.ones(len(rc)), np.zeros(len(dc))])
        o = np.lexsort((tp, vv, kv)); isref = np.concatenate([np.ones(len(rc)), np.zeros(len(dc))])[o]
        cum = np.cumsum(isref); first = np.r_[0, np.flatnonzero(np.diff(kv[o])) + 1]
        grp = np.repeat(first, np.diff(np.r_[first, len(o)])); before = cum - np.r_[0, cum][grp]
        out = np.empty(len(dc)); pos = np.flatnonzero(isref == 0); out[o[pos] - len(rc)] = before[pos]
        return out
    le, lt = cnt("le"), cnt("lt")
    return n.astype(float), lt, le - lt

# cambio esperado del total por tramo de experiencia, con los anios anteriores al de la decision
chg = d.assign(c=d.TotalKg - d.P)[["year", "exp_bin", "c"]].dropna()
mu = np.full(len(d), np.nan); sd = np.full(len(d), np.nan)
for (y, b), ix in d.groupby(["year", "exp_bin"]).groups.items():
    src = chg[(chg.exp_bin == b) & (chg.year < y)]
    if len(src) < 30:
        src = chg[(chg.exp_bin == b) & (chg.year <= y)]
    mu[ix] = src.c.mean(); sd[ix] = src.c.std()
d["mu"], d["sdc"] = mu, sd

res = []
for mon, dm in d.groupby("mon"):
    w1 = mon.start_time; w0 = w1 - pd.Timedelta(days=WIN)
    ref = e[(e.Date >= w0) & (e.Date < w1)]
    out = pd.DataFrame({"did": dm.did.values})
    dc_ = tuple(x[dm.did.values] for x in d_codes)
    for r in [1, 0]:
        tag = "T" if r == 1 else "U"; rr = ref[ref.tested == r]
        if rr.empty:
            for m_ in ["pct", "win", "rec", "n"]:
                out[f"{m_}_{tag}"] = np.nan
            continue
        div = rr.groupby(["meet_id", "Federation", "Sex", "cls"]).size().rename("nd").reset_index()
        f3 = div.groupby(["Federation", "Sex", "cls"]).nd.median(); f2 = div.groupby(["Federation", "Sex"]).nd.median()
        fs = pd.Series(list(zip(dm.Federation, dm.Sex, dm.cls))).map(f3).astype(float).values
        fs = np.where(np.isnan(fs), pd.Series(list(zip(dm.Federation, dm.Sex))).map(f2).astype(float).values, fs)
        fs = np.where(np.isnan(fs), div.nd.median(), fs)
        rec = e[(e.Date < w1) & (e.tested == r)].groupby(["Federation", "Sex", "cls"]).TotalKg.max()
        rc_ = tuple(x[rr._i.values] for x in e_codes)
        n_used = np.full(len(dm), np.nan); lt_used = np.full(len(dm), np.nan); eq_used = np.full(len(dm), np.nan); lvl = np.full(len(dm), -1)
        own = rr[rr.Name.isin(set(dm.Name))]
        for li in [0, 1, 2]:
            rkey = cellkey(rc_, li); dkey = cellkey(dc_, li)
            n, lt, eq = rank_counts(rkey, rr.TotalKg.values.astype(float), dkey, dm.P.values)
            if len(own):
                okey = cellkey(tuple(x[own._i.values] for x in e_codes), li)
                q = pd.DataFrame({"Name": dm.Name.values, "k": dkey, "P": dm.P.values, "pos": np.arange(len(dm))}).merge(
                    pd.DataFrame({"Name": own.Name.values, "k": okey, "v": own.TotalKg.values.astype(float)}), on=["Name", "k"])
                if len(q):
                    a = q.assign(lt=(q.v < q.P).astype(int), eq=(q.v == q.P).astype(int), one=1).groupby("pos")[["lt", "eq", "one"]].sum()
                    ix_ = a.index.values; n[ix_] -= a["one"].values; lt[ix_] -= a["lt"].values; eq[ix_] -= a["eq"].values
            ok = (lvl == -1) & (n >= MIN_CELL)
            n_used[ok], lt_used[ok], eq_used[ok], lvl[ok] = n[ok], lt[ok], eq[ok], li
        pct = (lt_used + 0.5 * eq_used) / n_used
        N1 = np.maximum(np.round(fs) - 1, 0)
        recv = pd.Series(list(zip(dm.Federation, dm.Sex, dm.cls))).map(rec).astype(float).values
        prec = np.where(np.isnan(recv), 1.0, norm.sf((recv - dm.P.values - dm.mu.values) / dm.sdc.values))
        out[f"pct_{tag}"] = pct; out[f"win_{tag}"] = pct ** N1; out[f"rec_{tag}"] = np.where(np.isnan(pct), np.nan, prec)
        out[f"n_{tag}"] = n_used; out[f"lvl_{tag}"] = lvl
    res.append(out)
res = pd.concat(res, ignore_index=True)
d = d.merge(res, on="did", how="left")
for m_ in ["pct", "win", "rec"]:
    d[f"d_{m_}"] = 100 * (d[f"{m_}_T"] - d[f"{m_}_U"]); d[f"d_{m_}10"] = d[f"d_{m_}"] / 10
d["support"] = d.pct_T.notna() & d.pct_U.notna()
d.to_parquet(DATA / "e1_decisions.parquet", index=False)

# ---------- descripcion en la muestra principal (eventos con ambos regimenes)
m = d[d.support & (d.main_event == 1)]
rows = []
for m_ in ["pct", "win", "rec"]:
    for tag in ["T", "U"]:
        rows.append(dict(measure=f"{m_}_{tag}", mean=100 * m[f"{m_}_{tag}"].mean(), sd=100 * m[f"{m_}_{tag}"].std()))
    x = m[f"d_{m_}"]; rows.append(dict(measure=f"delta_{m_}", mean=x.mean(), sd=x.std(), sd_within_person=(x - x.groupby(m.Name).transform("mean")).std(),
                                       sd_within_event=(x - x.groupby(m.event_id).transform("mean")).std(), pct_positive=100 * (x > 0).mean()))
rows.append(dict(measure="decisions with support (main sample)", mean=len(m))); rows.append(dict(measure="share of main-sample decisions with support", mean=100 * len(m) / (d.main_event == 1).sum()))
rows.append(dict(measure="share with own cell (federation x sex x class x age), tested", mean=100 * (m.lvl_T == 0).mean()))
rows.append(dict(measure="share with own cell (federation x sex x class x age), untested", mean=100 * (m.lvl_U == 0).mean()))
pd.DataFrame(rows).to_csv(OUT / "e1_summary.csv", index=False)
mb = m.copy(); mb["bin"] = pd.qcut(mb.d_pct, 10, labels=False, duplicates="drop")
mb.groupby("bin").agg(d_pct=("d_pct", "mean"), pct_tested=("tested", "mean"), decisions=("tested", "size")).assign(pct_tested=lambda x: 100 * x.pct_tested).reset_index().to_csv(OUT / "e1_bins.csv", index=False)

# ---------- modelos: principal (efectos fijos de evento), escalera en la misma muestra, complementario con efectos fijos de persona
ms = drop_singletons(m, "event_id")
main, lad = [], []
for m_ in ["pct", "win", "rec"]:
    x = f"d_{m_}10"
    specs = [("(1)", f"tested ~ {x}", "none"), ("(2)", f"tested ~ {x} + prev_tested + {CONTROLS}", "none"),
             ("(3)", f"tested ~ {x} + prev_tested + C(ageband) + C(exp_bin) + C(dotsq_c) + C(gap_bin) | Name", "person"),
             ("(4)", f"tested ~ {x} + prev_tested + C(ageband) + C(exp_bin) + C(dotsq_c) + C(gap_bin) | Name + year", "person + year"),
             ("(5)", f"tested ~ {x} + prev_tested + {CONTROLS} | event_id", "event")]
    for col, fml, fe in specs:
        fit = pf.feols(fml, data=ms, vcov={"CRV1": "Name"}, fixef_rm="none")
        r = est(fit, x); r.update(measure=m_, column=col, fe=fe, lifters=ms.Name.nunique(), events=ms.event_id.nunique()); lad.append(r)
        if col == "(5)":
            main.append(r)
main = pd.DataFrame(main); main["p_holm"] = holm(main.p); main.to_csv(OUT / "e1_main.csv", index=False)
pd.DataFrame(lad).to_csv(OUT / "e1_ladder.csv", index=False)
cs = d[d.support & (d.avail_region30 == 1)]
cs = drop_singletons(cs, "Name")
comp = []
for m_ in ["pct", "win", "rec"]:
    x = f"d_{m_}10"
    for fe in ["Name", "Name + year"]:
        fit = pf.feols(f"tested ~ {x} + prev_tested + C(ageband) + C(exp_bin) + C(dotsq_c) + C(gap_bin) | {fe}", data=cs, vcov={"CRV1": "Name"}, fixef_rm="none")
        r = est(fit, x); r.update(measure=m_, fe=fe, lifters=cs.Name.nunique()); comp.append(r)
pd.DataFrame(comp).to_csv(OUT / "e1_complement.csv", index=False)

print(pd.read_csv(OUT / "e1_summary.csv").round(2).to_string(index=False))
print(main.round(4).to_string(index=False))
print(pd.DataFrame(lad)[["measure", "column", "coef", "se", "p", "N"]].round(4).to_string(index=False))
print(pd.DataFrame(comp)[["measure", "fe", "coef", "se", "p", "N", "lifters"]].round(4).to_string(index=False))
print(pd.read_csv(OUT / "e1_bins.csv").round(2).to_string(index=False))
