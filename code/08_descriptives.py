# 08_descriptives.py - descriptivos de la etapa A
# Entradas: data/base_panel.parquet, data/pairs.parquet, output/samples/{d1_tu,d2_ut}.csv y, para la auditoria,
#           data/source/entries.parquet.
# Salidas (output/): sequence_test.csv, coverage_by_strength.csv, tested_share_mixed_us.csv, quintiles_24m.csv,
#           who_leaves_who_stays.csv, transitions_24m.csv, audit_counts.csv, audit_valid_totals.csv
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]; R = f"{N}/data/source"; O = f"{N}/output"; W = 730
p = pd.read_parquet(f"{N}/data/base_panel.parquet"); END = p.Date.max(); m = p[p.in_main]
def wilson(k, n, z=1.959964):
    ph = k / n; c = ph + z*z/(2*n); h = z*np.sqrt(ph*(1-ph)/n + z*z/(4*n*n)); return 100*(c-h)/(1+z*z/n), 100*(c+h)/(1+z*z/n)
# ---- 1. transiciones entre competencias consecutivas con 24 meses de seguimiento
rows = []
for lab, d in [("panel completo", p), ("federaciones mixtas", p[p.fed_mixed]), ("muestra principal", m)]:
    d = d[d.Date <= END - pd.Timedelta(days=W)]; gn = (d.next_Date - d.Date).dt.days
    nx = np.where(d.next_k.notna() & (gn <= W), np.where(d.next_untested == 1, "U", "T"), "ninguna")
    t = pd.crosstab(np.where(d.untested == 1, "desde U", "desde T"), nx, normalize="index") * 100
    for o in t.index: rows.append(dict(muestra=lab, origen=o, n=int((np.where(d.untested == 1, "desde U", "desde T") == o).sum()), **{f"pct_{c}": t.loc[o, c] for c in t.columns}))
pd.DataFrame(rows).to_csv(f"{O}/transitions_24m.csv", index=False)
# ---- 2. prueba de secuencias: regimen de la tercera competencia segun las dos primeras (muestra principal)
f2 = m[m.k <= 1].pivot_table(index="Name", columns="k", values="untested", aggfunc="first").dropna(); f2.columns = ["r0", "r1"]
s = f2.join(m[m.k == 1].set_index("Name").Date.rename("d1")).join(p[p.k == 2].set_index("Name")[["untested", "Date"]].rename(columns={"untested": "r2", "Date": "d2"}))
s = s[s.d1 <= END - pd.Timedelta(days=W)]; s["obs"] = s.r2.notna() & ((s.d2 - s.d1).dt.days <= W)
rows = []
for (a, b), x in s.groupby(["r0", "r1"]):
    o = x[x.obs]; k = int(o.r2.sum()); n = len(o); pr = k / n
    rows.append(dict(sec=("U" if a else "T") + ("U" if b else "T"), n=len(x), con_tercera=n, pct_tercera=100*n/len(x), pct_U_en_tercera=100*pr, ee=100*np.sqrt(pr*(1-pr)/n)))
pd.DataFrame(rows).to_csv(f"{O}/sequence_test.csv", index=False)
# ---- 3. alcance de los controles por decil de fuerza y periodo (EE. UU.)
us = p[(p.MeetCountry == "USA") & p.Dots.notna()].copy()
us["dec"] = us.groupby(["Sex", "year"]).Dots.transform(lambda x: pd.qcut(x, 10, labels=False, duplicates="drop")) + 1
us["per"] = pd.cut(us.year, [2009, 2013, 2017, 2021, 2026], labels=["2010-13", "2014-17", "2018-21", "2022-26"])
us.groupby(["per", "dec"], observed=True).untested.agg(lambda x: 100 * (1 - x.mean())).unstack("dec").round(1).to_csv(f"{O}/coverage_by_strength.csv")
# ---- 4. participacion con controles por anio, federaciones mixtas de EE. UU.: todos, debutantes, decil superior
mx = us[us.fed_mixed]; mx = mx.assign(dec=mx.groupby(["Sex", "year"]).Dots.transform(lambda x: pd.qcut(x, 10, labels=False, duplicates="drop")) + 1)
mxa = p[p.fed_mixed & (p.MeetCountry == "USA")]
rows = []
for y in sorted(mxa.year.unique()):
    for lab, x in [("Todas las participaciones", mxa[mxa.year == y]), ("Primera competencia del levantador", mxa[(mxa.year == y) & (mxa.k == 0)]), ("Decil superior de fuerza", mx[(mx.year == y) & (mx.dec == 10)])]:
        n = len(x); k = int((x.untested == 0).sum()); ph = k / n; se = np.sqrt(ph * (1 - ph) / n)
        rows.append(dict(year=y, serie=lab, n=n, pct_con_controles=100*ph, lo=100*(ph - 1.96*se), hi=100*(ph + 1.96*se)))
pd.DataFrame(rows).to_csv(f"{O}/tested_share_mixed_us.csv", index=False)
# ---- 5. permanencia en el regimen nuevo por quintil de cada componente (24 meses)
rows = []
for lab, f in [("T->U", "d1_tu"), ("U->T", "d2_ut")]:
    d = pd.read_csv(f"{O}/samples/{f}.csv"); d = d[d.elig]
    for comp in ["antic10", "unexp10", "res10"]:
        x = d[d[comp].notna()].copy(); x["q"] = pd.qcut(x[comp], 5, labels=False) + 1
        for q, g in x.groupby("q"):
            a = g[g.again == 1]; k = int((a.stay == 100).sum()); lo, hi = wilson(k, len(a))
            rows.append(dict(cambio=lab, componente=comp, quintil=q, media_kg=10*g[comp].mean(), indices=len(g), reaparecen=len(a), pct_sin_competencia=100*(1 - len(a)/len(g)), permanecen=k, pct_permanece=100*k/len(a), ic_lo=lo, ic_hi=hi))
pd.DataFrame(rows).to_csv(f"{O}/quintiles_24m.csv", index=False)
# ---- 6. quienes se van y quienes se quedan
pr = pd.read_parquet(f"{N}/data/pairs.parquet", columns=["Name","Date","prev_Dots","dir_main","et_main","pair","in_main","ever_u_before","Sex","res","antic","unexp","next_untested","next_Date","next_k"])
pr = pr[pr.Date <= END - pd.Timedelta(days=W)]; ag = pr.next_k.notna() & ((pr.next_Date - pr.Date).dt.days <= W)
sw = pr[(pr.dir_main == "T->U") & (pr.et_main == 0) & (pr.pair == "TU")].copy(); sw["dest"] = np.where(~ag[sw.index], "sin competencia", np.where(sw.next_untested == 1, "sigue sin controles", "vuelve a controles"))
tt = pr[(pr.pair == "TT") & pr.in_main & (pr.ever_u_before == 0)].copy(); tt["dest"] = np.where(~ag[tt.index], "sin competencia", np.where(tt.next_untested == 1, "pasa a sin controles", "sigue con controles"))
agg = dict(n=("res", "size"), dots_previo=("prev_Dots", "mean"), realizado=("res", "mean"), anticipado=("antic", "mean"), inesperado=("unexp", "mean"), mujeres=("Sex", lambda s: 100*(s == "F").mean()))
pd.concat([sw.groupby("dest").agg(**agg).assign(indice="primer torneo sin controles"), tt.groupby("dest").agg(**agg).assign(indice="torneo con controles (nunca sin controles)")]).reset_index().to_csv(f"{O}/who_leaves_who_stays.csv", index=False)
# ---- 7. auditoria: totales validos y descalificaciones por regimen; historias previas; registro de intentos
e = pd.read_parquet(f"{R}/entries.parquet", columns=["Equipment","Federation","Date","tested","valid_total","dq","dd","guest"])
e = e[(e.Equipment.astype(str) == "Raw") & (e.Date >= "2010-01-01") & e.Federation.astype(str).isin(set(p[p.fed_mixed].Federation.unique()))]
a = e.groupby("tested").agg(inscripciones=("valid_total", "size"), pct_total_valido=("valid_total", lambda x: 100*x.mean()), pct_dq=("dq", lambda x: 100*x.mean()), pct_dd=("dd", lambda x: 100*x.mean()), pct_invitado=("guest", lambda x: 100*x.mean()))
a.index = ["sin controles", "con controles"]; a.reset_index().to_csv(f"{O}/audit_valid_totals.csv", index=False)
s0 = m[(m.dir_main == "T->U") & (m.et_main == 0)]
pd.DataFrame({"concepto": ["T->U con 1 competencia previa", "T->U con 2", "T->U con 3 o mas", "pct intentos USPA", "pct intentos resto", "pct T->U en USPA", "pct T->U en EE. UU."],
              "valor": [int((s0.swk_main == 1).sum()), int((s0.swk_main == 2).sum()), int((s0.swk_main >= 3).sum()), 100*s0[s0.Federation == "USPA"].openers.mean(), 100*s0[s0.Federation != "USPA"].openers.mean(), 100*(s0.Federation == "USPA").mean(), 100*(s0.MeetCountry == "USA").mean()]}).to_csv(f"{O}/audit_counts.csv", index=False)
print("descriptivos listos")
