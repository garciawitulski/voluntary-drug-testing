# 26_choice_set_diagnostics.py - diagnostico del conjunto de eleccion
# Entrada: data/base_panel.parquet. Salidas: output/choice_set_audit.csv, output/choice_set_seqtest.csv, output/tested_share_no_uspa.csv
# La muestra principal clasifica una federacion como mixta con todo el periodo 2010-2026, pero la division con controles de la
# federacion mas grande aparece en 2016. Aca: (1) que parte de la muestra cae en federacion-anio con inscripciones en los dos
# regimenes; (2) la prueba de cuatro competencias de 12_persistence.py repetida solo con secuencias cuyas cuatro competencias
# caen en federacion-anio con los dos regimenes; (3) la serie agregada de la Fig. 1b sin la federacion mas grande.
# Es un diagnostico: no cambia la especificacion principal.
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]; O = f"{N}/output"
p = pd.read_parquet(f"{N}/data/base_panel.parquet")
fy = p.groupby(["Federation", "year"]).untested.agg(u="mean").reset_index(); fy["both"] = (fy.u > 0) & (fy.u < 1)
m = p[p.in_main].merge(fy[["Federation", "year", "both"]], on=["Federation", "year"], how="left").sort_values(["Name", "k"])
m["pos"] = m.groupby("Name").cumcount()
first = m[m.pos == 0]
audit = pd.DataFrame([
    dict(concepto="competencias de la muestra principal en federacion-anio con los dos regimenes (%)", valor=100 * m.both.mean()),
    dict(concepto="competencias sin controles en federacion-anio sin inscripciones con controles (% de las sin controles)", valor=100 * (~m.both & (m.untested == 1)).sum() / (m.untested == 1).sum()),
    dict(concepto="levantadores cuya primera competencia fue sin controles en federacion-anio sin inscripciones con controles", valor=float(((first.untested == 1) & ~first.both).sum())),
    dict(concepto="de ellos, en la federacion mas grande", valor=float(((first.untested == 1) & ~first.both & (first.Federation == "USPA")).sum())),
    dict(concepto="levantadores de la muestra principal", valor=float(len(first))),
    dict(concepto="primer anio con inscripciones con controles en la federacion mas grande", valor=float(fy[(fy.Federation == "USPA") & (fy.u < 1)].year.min())),
])
audit.to_csv(f"{O}/choice_set_audit.csv", index=False); print(audit.to_string(index=False))
def seq4(u4, both4, amb):
    keep = both4.all(axis=1) if both4 is not None else pd.Series(True, index=u4.index)
    u4 = u4[keep]; c = u4[(u4[1] + u4[2] == 1) & (u4[0] != u4[3])]; pers = (c[0] == c[1]) & (c[2] == c[3]); lo = {}; rows = []
    for key, sel in [("U", c[0] == 1), ("T", c[0] == 0)]:
        x = pers[sel]; ph = x.mean(); lo[key] = (np.log(ph / (1 - ph)), np.sqrt(1 / (len(x) * ph * (1 - ph))))
        rows.append(dict(ambito=amb, grupo="empieza " + ("sin" if key == "U" else "con") + " controles", n=len(x), pct_persistente=100 * ph, log_odds=lo[key][0], ee=lo[key][1]))
    g = (lo["U"][0] + lo["T"][0]) / 2; se = 0.5 * np.sqrt(lo["U"][1] ** 2 + lo["T"][1] ** 2)
    rows.append(dict(ambito=amb, grupo="dependencia del ultimo regimen (gamma)", n=len(c), log_odds=g, ee=se, razon_de_odds=np.exp(g), ic_bajo=np.exp(g - 1.96 * se), ic_alto=np.exp(g + 1.96 * se)))
    rows.append(dict(ambito=amb, grupo="deriva comun (delta)", n=len(c), log_odds=(lo["T"][0] - lo["U"][0]) / 2, ee=se))
    return rows
u = m.pivot(index="Name", columns="pos", values="untested")[[0, 1, 2, 3]].dropna().astype(int)
b = m.pivot(index="Name", columns="pos", values="both").reindex(u.index)[[0, 1, 2, 3]].astype(bool)
rows = seq4(u, None, "misma federacion, todas las secuencias (como en el manuscrito)") + seq4(u, b, "misma federacion, las cuatro competencias en federacion-anio con los dos regimenes")
sq = pd.DataFrame(rows); sq.to_csv(f"{O}/choice_set_seqtest.csv", index=False); print(sq.round(3).to_string(index=False))
# serie de la Fig. 1b sin la federacion mas grande (misma definicion que 08_descriptives.py: federaciones mixtas, competencias en EE. UU.)
mxa = p[p.fed_mixed & (p.MeetCountry == "USA") & (p.Federation != "USPA")]; rows = []
for y in sorted(mxa.year.unique()):
    x = mxa[mxa.year == y]; n = len(x); ph = (x.untested == 0).mean(); se = np.sqrt(ph * (1 - ph) / n)
    rows.append(dict(year=y, serie="Sin la federacion mas grande", n=n, pct_con_controles=100 * ph, lo=100 * (ph - 1.96 * se), hi=100 * (ph + 1.96 * se)))
ns = pd.DataFrame(rows); ns.to_csv(f"{O}/tested_share_no_uspa.csv", index=False); print(ns[ns.year >= 2014].round(1).to_string(index=False))
