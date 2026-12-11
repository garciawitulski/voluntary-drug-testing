# 12_persistence.py - transiciones repetidas, persistencia y composicion agregada
# Entrada: data/base_panel.parquet
# Salidas (output/): seq_tests.csv (prueba de cuatro competencias), spell_hazards.csv, switch_counts.csv, second_transitions.csv, samples/dyn_panel.csv,
#   decomp_tested_share.csv, strength_by_regime_year.csv, first_meet_regime_by_strength.csv
# Seguimiento comparable: destino = primera competencia Raw posterior, en cualquier federacion, dentro de 24 meses; solo
# competencias indice con 24 meses de seguimiento posible. La ausencia de competencia en 24 meses no es abandono del deporte.
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]
p = pd.read_parquet(f"{N}/data/base_panel.parquet")
END = p.Date.max(); W = 730
m = p[p.in_main].sort_values(["Name", "k"]).copy()
m["pos"] = m.groupby("Name").cumcount()
u = m.pivot(index="Name", columns="pos", values="untested")

# ---------- A1 y A2. pruebas de secuencias de tres y cuatro competencias (Chamberlain): con y2 + y3 = 1 y y1 distinto de y4, el orden informa la dependencia de estado
# La prueba de tres competencias con ventana de 24 meses esta en output/sequence_test.csv (08_descriptives.py). En un logit dinamico con efecto
# individual arbitrario, entre quienes tienen y2 + y3 = 1 y y1 distinto de y4 el log-odds del orden persistente es
# gamma - delta si se empieza sin controles (UUTT frente a UTUT) y gamma + delta si se empieza con controles (TTUU frente
# a TUTU), con gamma la dependencia de estado y delta la deriva comun hacia sin controles entre la segunda y la tercera
# competencia. El promedio de los dos log-odds da gamma y la semidiferencia da delta.
def seq4(u4, amb):
    c = u4[(u4[1] + u4[2] == 1) & (u4[0] != u4[3])]
    pers = ((c[0] == c[1]) & (c[2] == c[3]))                # orden persistente: UUTT o TTUU
    rows = []; lo = {}
    for lab, key, sel in [("empieza sin controles y termina con controles (UUTT frente a UTUT)", "U", c[0] == 1), ("empieza con controles y termina sin controles (TTUU frente a TUTU)", "T", c[0] == 0)]:
        x = pers[sel]; ph = x.mean(); g_ = np.log(ph / (1 - ph)); seg = np.sqrt(1 / (len(x) * ph * (1 - ph))); lo[key] = (g_, seg)
        rows.append(dict(ambito=amb, prueba="cuatro competencias", historia=lab, n=len(x), pct=100 * ph, ee=100 * np.sqrt(ph * (1 - ph) / len(x)), log_odds=g_, ee_log_odds=seg))
    gam = (lo["U"][0] + lo["T"][0]) / 2; dlt = (lo["T"][0] - lo["U"][0]) / 2; se2 = 0.5 * np.sqrt(lo["U"][1] ** 2 + lo["T"][1] ** 2)
    rows.append(dict(ambito=amb, prueba="cuatro competencias", historia="dependencia de estado (gamma), promedio de los dos log-odds", n=len(c), log_odds=gam, ee_log_odds=se2, razon_de_odds=np.exp(gam)))
    rows.append(dict(ambito=amb, prueba="cuatro competencias", historia="deriva comun hacia sin controles (delta)", n=len(c), log_odds=dlt, ee_log_odds=se2))
    rows.append(dict(ambito=amb, prueba="cuatro competencias", historia="levantadores con cuatro competencias", n=len(u4)))
    return rows
def seq3(u3, amb):
    rows = []
    for a_, b_ in [(0, 0), (1, 0), (0, 1), (1, 1)]:
        x = u3[(u3[0] == a_) & (u3[1] == b_)][2]
        rows.append(dict(ambito=amb, prueba="tres competencias", historia="TU"[a_] + "TU"[b_], n=len(x), pct=100 * x.mean(), ee=100 * np.sqrt(x.mean() * (1 - x.mean()) / len(x))))
    tu = u3[(u3[0] == 0) & (u3[1] == 1)][2]; ut = u3[(u3[0] == 1) & (u3[1] == 0)][2]
    rows.append(dict(ambito=amb, prueba="tres competencias", historia="TU menos UT", n=len(tu) + len(ut), pct=100 * (tu.mean() - ut.mean()), ee=100 * np.sqrt(tu.var(ddof=1) / len(tu) + ut.var(ddof=1) / len(ut))))
    return rows
# misma federacion: competencias del panel principal (el conjunto de eleccion incluye los dos regimenes);
# cualquier federacion: primeras competencias Raw del levantador, sin restringir la federacion de la tercera y la cuarta
anyf = p[p.Name.isin(m.Name.unique()) & (p.k <= 3)].pivot(index="Name", columns="k", values="untested")
rows = (seq3(u[[0, 1, 2]].dropna().astype(int), "misma federacion") + seq4(u[[0, 1, 2, 3]].dropna().astype(int), "misma federacion")
        + seq3(anyf[[0, 1, 2]].dropna().astype(int), "cualquier federacion") + seq4(anyf.dropna().astype(int), "cualquier federacion"))
pd.DataFrame(rows).to_csv(f"{N}/output/seq_tests.csv", index=False)
print(pd.DataFrame(rows)[["ambito", "prueba", "historia", "n", "pct", "ee", "log_odds", "ee_log_odds", "razon_de_odds"]].round(3).to_string(index=False))

# ---------- A3. riesgo de cambiar de regimen segun la duracion de la racha (competencias consecutivas en el regimen actual)
m["chg"] = (m.untested != m.groupby("Name").untested.shift(1)).astype(int)
m["spell_id"] = m.groupby("Name").chg.cumsum()
m["spell_len"] = m.groupby(["Name", "spell_id"]).cumcount() + 1
m["elig"] = m.Date <= END - pd.Timedelta(days=W)
gapn = (m.next_Date - m.Date).dt.days
m["again"] = (m.next_k.notna() & (gapn <= W)).astype(int)
m["switch"] = np.where(m.again == 1, (m.next_untested != m.untested).astype(float), np.nan)
m["first_spell"] = (m.spell_id == 1).astype(int)
e = m[m.elig & (m.pos >= 1)]       # desde la segunda competencia: la muestra exige dos competencias en la primera federacion
e = e.assign(tipo_racha=np.where(e.spell_id == 1, "inicial (sin cambios previos)", "posterior a un cambio"), sl=np.minimum(e.spell_len, 5))
hz = e.groupby(["untested", "tipo_racha", "sl"]).agg(indices=("again", "size"), pct_sin_torneo_24m=("again", lambda x: 100 * (1 - x.mean())), reaparecen=("again", "sum"), pct_cambia=("switch", lambda x: 100 * x.mean())).reset_index()
hz["ee_cambia"] = np.sqrt(hz.pct_cambia * (100 - hz.pct_cambia) / hz.reaparecen)
hz["regimen"] = np.where(hz.untested == 1, "sin controles", "con controles"); hz["racha"] = hz.sl.astype(str).replace({"5": "5 o mas"})
hz.to_csv(f"{N}/output/spell_hazards.csv", index=False)
print(hz[["regimen", "tipo_racha", "racha", "indices", "pct_sin_torneo_24m", "reaparecen", "pct_cambia", "ee_cambia"]].round(2).to_string(index=False))

# ---------- A4. cantidad de cambios de regimen por levantador y segundas transiciones
g = m.groupby("Name"); nm = g.size(); nsw = g.chg.sum() - 1
sc = pd.DataFrame({"n": nm, "cambios": nsw})
rows = []
for lab, sel in [("2 o mas", sc.n >= 2), ("3 o mas", sc.n >= 3), ("5 o mas", sc.n >= 5), ("8 o mas", sc.n >= 8)]:
    x = sc[sel]; rows.append(dict(competencias=lab, levantadores=len(x), pct_sin_cambios=100 * (x.cambios == 0).mean(), pct_un_cambio=100 * (x.cambios == 1).mean(), pct_dos_cambios=100 * (x.cambios == 2).mean(), pct_tres_o_mas=100 * (x.cambios >= 3).mean()))
pd.DataFrame(rows).to_csv(f"{N}/output/switch_counts.csv", index=False)
print(pd.DataFrame(rows).round(1).to_string(index=False))
# segundas transiciones: tras el primer cambio (racha 2), y tras el segundo (racha 3), con seguimiento de 24 meses desde el primer torneo de la racha
rows = []
for sid in [2, 3, 4]:
    x = e[(e.spell_id == sid) & (e.spell_len == 1)]
    for r, lab in [(1, "entra a sin controles"), (0, "entra a con controles")]:
        y = x[x.untested == r]
        if len(y): rows.append(dict(cambio_numero=sid - 1, sentido=lab, indices=len(y), pct_sin_torneo_24m=100 * (1 - y.again.mean()), reaparecen=int(y.again.sum()), pct_vuelve_al_regimen_anterior=100 * y.switch.mean()))
pd.DataFrame(rows).to_csv(f"{N}/output/second_transitions.csv", index=False)
print(pd.DataFrame(rows).round(1).to_string(index=False))

# ---------- B. panel para el modelo dinamico: desde la tercera competencia (ultimo regimen e historia anterior separados)
m["cum_u_before_prev"] = g.untested.cumsum() - m.untested - g.untested.shift(1).fillna(0)     # sin controles antes de la competencia previa
m["hist_u"] = np.where(m.pos >= 2, m.cum_u_before_prev / (m.pos - 1).clip(lower=1), np.nan)
m["lag_u"] = g.untested.shift(1)
dy = m[m.pos >= 2].copy()
dy["y"] = 100.0 * dy.untested; dy["female"] = (dy.Sex == "F").astype(int)
dy["age_g"] = np.select([dy.Age.isna(), dy.Age < 24, dy.Age < 40], ["sin dato", "<24", "24-39"], "40+")
dy["lvl"] = dy.prev_TotalKg / 100; dy["gap_y"] = (dy.Date - dy.prev_Date).dt.days / 365.25; dy["kbin_f"] = "k" + np.minimum(dy.pos, 10).astype(str)
dy["first_u"] = g.untested.transform("first")[dy.index]
dy[["Name", "Federation", "year", "y", "lag_u", "hist_u", "first_u", "female", "age_g", "lvl", "gap_y", "kbin_f", "pos"]].dropna(subset=["lvl", "gap_y"]).to_csv(f"{N}/output/samples/dyn_panel.csv", index=False)
print("panel dinamico:", len(dy), "filas |", dy.Name.nunique(), "levantadores")

# ---------- C. descomposicion anual encadenada del cambio en la participacion con controles
def decomp(x, lab):
    x = x.copy(); x["tested"] = 1 - x.untested
    first_year = p.groupby("Name").year.min()                         # anio de la primera competencia Raw en toda la base
    a = x.groupby(["Name", "year"]).agg(n=("tested", "size"), t=("tested", "sum")).reset_index()
    out = []; years = sorted(a.year.unique())
    for y0, y1 in zip(years[:-1], years[1:]):
        if y1 != y0 + 1: continue
        A = a[a.year == y0].set_index("Name"); Bt = a[a.year == y1].set_index("Name")
        C = A.index.intersection(Bt.index); X = A.index.difference(Bt.index); E = Bt.index.difference(A.index)
        S0, S1 = A.t.sum() / A.n.sum(), Bt.t.sum() / Bt.n.sum()
        sc0, sc1 = A.loc[C, "t"].sum() / A.loc[C, "n"].sum(), Bt.loc[C, "t"].sum() / Bt.loc[C, "n"].sum()
        w0, w1 = A.loc[C, "n"] / A.loc[C, "n"].sum(), Bt.loc[C, "n"] / Bt.loc[C, "n"].sum()
        s0, s1 = A.loc[C, "t"] / A.loc[C, "n"], Bt.loc[C, "t"] / Bt.loc[C, "n"]
        within = ((w0 + w1) / 2 * (s1 - s0)).sum(); between = ((w1 - w0) * (s0 + s1) / 2).sum()
        new = E[first_year[E].values == y1]; arr = E.difference(new)
        def term(idx): return (Bt.loc[idx, "n"].sum() / Bt.n.sum()) * (Bt.loc[idx, "t"].sum() / max(Bt.loc[idx, "n"].sum(), 1) - sc1) if len(idx) else 0.0
        ex = (A.loc[X, "n"].sum() / A.n.sum()) * (sc0 - A.loc[X, "t"].sum() / max(A.loc[X, "n"].sum(), 1)) if len(X) else 0.0
        out.append(dict(ambito=lab, anio=y1, participacion_con_controles=100 * S1, cambio=100 * (S1 - S0), cambios_de_quienes_siguen=100 * within, repeso_de_quienes_siguen=100 * between,
                        debutantes=100 * term(new), otros_ingresos=100 * term(arr), salidas=100 * ex, entradas_n=int(Bt.n.sum()),
                        pct_entradas_debutantes=100 * Bt.loc[new, "n"].sum() / Bt.n.sum(), pct_con_controles_debutantes=100 * Bt.loc[new, "t"].sum() / max(Bt.loc[new, "n"].sum(), 1),
                        pct_con_controles_quienes_siguen=100 * sc1))
    o = pd.DataFrame(out); o["residuo"] = o.cambio - o[["cambios_de_quienes_siguen", "repeso_de_quienes_siguen", "debutantes", "otros_ingresos", "salidas"]].sum(1)
    return o
us = p[p.fed_mixed & (p.MeetCountry == "USA") & (p.year >= 2015)]
dc = pd.concat([decomp(us, "federaciones mixtas de EE. UU."), decomp(us[us.Federation == "USPA"], "USPA"), decomp(us[us.Federation != "USPA"], "federaciones mixtas de EE. UU. sin USPA")], ignore_index=True)
dc.to_csv(f"{N}/output/decomp_tested_share.csv", index=False)
comp = ["cambio", "cambios_de_quienes_siguen", "repeso_de_quienes_siguen", "debutantes", "otros_ingresos", "salidas", "residuo"]
print(dc[dc.anio >= 2017].groupby("ambito")[comp].sum().round(2).to_string())
print(dc[dc.ambito == "federaciones mixtas de EE. UU."][["anio", "participacion_con_controles"] + comp[:-1]].round(2).to_string(index=False))

# ---------- D. fuerza relativa (Dots) por regimen y anio, federaciones mixtas de EE. UU.
x = us[us.Dots.notna()].copy(); x["regimen"] = np.where(x.untested == 1, "sin controles", "con controles")
sb = x.groupby(["year", "regimen"]).Dots.agg(n="size", media="mean", p50="median", p90=lambda v: v.quantile(0.9)).reset_index()
sb.to_csv(f"{N}/output/strength_by_regime_year.csv", index=False)
# ---------- E. regimen de la primera competencia segun la fuerza (quintil de Dots dentro de sexo y anio), debutantes en federaciones mixtas de EE. UU.
f = us[(us.k == 0) & us.Dots.notna() & (us.year >= 2016)].copy()
f["q"] = f.groupby(["Sex", "year"]).Dots.transform(lambda v: pd.qcut(v, 5, labels=False, duplicates="drop")) + 1
f["periodo"] = np.select([f.year <= 2018, f.year <= 2022], ["2016-2018", "2019-2022"], "2023-2026")
fm = f.groupby(["periodo", "q"]).agg(debutantes=("untested", "size"), pct_sin_controles=("untested", lambda v: 100 * v.mean())).reset_index()
fm.to_csv(f"{N}/output/first_meet_regime_by_strength.csv", index=False)
print(fm.pivot(index="q", columns="periodo", values="pct_sin_controles").round(1).to_string())
