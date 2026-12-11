# 09_bootstrap.py - bootstrap por levantador que repite los dos pasos (prediccion del rendimiento y regresion), columna 4
# Entradas: data/base_panel.parquet, data/pairs.parquet
# Salidas: output/samples/stageB_analysis.csv (competencias indice con componentes y resultados),
#          output/boot_summary.csv (estimacion puntual, error estandar del bootstrap y percentiles por modelo y termino),
#          output/boot_reps.parquet (las replicas), output/effective_clusters.csv
# En cada replica se sortean levantadores con reposicion (pesos enteros por levantador); con esos pesos se reajustan las
# predicciones T, S y A en los pares de referencia (con la misma particion en 5 por levantador para las predicciones
# fuera de muestra de los pares de referencia), se recalculan los componentes y se reestima cada modelo de la columna 4
# (controles, efectos fijos de federacion y de anio). El error estandar es el desvio de las replicas.
# Las estimaciones puntuales usan los componentes guardados en data/pairs.parquet (las de 04_ladders.R).
import pandas as pd, numpy as np, os, sys, time
N = os.environ["PIC_ROOT"]; sys.path.insert(0, f"{N}/code")
from pic_lib import pairs_frame, analysis_frame, design, fold_ids, CATS, OPEN3, OPEN1
B = int(os.environ.get("PIC_B", "999")); SEED = 20261211
t0 = time.time()
d = pairs_frame(N)
st = pd.read_parquet(f"{N}/data/pairs.parquet")
assert len(d) == len(st) and (d.Name.values == st.Name.values).all() and (d.Date.values == st.Date.values).all()
STORED = ["T_hat", "S_hat", "A_hat", "T_hat_o", "T_hat_s", "res", "antic", "unexp", "antic_s", "unexp_s"]
for c in STORED: d[c] = st[c].values
isref = d.is_ref.values
levels = {c: sorted(d.loc[isref, c].unique()) for c in CATS}
useS = d.g_s.notna().values; useA = useS & d.g_b.notna().values & d.g_d.notna().values
a = analysis_frame(d); arow = a.index.values; na = len(a)
names = pd.unique(np.concatenate([d.Name.values[isref], a.Name.values])); code = pd.Series(np.arange(len(names)), index=names); L = len(names)
a_l = code[a.Name.values].values
print(f"pares {len(d):,} | referencia {isref.sum():,} | indices de analisis {na:,} | levantadores en el sorteo {L:,}")

# ---------- primer paso: grupos de ajuste (T en todos los pares de referencia; A y S en los que tienen intentos)
def group(use, extra):
    fit = np.where(isref & use)[0]; Xf = design(d.iloc[fit], extra, levels); y = d.dY.values[fit]
    s = np.sqrt((Xf ** 2).mean(0)); s[s == 0] = 1; Xf = Xf / s
    fo = fold_ids(d.Name.values[fit]); foldmap = pd.Series(fo, index=fit)
    an = np.where(use[arow])[0]                        # posiciones dentro de a
    Xa = design(d.iloc[arow[an]], extra, levels) / s
    ref_an = isref[arow[an]]; fa = np.full(len(an), -1); fa[ref_an] = foldmap[arow[an][ref_an]].values
    return dict(Xf=[Xf[fo == f] for f in range(5)], y=[y[fo == f] for f in range(5)], l=[code[d.Name.values[fit][fo == f]].values for f in range(5)],
                an=an, Xa=Xa, fa=fa, pe=len(extra), p=Xf.shape[1])
G = {"T": group(np.ones(len(d), bool), []), "A": group(useA, OPEN3), "S": group(useS, OPEN1)}

def solve(Gm, g): return np.linalg.lstsq(Gm, g, rcond=1e-10)[0]

def predict(gr, w, base_only):
    """Predicciones para las filas de analisis del grupo: fuera de muestra (por particion) en pares de referencia, ajuste completo en el resto."""
    pb = gr["p"] - gr["pe"]; k = pb if base_only else gr["p"]
    Gs, gs = [], []
    for f in range(5):
        X = gr["Xf"][f][:, :k]; wf = w[gr["l"][f]]
        Gs.append(X.T @ (X * wf[:, None])); gs.append(X.T @ (wf * gr["y"][f]))
    Gt, gt = sum(Gs), sum(gs)
    Xa = gr["Xa"][:, :k]; out = np.empty(len(gr["an"]))
    m = gr["fa"] < 0; out[m] = Xa[m] @ solve(Gt, gt)
    for f in range(5):
        m = gr["fa"] == f
        if m.any(): out[m] = Xa[m] @ solve(Gt - Gs[f], gt - gs[f])
    return out

dY = a.dY.values
def components(w):
    c = {k: np.full(na, np.nan) for k in ["T", "A", "To", "S", "Ts"]}
    c["T"][G["T"]["an"]] = predict(G["T"], w, False)
    c["A"][G["A"]["an"]] = predict(G["A"], w, False); c["To"][G["A"]["an"]] = predict(G["A"], w, True)
    c["S"][G["S"]["an"]] = predict(G["S"], w, False); c["Ts"][G["S"]["an"]] = predict(G["S"], w, True)
    return dict(antic=c["A"] - c["To"], unexp=dY - c["A"], antic_s=c["S"] - c["Ts"], unexp_s=dY - c["S"], res=dY - c["T"])
stored = {k: a[k].values for k in ["antic", "unexp", "antic_s", "unexp_s", "res"]}
chk = components(np.ones(L))
for k in stored:
    dif = np.abs(chk[k] - stored[k]); print(f"reproduccion de {k}: filas {np.isfinite(dif).sum():,} | diferencia maxima {np.nanmax(dif):.2e} kg")

# ---------- segundo paso: modelos de la columna 4
TERMS = {"au": ["antic10", "unexp10"], "au_s": ["antic_s10", "unexp_s10"], "res": ["res10"],
         "pw": ["antic10_pos", "antic10_neg", "unexp10_pos", "unexp10_neg"], "pw_s": ["antic_s10_pos", "antic_s10_neg", "unexp_s10_pos", "unexp_s10_neg"]}
def expo(comp, rows, kind):
    v = {k: comp[k][rows] / 10 for k in comp}
    if kind == "au": return np.column_stack([v["antic"], v["unexp"]])
    if kind == "au_s": return np.column_stack([v["antic_s"], v["unexp_s"]])
    if kind == "res": return v["res"][:, None]
    x, z = (v["antic"], v["unexp"]) if kind == "pw" else (v["antic_s"], v["unexp_s"])
    return np.column_stack([np.clip(x, 0, None), np.clip(x, None, 0), np.clip(z, 0, None), np.clip(z, None, 0)])
def dummies(v):
    lv = sorted(pd.unique(v)); return [(v == l).astype(float) for l in lv[1:]]
def Zmat(df, fe, tipo):
    cols = [np.ones(len(df)), df.female.values.astype(float), df.lvl.values, df.gap_y.values, df.dlbw.values]
    for c in ["age_g", "kbin_f"] + (["tipo"] if tipo else []): cols += dummies(df[c].values)
    if fe == "add":
        cols += dummies(df.Federation.values) + dummies(df.year.values)
    else:
        cols += dummies((df.Federation + "_" + df.year.astype(str)).values)
    return np.column_stack(cols)
T1 = a.tipo == "d1_tu"; T2 = a.tipo == "d2_ut"; T3 = a.tipo == "d3_tt"; T4 = a.tipo == "d4_uu"
E, AG = a.elig, a.again == 1
SPECS = [  # id, filas, resultado, terminos, efectos fijos, control por tipo
    ("L1", T1 & E & AG, "leave", "au", "add", False), ("L1s", T1 & E & AG, "leave", "au_s", "add", False),
    ("L1r", T1 & E & AG, "leave", "res", "add", False), ("L2", T1 & E & AG, "leave", "pw", "add", False), ("L2s", T1 & E & AG, "leave", "pw_s", "add", False),
    ("L3c", T2 & E & AG, "leave", "au", "add", False), ("L3a", T3 & E & AG, "leave", "au", "add", False), ("L3b", T4 & E & AG, "leave", "au", "add", False),
    ("L3c_s", T2 & E & AG, "leave", "au_s", "add", False), ("L3a_s", T3 & E & AG, "leave", "au_s", "add", False), ("L3b_s", T4 & E & AG, "leave", "au_s", "add", False),
    ("L5", T1 & E, "none", "au", "add", False), ("L5c", T2 & E, "none", "au", "add", False), ("L5a", T3 & E, "none", "au", "add", False), ("L5b", T4 & E, "none", "au", "add", False),
    ("L6", E, "none", "pw", "add", True),
    ("C2_dos_o_mas_previos", T1 & E & AG & (a.n_t_before >= 2), "leave", "au", "add", False), ("C2_un_previo", T1 & E & AG & (a.n_t_before == 1), "leave", "au", "add", False),
    ("C3_USPA", T1 & E & AG & (a.Federation == "USPA"), "leave", "au", "add", False), ("C3_resto", T1 & E & AG & (a.Federation != "USPA"), "leave", "au", "add", False),
    ("C3_sin_RPS", T1 & E & AG & (a.Federation != "RPS"), "leave", "au", "add", False),
    ("C4_fed_x_anio", T1 & E & AG, "leave", "au", "fedyear", False),
    ("C5_sigue_sin_controles_todos", T1 & E, "stay_all", "au", "add", False), ("C5_vuelve_a_controles_todos", T1 & E, "leave_all", "au", "add", False),
    ("C5_12_meses", T1 & a.elig12 & (a.again12 == 1), "leave12", "au", "add", False), ("C5_36_meses", T1 & a.elig36 & (a.again36 == 1), "leave36", "au", "add", False),
    ("C5_sigue_sin_controles_todos_s", T1 & E, "stay_all", "au_s", "add", False),
    # version con solo la sentadilla de los otros dos resultados sin condicionar
    ("C5_vuelve_a_controles_todos_s", T1 & E, "leave_all", "au_s", "add", False), ("L5_s", T1 & E, "none", "au_s", "add", False),
]
need = {"au": ["antic", "unexp"], "au_s": ["antic_s", "unexp_s"], "res": ["res"], "pw": ["antic", "unexp"], "pw_s": ["antic_s", "unexp_s"]}
S, labels, point, meta = [], [], [], []
for sid, rows, y, kind, fe, tipo in SPECS:
    m = rows.values & a[y].notna().values
    for k in need[kind]: m &= np.isfinite(stored[k])
    r = np.where(m)[0]; df = a.iloc[r]
    S.append(dict(id=sid, r=r, y=df[y].values.astype(float), Z=Zmat(df, fe, tipo), l=a_l[r], kind=kind))
    X = np.column_stack([expo(stored, r, kind), S[-1]["Z"]]); b = np.linalg.lstsq(X, S[-1]["y"], rcond=None)[0]; q = len(TERMS[kind])
    labs = [(sid, t) for t in TERMS[kind]]; vals = list(b[:q])
    if kind in ("pw", "pw_s"): labs += [(sid, "dif_antic_pos_menos_neg"), (sid, "dif_unexp_pos_menos_neg")]; vals += [b[0] - b[1], b[2] - b[3]]
    labels += labs; point += vals
    meta.append(dict(id=sid, n=len(r), levantadores=int(pd.Series(S[-1]["l"]).nunique()), media_y=float(S[-1]["y"].mean()), federaciones=int(df.Federation.nunique())))
def second(sp, comp, w):
    X = np.column_stack([expo(comp, sp["r"], sp["kind"]), sp["Z"]]); ww = w[sp["l"]]
    b = solve(X.T @ (X * ww[:, None]), X.T @ (ww * sp["y"])); q = len(TERMS[sp["kind"]])
    out = list(b[:q])
    if sp["kind"] in ("pw", "pw_s"): out += [b[0] - b[1], b[2] - b[3]]
    return out
# ---------- bootstrap
rng = np.random.default_rng(SEED); reps = np.empty((B, len(labels)))
for bi in range(B):
    w = rng.multinomial(L, np.full(L, 1.0 / L)).astype(float); comp = components(w)
    reps[bi] = [v for sp in S for v in second(sp, comp, w)]
    if bi in (0, 19, 99, 499): print(f"replica {bi + 1}: {time.time() - t0:.0f} s")
cols = [f"{i}|{t}" for i, t in labels]
pd.DataFrame(reps, columns=cols).to_parquet(f"{N}/output/boot_reps.parquet", index=False)
mt = pd.DataFrame(meta).set_index("id")
su = pd.DataFrame({"modelo": [i for i, _ in labels], "termino": [t for _, t in labels], "estimacion": point, "ee_bootstrap": reps.std(0, ddof=1),
                   "p2_5": np.percentile(reps, 2.5, axis=0), "p97_5": np.percentile(reps, 97.5, axis=0), "media_replicas": reps.mean(0), "replicas": B})
su["z"] = su.estimacion / su.ee_bootstrap
from scipy.stats import norm
su["p_normal"] = 2 * norm.sf(np.abs(su.z))
su = su.join(mt, on="modelo"); su.to_csv(f"{N}/output/boot_summary.csv", index=False)
# ---------- muestra de analisis para R y numero efectivo de grupos
out = a[["Name", "Federation", "year", "Date", "meet_id", "tipo", "female", "age_g", "lvl", "kbin_f", "gap_y", "dlbw", "n_t_before", "n_u_before", "MeetCountry", "MeetState", "untested",
         "elig", "again", "none", "stay", "leave", "stay_all", "leave_all", "elig12", "again12", "leave12", "elig36", "again36", "leave36", "dY", "TotalKg", "Dots", "prev_Dots"]].copy()
for k in stored:
    out[k + "10"] = stored[k] / 10; out[k + "10_pos"] = out[k + "10"].clip(lower=0); out[k + "10_neg"] = out[k + "10"].clip(upper=0)
out.to_csv(f"{N}/output/samples/stageB_analysis.csv", index=False)
def neff(v): s = pd.Series(v).value_counts(normalize=True); return 1 / (s ** 2).sum(), s.iloc[0], s.index[0], len(s)
rows = []
for lab, v in [("tabla central (L1)", a.iloc[S[0]["r"]].Federation.values), ("muestra principal, competencias", d.loc[d.in_main, "Federation"].values)]:
    e, top, who, k = neff(v); rows.append(dict(muestra=lab, federaciones=k, mayor=who, participacion_mayor=100 * top, grupos_efectivos=e))
pd.DataFrame(rows).to_csv(f"{N}/output/effective_clusters.csv", index=False)
print(pd.DataFrame(rows).round(2).to_string(index=False))
print(su[su.modelo.isin(["L1", "L1s", "L2"])][["modelo", "termino", "estimacion", "ee_bootstrap", "p_normal", "n"]].round(3).to_string(index=False))
print(f"total {time.time() - t0:.0f} s")
