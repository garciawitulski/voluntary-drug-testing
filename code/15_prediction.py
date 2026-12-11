# 15_prediction.py - prediccion fuera de muestra de las decisiones institucionales
# Entrada: data/base_panel.parquet
# Salidas (output/): prediction_metrics.csv, prediction_boot.csv, prediction_calibration.csv, prediction_rl_grid.csv,
#   prediction_coefs.csv, prediction_aggregate.csv
# Unidad: competencia indice de la muestra principal con competencia previa en la misma federacion. Objetivos:
#   y_u    la siguiente competencia (en 24 meses) es sin controles, entre quienes vuelven a competir
#   y_none no hay competencia en los 24 meses siguientes
#   y_ret  vuelve a controles tras el primer torneo sin controles, entre quienes vuelven a competir
# Modelos: M0 tasa base; M1 regimen actual; M2 + regimen previo, historia, experiencia, sexo, edad, nivel, fuerza,
#   intervalo, peso corporal y oferta de la federacion el anio anterior; M3 = M2 + realizado neto, anticipado e
#   inesperado (y su interaccion con el regimen actual); M4 arboles potenciados con las variables de M3; M5 = M2 + la
#   diferencia de valores de un modelo de aprendizaje por refuerzo con tasas distintas para errores positivos y negativos.
# Sin fuga de informacion: los modelos de rendimiento esperado se ajustan solo con pares de referencia permitidos por
#   cada esquema (hasta el 31/12/2020 en el temporal; sin la federacion o el pais excluido en los otros); el escalado
#   y la imputacion se ajustan en entrenamiento. cambio_abs_medio_pp: cambio absoluto medio de la probabilidad predicha
#   al poner en cero los terminos de rendimiento (M3) o el termino de aprendizaje (M5) en la muestra de prueba. Esquema temporal estricto: entrenamiento con indices cuya ventana de 24
#   meses cerro antes del 31/12/2020 (indices hasta el 31/12/2018); prueba con indices desde el 1/1/2021. Tambien se
#   informa el esquema fijado de antemano (entrenamiento con indices hasta el 31/12/2020).
import pandas as pd, numpy as np, os, sys, warnings, time
N = os.environ["PIC_ROOT"]; sys.path.insert(0, f"{N}/code"); warnings.filterwarnings("ignore")
from pic_lib import pairs_frame, design, fold_ids, CATS, OPEN3
from sklearn.linear_model import LogisticRegression
from sklearn.ensemble import HistGradientBoostingClassifier
from sklearn.preprocessing import StandardScaler
from sklearn.impute import SimpleImputer
from sklearn.pipeline import make_pipeline
from sklearn.metrics import roc_auc_score, brier_score_loss, log_loss
t0 = time.time(); SEED = 20261211
d = pairs_frame(N); p = pd.read_parquet(f"{N}/data/base_panel.parquet")
END = d.Date.max(); W = 730
isref = d.is_ref.values; need = d.in_main.values; dY = d.dY.values; nm = d.Name.values
useA = d.g_s.notna().values & d.g_b.notna().values & d.g_d.notna().values; allr = np.ones(len(d), bool)
ix = d[need].copy(); pos = np.where(need)[0]
gapn = (ix.next_Date - ix.Date).dt.days
ix["elig"] = ix.Date <= END - pd.Timedelta(days=W); ix["again"] = (ix.next_k.notna() & (gapn <= W)).astype(int)
ix["y_u"] = np.where(ix.again == 1, ix.next_untested, np.nan); ix["y_none"] = 1.0 - ix.again
d1 = (ix.dir_main == "T->U") & (ix.et_main == 0) & (ix.pair == "TU")
ix["y_ret"] = np.where(d1 & (ix.again == 1), 1.0 - ix.next_untested, np.nan)
npri = ix.n_u_before + ix.n_t_before
ix["cur_u"] = ix.untested.astype(float); ix["prev_u"] = ix.prev_untested.astype(float); ix["hist_u"] = ix.n_u_before / npri; ix["ln_n"] = np.log(npri)
ix["female"] = (ix.Sex == "F").astype(float); ix["age_lt24"] = (ix.age_g == "<24").astype(float); ix["age_40p"] = (ix.age_g == "40+").astype(float); ix["age_miss"] = (ix.age_g == "sin dato").astype(float)
ix["dots"] = ix.Dots / 100; ix["usa"] = (ix.MeetCountry == "USA").astype(float)
fy = p.groupby(["Federation", "year"]).untested.mean()
ix["sup"] = [fy.get((f, y - 1), np.nan) for f, y in zip(ix.Federation.values, ix.year.values)]; ix["sup_miss"] = ix["sup"].isna().astype(float)

def perf(fitmask, crossfit=True):
    """Realizado neto, anticipado e inesperado para los indices, con los modelos de rendimiento ajustados solo en fitmask."""
    lv = {c: sorted(d.loc[fitmask, c].unique()) for c in CATS}; out = {}
    for name, extra, use in [("T", [], allr), ("A", OPEN3, useA), ("To", [], useA)]:
        fit = np.where(fitmask & use)[0]; X = design(d.iloc[fit], extra, lv); y = dY[fit]; pred = np.full(len(d), np.nan)
        b = np.linalg.lstsq(X, y, rcond=None)[0]
        if crossfit:
            fo = fold_ids(nm[fit])
            for f in range(5): pred[fit[fo == f]] = X[fo == f] @ np.linalg.lstsq(X[fo != f], y[fo != f], rcond=None)[0]
        else: pred[fit] = X @ b
        rest = np.where(use & ~fitmask & need)[0]; pred[rest] = design(d.iloc[rest], extra, lv) @ b
        out[name] = pred[pos]
    return dict(res=(dY[pos] - out["T"]) / 10, antic=(out["A"] - out["To"]) / 10, unexp=(dY[pos] - out["A"]) / 10)
def add_perf(df, c):
    df = df.copy(); df["res"] = c["res"]; df["op_miss"] = np.isnan(c["antic"]).astype(float)
    df["antic"] = np.nan_to_num(c["antic"]); df["unexp"] = np.nan_to_num(c["unexp"])
    for v in ["res", "antic", "unexp"]: df[v + "_x_u"] = df[v] * df.cur_u
    return df
order = np.lexsort((ix.k.values, ix.Name.values)); names_o = ix.Name.values[order]; cur_o = ix.cur_u.values[order].astype(int)
def rl_feature(res, ap, an):
    """Diferencia de valores (sin controles menos con controles) tras cada indice; el valor del regimen elegido se actualiza con el realizado neto."""
    x = np.clip(np.nan_to_num(res[order]), -6, 6); out = np.zeros(len(order)); v = [0.0, 0.0]; last = None
    for i in range(len(order)):
        if names_o[i] != last: v = [0.0, 0.0]; last = names_o[i]
        r = cur_o[i]; e = x[i] - v[r]; v[r] += (ap if e > 0 else an) * e; out[i] = v[1] - v[0]
    o = np.empty(len(order)); o[order] = out; return o
F1 = ["cur_u"]
F2 = F1 + ["prev_u", "hist_u", "ln_n", "female", "age_lt24", "age_40p", "age_miss", "lvl", "dots", "gap_y", "dlbw", "sup", "sup_miss", "usa"]
F3 = F2 + ["res", "antic", "unexp", "op_miss", "res_x_u", "antic_x_u", "unexp_x_u"]
F5 = F2 + ["dV"]
def logit(): return make_pipeline(SimpleImputer(strategy="median"), StandardScaler(), LogisticRegression(C=1e4, max_iter=5000))
def metrics(y, ph):
    ph = np.clip(ph, 1e-6, 1 - 1e-6); lg = np.log(ph / (1 - ph))
    cal = LogisticRegression(C=1e6, max_iter=2000).fit(lg[:, None], y)
    return dict(auc=roc_auc_score(y, ph) if len(np.unique(y)) > 1 else np.nan, brier=brier_score_loss(y, ph), logloss=log_loss(y, ph), media_predicha=ph.mean(), media_observada=y.mean(),
                cal_pendiente=cal.coef_[0, 0], cal_ordenada=cal.intercept_[0])
GRID = [0.0, 0.1, 0.25, 0.5, 0.75, 1.0]
def run(df, tr, te, target, scheme, keep_pred=False, rl=True, dvs=None):
    tr = tr & df[target].notna().values; te = te & df[target].notna().values
    ytr, yte = df.loc[tr, target].values, df.loc[te, target].values; rows = []; preds = {}
    base = np.full(len(yte), ytr.mean()); preds["M0"] = base
    feats = {"M1": F1, "M2": F2, "M3": F3}
    for mname, F in feats.items():
        m = logit().fit(df.loc[tr, F].values, ytr); preds[mname] = m.predict_proba(df.loc[te, F].values)[:, 1]
        if mname == "M3" and keep_pred: coefs = pd.DataFrame({"esquema": scheme, "objetivo": target, "variable": F, "coef_estandarizado": m[-1].coef_[0]})
        if mname == "M3":      # cuanto mueven la prediccion los terminos de rendimiento: se los pone en cero (rendimiento igual a la trayectoria) en la muestra de prueba
            Xz = df.loc[te, F].values.copy(); Xz[:, [F.index(v) for v in ["res", "antic", "unexp", "res_x_u", "antic_x_u", "unexp_x_u"]]] = 0
            dz = np.abs(preds["M3"] - m.predict_proba(Xz)[:, 1]); imp = {"M3": (100 * dz.mean(), 100 * np.percentile(dz, 90))}
    gb = HistGradientBoostingClassifier(max_iter=200, learning_rate=0.05, max_leaf_nodes=15, l2_regularization=1.0, random_state=SEED).fit(df.loc[tr, F3].values, ytr)
    preds["M4"] = gb.predict_proba(df.loc[te, F3].values)[:, 1]
    grid = []
    if rl:
        best = None
        for ap in GRID:
            for an in GRID:
                dv = dvs[(ap, an)] if dvs is not None else rl_feature(df.res.values, ap, an); Xtr = np.column_stack([df.loc[tr, F2].values, dv[tr]])
                m = logit().fit(Xtr, ytr); ll = -log_loss(ytr, m.predict_proba(Xtr)[:, 1]) * len(ytr)
                grid.append(dict(esquema=scheme, objetivo=target, alfa_pos=ap, alfa_neg=an, loglik_entrenamiento=ll))
                if best is None or ll > best[0]: best = (ll, ap, an, m, dv)
        preds["M5"] = best[3].predict_proba(np.column_stack([df.loc[te, F2].values, best[4][te]]))[:, 1]
        dz = np.abs(preds["M5"] - best[3].predict_proba(np.column_stack([df.loc[te, F2].values, np.zeros(int(te.sum()))]))[:, 1]); imp["M5"] = (100 * dz.mean(), 100 * np.percentile(dz, 90))
    for mname, ph in preds.items():
        r = dict(esquema=scheme, objetivo=target, modelo=mname, n_entrenamiento=int(tr.sum()), n_prueba=int(te.sum()), **metrics(yte, ph))
        if mname == "M5": r.update(alfa_pos=best[1], alfa_neg=best[2])
        if mname in imp: r.update(cambio_abs_medio_pp=imp[mname][0], cambio_abs_p90_pp=imp[mname][1])
        rows.append(r)
    return rows, preds, (coefs if keep_pred else None), grid, te
M, G, C, BT, CAL, AGG = [], [], [], [], [], []
# ---------- esquema temporal
c20 = perf(isref & (d.Date <= "2020-12-31").values); T = add_perf(ix, c20)
el = T.elig.values; te = el & (T.Date >= "2021-01-01").values
DVS = {(ap, an): rl_feature(T.res.values, ap, an) for ap in GRID for an in GRID}
for scheme, tr in [("temporal estricto (indices hasta 2018)", el & (T.Date <= "2018-12-31").values), ("temporal fijado de antemano (indices hasta 2020)", el & (T.Date <= "2020-12-31").values)]:
    for target in ["y_u", "y_none", "y_ret"]:
        rows, preds, coefs, grid, tem = run(T, tr, te, target, scheme, keep_pred=True, dvs=DVS)
        M += rows; G += grid; C.append(coefs)
        if scheme.startswith("temporal estricto"):
            yte = T.loc[tem, target].values; lif = T.loc[tem, "Name"].values; u, inv = np.unique(lif, return_inverse=True)
            byl = [np.where(inv == i)[0] for i in range(len(u))]; rng = np.random.default_rng(SEED); reps = []
            for b in range(300):
                s = np.concatenate([byl[i] for i in rng.integers(0, len(u), len(u))]); yy = yte[s]
                if len(np.unique(yy)) < 2: continue
                a = {m: roc_auc_score(yy, preds[m][s]) for m in ["M1", "M2", "M3", "M4", "M5"]}; br = {m: brier_score_loss(yy, preds[m][s]) for m in ["M0", "M1", "M2", "M3", "M4", "M5"]}
                reps.append({**{f"auc_{m}": v for m, v in a.items()}, **{f"brier_{m}": v for m, v in br.items()}, "auc_M3_menos_M2": a["M3"] - a["M2"], "auc_M5_menos_M2": a["M5"] - a["M2"],
                             "auc_M4_menos_M3": a["M4"] - a["M3"], "brier_M3_menos_M2": br["M3"] - br["M2"], "brier_M5_menos_M2": br["M5"] - br["M2"]})
            R = pd.DataFrame(reps)
            for col in R.columns: BT.append(dict(esquema=scheme, objetivo=target, cantidad=col, p2_5=R[col].quantile(0.025), p97_5=R[col].quantile(0.975), ee=R[col].std()))
            for m in ["M2", "M3"]:
                q = pd.qcut(preds[m], 10, labels=False, duplicates="drop")
                for k in np.unique(q): CAL.append(dict(objetivo=target, modelo=m, decil=int(k) + 1, n=int((q == k).sum()), predicha=preds[m][q == k].mean(), observada=yte[q == k].mean()))
            if target == "y_u":
                yr = T.loc[tem, "year"].values
                for y_ in np.unique(yr): AGG.append(dict(anio=int(y_), n=int((yr == y_).sum()), observada=100 * yte[yr == y_].mean(), **{f"predicha_{m}": 100 * preds[m][yr == y_].mean() for m in ["M1", "M2", "M3"]}))
print(f"temporal listo: {time.time() - t0:.0f} s")
# ---------- dejar una federacion afuera (indices con seguimiento de todos los anios)
ok = ix.elig.values & ix.y_u.notna().values; cnt = ix[ok].Federation.value_counts(); feds = list(cnt[cnt >= 200].index)
for f in feds:
    Tf = add_perf(ix, perf(isref & (d.Federation != f).values, crossfit=False)); tr = Tf.elig.values & (Tf.Federation != f).values; te_ = Tf.elig.values & (Tf.Federation == f).values
    for target in ["y_u", "y_none"]:
        rows, *_ = run(Tf, tr, te_, target, f"sin la federacion {f}", rl=False); M += rows
print(f"federaciones listas ({len(feds)}): {time.time() - t0:.0f} s")
# ---------- entre paises: entrenamiento con competencias de EE. UU., prueba con el resto
Tc = add_perf(ix, perf(isref & (d.MeetCountry == "USA").values, crossfit=False))
for target in ["y_u", "y_none"]:
    rows, *_ = run(Tc, Tc.elig.values & (Tc.usa == 1).values, Tc.elig.values & (Tc.usa == 0).values, target, "entrenamiento EE. UU., prueba resto de los paises", rl=False); M += rows
O = f"{N}/output"
pd.DataFrame(M).to_csv(f"{O}/prediction_metrics.csv", index=False); pd.DataFrame(G).to_csv(f"{O}/prediction_rl_grid.csv", index=False)
pd.concat(C).to_csv(f"{O}/prediction_coefs.csv", index=False); pd.DataFrame(BT).to_csv(f"{O}/prediction_boot.csv", index=False)
pd.DataFrame(CAL).to_csv(f"{O}/prediction_calibration.csv", index=False); pd.DataFrame(AGG).to_csv(f"{O}/prediction_aggregate.csv", index=False)
mm = pd.DataFrame(M); pd.set_option("display.width", 250)
print(mm[mm.esquema.str.startswith("temporal")][["esquema", "objetivo", "modelo", "n_entrenamiento", "n_prueba", "auc", "brier", "logloss", "cal_pendiente", "alfa_pos", "alfa_neg"]].round(4).to_string(index=False))
print(f"total {time.time() - t0:.0f} s")
