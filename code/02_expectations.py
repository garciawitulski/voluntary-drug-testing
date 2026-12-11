# 02_expectations.py - rendimiento esperado por trayectoria, anticipado por los intentos iniciales e inesperado
# Entrada: data/base_panel.parquet   Salida: data/pairs.parquet (una fila por par de competencias Raw consecutivas)
# Unidad: par (j-1, j) de competencias Raw consecutivas del mismo levantador en la misma federacion.
# Cambio realizado     dY = total en j menos total en j-1.
# Tres predicciones del cambio, ajustadas SOLO en pares de referencia (con controles -> con controles, misma federacion
# mixta, levantador sin competencias sin controles hasta j) y aplicadas a todos los pares:
#   T (trayectoria) : informacion previa a la competencia sin intentos: tiempo entre competencias y su cuadrado, numero
#                     de competencia (1..9, 10+), sexo x edad, total previo x sexo, cambio del log del peso corporal
#                     (el pesaje es anterior a competir), federacion y anio.
#   S (sentadilla)  : T mas el primer intento de sentadilla respecto de la mejor sentadilla previa. Es el unico intento
#                     que se declara antes de que empiece la competencia.
#   A (tres intentos): T mas los tres primeros intentos respecto del mejor levantamiento previo. Los de banco y peso
#                     muerto pueden ajustarse durante la competencia, asi que incorporan informacion del dia.
# Componentes: trayectoria = T; anticipado = A - T (o S - T); inesperado = dY - A (o dY - S); realizado neto = dY - T.
# Para los pares de referencia la prediccion es fuera de muestra (5 particiones por levantador); para el resto sale del
# ajuste con todos los pares de referencia. Los terminos de intentos entran lineales y al cuadrado.
import pandas as pd, numpy as np, os
from sklearn.model_selection import GroupKFold
N = os.environ["PIC_ROOT"]
p = pd.read_parquet(f"{N}/data/base_panel.parquet")
g = p.groupby("Name", sort=False)
for c in ["Best3SquatKg","Best3BenchKg","Best3DeadliftKg","BodyweightKg","Dots","meet_id","o_sum","n_failed","n_attempts"]:
    p[f"prev_{c}"] = g[c].shift(1)
d = p[p.prev_k.notna() & (p.prev_Federation == p.Federation)].copy()
d["dY"] = d.TotalKg - d.prev_TotalKg
d["gap_y"] = (d.Date - d.prev_Date).dt.days / 365.25
d["kbin"] = np.minimum(d.k, 10).astype(int)
d["age_g"] = np.select([d.Age.isna(), d.Age < 24, d.Age < 40], ["sin dato", "<24", "24-39"], "40+")
d["lvl"] = d.prev_TotalKg / 100
d["dlbw"] = np.log(d.BodyweightKg / d.prev_BodyweightKg); d["bw_miss"] = d.dlbw.isna().astype(float); d["dlbw"] = d.dlbw.fillna(0).clip(-0.3, 0.3)
d["g_s"] = d.o_s - d.prev_Best3SquatKg; d["g_b"] = d.o_b - d.prev_Best3BenchKg; d["g_d"] = d.o_d - d.prev_Best3DeadliftKg
d["g_sum"] = d.o_sum - d.prev_TotalKg
d["pair"] = np.where(d.prev_untested == 0, "T", "U") + np.where(d.untested == 0, "T", "U")
d["is_ref"] = (d.pair == "TT") & d.fed_mixed & (d.ever_u_before == 0) & d.dY.notna() & d.gap_y.notna() & d.lvl.notna()
d = d[d.dY.notna() & d.gap_y.notna() & d.lvl.notna() & (d.gap_y > 0)].copy()
d["sex_age"] = d.Sex + "_" + d.age_g
base_num = ["gap_y", "gap_y2", "lvl_F", "lvl_M", "dlbw", "bw_miss"]
d["gap_y2"] = d.gap_y ** 2; d["lvl_F"] = d.lvl * (d.Sex == "F"); d["lvl_M"] = d.lvl * (d.Sex != "F")
cats = ["kbin", "sex_age", "Federation", "year"]
ref = d[d.is_ref]
levels = {c: sorted(ref[c].unique()) for c in cats}
def X(df, extra):
    cols = [np.ones(len(df))] + [df[v].values.astype(float) for v in base_num + extra]
    for c in cats:
        v = df[c].values
        for l in levels[c][1:]: cols.append((v == l).astype(float))
    return np.column_stack(cols)
def fit_predict(mask_fit, mask_all, extra, name):
    """Ajusta en referencia (con intentos disponibles si hacen falta) y predice: fuera de muestra en referencia, con todo el ajuste en el resto."""
    use = mask_all.copy()
    for v in extra: use &= d[v].notna().values
    fit = mask_fit & use
    dfit = d[fit]; pred = pd.Series(np.nan, index=d.index)
    gkf = GroupKFold(n_splits=5)
    Xf, yf = X(dfit, extra), dfit.dY.values
    for tr, te in gkf.split(Xf, yf, groups=dfit.Name.values):
        b = np.linalg.lstsq(Xf[tr], yf[tr], rcond=None)[0]; pred.loc[dfit.index[te]] = Xf[te] @ b
    b = np.linalg.lstsq(Xf, yf, rcond=None)[0]
    rest = use & ~fit
    pred.loc[d.index[rest]] = X(d[rest], extra) @ b
    r2 = 1 - np.sum((yf - pred.loc[dfit.index].values) ** 2) / np.sum((yf - yf.mean()) ** 2)
    print(f"{name}: pares de ajuste {fit.sum():,} | R2 fuera de muestra {r2:.3f} | predicciones {use.sum():,}")
    return pred
for v in ["g_s", "g_b", "g_d"]: d[v + "2"] = d[v] ** 2
allm = np.ones(len(d), bool); isref = d.is_ref.values
d["T_hat"] = fit_predict(isref, allm, [], "T trayectoria")
d["S_hat"] = fit_predict(isref, allm, ["g_s", "g_s2"], "S sentadilla")
d["A_hat"] = fit_predict(isref, allm, ["g_s", "g_s2", "g_b", "g_b2", "g_d", "g_d2"], "A tres intentos")
# trayectoria ajustada en la misma submuestra con intentos, para que A - T no mezcle muestras
d["T_hat_o"] = fit_predict(isref & d.A_hat.notna().values, d.A_hat.notna().values, [], "T en pares con tres intentos")
d["T_hat_s"] = fit_predict(isref & d.S_hat.notna().values, d.S_hat.notna().values, [], "T en pares con intento de sentadilla")
d["res"] = d.dY - d.T_hat                    # realizado neto de la trayectoria
d["antic"] = d.A_hat - d.T_hat_o; d["unexp"] = d.dY - d.A_hat
d["antic_s"] = d.S_hat - d.T_hat_s; d["unexp_s"] = d.dY - d.S_hat
d["inmeet"] = d.TotalKg - d.o_sum            # kilos sobre la suma de los primeros intentos
keep = ["Name","Sex","Age","age_g","Federation","Date","year","meet_id","k","kbin","untested","pair","is_ref","fed_mixed","in_main","dir_main","et_main","swk_main",
        "TotalKg","prev_TotalKg","Dots","prev_Dots","dY","gap_y","lvl","dlbw","o_s","o_b","o_d","o_sum","g_s","g_b","g_d","g_sum","inmeet","n_failed","n_attempts","ok1_s",
        "T_hat","S_hat","A_hat","T_hat_o","T_hat_s","res","antic","unexp","antic_s","unexp_s","ever_u_before","n_u_before","n_t_before",
        "next_untested","next_Date","next_Federation","next_k","MeetCountry","MeetState","cid","n_t","n_u","Division"]
d[keep].to_parquet(f"{N}/data/pairs.parquet", index=False)
r = d[d.is_ref]
print("pares:", len(d), "| referencia:", len(r), "| con tres intentos:", int(d.A_hat.notna().sum()))
print("referencia, DE (kg): dY %.1f | res %.1f | anticipado %.1f | inesperado %.1f | anticipado(sent.) %.1f | inesperado(sent.) %.1f" % (r.dY.std(), r.res.std(), r.antic.std(), r.unexp.std(), r.antic_s.std(), r.unexp_s.std()))
print("corr(anticipado, inesperado) en referencia: %.3f" % r[["antic","unexp"]].corr().iloc[0,1])
sw = d[(d.dir_main == "T->U") & (d.et_main == 0) & (d.pair == "TU")]
print("primer torneo sin controles (muestra principal): %d pares | con tres intentos %d | medias: res %.2f, anticipado %.2f, inesperado %.2f" % (len(sw), sw.A_hat.notna().sum(), sw.res.mean(), sw.antic.mean(), sw.unexp.mean()))
