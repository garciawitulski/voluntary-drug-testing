# 10_opener_passthrough.py - chequeo 1: datos para medir si los intentos iniciales de banco y peso muerto responden a la
# sorpresa en sentadilla del mismo dia
# Entrada: data/base_panel.parquet   Salida: output/samples/ref_openers.csv
# Sorpresa en sentadilla = cambio de la mejor sentadilla respecto de la competencia previa menos su prediccion con la
# trayectoria y el primer intento de sentadilla (lineal y al cuadrado). La prediccion se ajusta en los pares de
# referencia y es fuera de muestra para ellos (5 particiones por levantador); para el primer torneo sin controles sale
# del ajuste con todos los pares de referencia. La regresion se estima en 11_checks.R.
import pandas as pd, numpy as np, os, sys
N = os.environ["PIC_ROOT"]; sys.path.insert(0, f"{N}/code")
from pic_lib import pairs_frame, design, fold_ids, CATS, OPEN1
d = pairs_frame(N)
isref = d.is_ref.values
levels = {c: sorted(d.loc[isref, c].unique()) for c in CATS}
use = d.g_s.notna().values & d.dsq.notna().values
fit = np.where(isref & use)[0]
X = design(d.iloc[fit], OPEN1, levels); y = d.dsq.values[fit]; fo = fold_ids(d.Name.values[fit])
pred = np.full(len(d), np.nan)
for f in range(5):
    b = np.linalg.lstsq(X[fo != f], y[fo != f], rcond=None)[0]; pred[fit[fo == f]] = X[fo == f] @ b
r2 = 1 - np.sum((y - pred[fit]) ** 2) / np.sum((y - y.mean()) ** 2)
b = np.linalg.lstsq(X, y, rcond=None)[0]
d1 = ((d.dir_main == "T->U") & (d.et_main == 0) & (d.pair == "TU")).values
rest = np.where(use & d1)[0]
pred[rest] = design(d.iloc[rest], OPEN1, levels) @ b
d["sq_sur"] = d.dsq - pred
d["grupo"] = np.where(isref, "referencia", np.where(d1, "primer_sin_controles", ""))
o = d[(d.grupo != "") & d.sq_sur.notna() & d.g_b.notna() & d.g_d.notna()].copy()
o["g_bd"] = o.g_b + o.g_d; o["female"] = (o.Sex == "F").astype(int); o["kbin_f"] = "k" + o.kbin.astype(str)
o[["Name", "Federation", "year", "grupo", "female", "age_g", "lvl", "kbin_f", "gap_y", "dlbw", "g_s", "g_b", "g_d", "g_bd", "sq_sur", "dsq"]].to_csv(f"{N}/output/samples/ref_openers.csv", index=False)
print(f"prediccion del cambio de la mejor sentadilla: pares de ajuste {len(fit):,} | R2 fuera de muestra {r2:.3f}")
print(o.groupby("grupo").agg(n=("sq_sur", "size"), de_sorpresa=("sq_sur", "std"), media_sorpresa=("sq_sur", "mean"), de_g_bd=("g_bd", "std")).round(2).to_string())
