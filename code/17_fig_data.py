# 17_fig_data.py - datos auxiliares para las figuras finales
# Entradas: output/boot_reps.parquet, output/boot_summary.csv, output/samples/stageB_analysis.csv
# Salidas: output/fig_tent.csv (relacion por tramos entre cada componente y la vuelta a controles tras el primer torneo sin
#   controles, con banda de percentiles 2.5 y 97.5 del bootstrap), output/fig_dest_means.csv (media y error estandar de cada
#   componente segun el destino a 24 meses tras el primer torneo sin controles)
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]
r = pd.read_parquet(f"{N}/output/boot_reps.parquet"); b = pd.read_csv(f"{N}/output/boot_summary.csv").set_index(["modelo", "termino"]).estimacion
x = np.arange(-40, 41, 2.0); rows = []
for mod, pre, lab in [("L2", "", "tres intentos"), ("L2s", "_s", "solo sentadilla")]:
    for comp, cl in [("antic", "anticipado"), ("unexp", "inesperado")]:
        tp, tn = f"{comp}{pre}10_pos", f"{comp}{pre}10_neg"
        est = np.where(x >= 0, b[(mod, tp)] * x / 10, b[(mod, tn)] * x / 10)
        reps = np.where(x[None, :] >= 0, r[f"{mod}|{tp}"].values[:, None] * x[None, :] / 10, r[f"{mod}|{tn}"].values[:, None] * x[None, :] / 10)
        for i, xv in enumerate(x): rows.append(dict(version=lab, componente=cl, x_kg=xv, est=est[i], lo=np.percentile(reps[:, i], 2.5), hi=np.percentile(reps[:, i], 97.5)))
pd.DataFrame(rows).to_csv(f"{N}/output/fig_tent.csv", index=False)
a = pd.read_csv(f"{N}/output/samples/stageB_analysis.csv", low_memory=False)
d = a[(a.tipo == "d1_tu") & a.elig & a.antic10.notna()].copy()
d["destino"] = np.where(d.again == 0, "sin torneo", np.where(d.stay_all == 100, "sigue sin controles", "vuelve a controles"))
rows = []
for dest, g in d.groupby("destino"):
    for comp, cl in [("antic10", "anticipado"), ("unexp10", "inesperado")]:
        v = g[comp] * 10; rows.append(dict(destino=dest, componente=cl, n=len(v), media_kg=v.mean(), ee=v.std(ddof=1) / np.sqrt(len(v))))
o = pd.DataFrame(rows); o.to_csv(f"{N}/output/fig_dest_means.csv", index=False)
print(o.round(2).to_string(index=False))
