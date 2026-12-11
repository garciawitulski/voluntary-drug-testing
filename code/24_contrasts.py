# 24_contrasts.py - contrastes entre coeficientes de las especificaciones ya estimadas (columna 4), con el mismo bootstrap
# Entradas: output/boot_reps.parquet y output/boot_summary.csv (09_bootstrap.py). Salida: output/boot_contrasts.csv
# No estima ningun modelo nuevo: cada contraste es una diferencia de dos coeficientes ya estimados, y su error estandar es
# el desvio de esa diferencia entre las 999 replicas (cada replica remuestrea levantadores una vez y reestima todas las
# especificaciones, asi que las replicas de dos coeficientes, del mismo modelo o de modelos distintos, son conjuntas).
# Contrastes: (a) anticipado menos inesperado dentro de cada modelo; (b) lo mismo en cada lado del cero en los modelos por
# tramos; (c) el mismo componente entre posiciones del levantador.
import pandas as pd, numpy as np, os
from scipy.stats import norm
N = os.environ["PIC_ROOT"]; O = f"{N}/output"
br = pd.read_parquet(f"{O}/boot_reps.parquet"); bs = pd.read_csv(f"{O}/boot_summary.csv").set_index(["modelo", "termino"])
def contrast(modelo, termino, a, b):
    """a y b son pares (modelo, termino); devuelve la fila del contraste a menos b, registrada bajo (modelo, termino)."""
    d = br[f"{a[0]}|{a[1]}"] - br[f"{b[0]}|{b[1]}"]; est = bs.loc[a, "estimacion"] - bs.loc[b, "estimacion"]; se = d.std(ddof=1); r = bs.loc[a]
    return dict(modelo=modelo, termino=termino, estimacion=est, ee_bootstrap=se, p2_5=d.quantile(0.025), p97_5=d.quantile(0.975), media_replicas=d.mean(), replicas=len(d), z=est / se,
                p_normal=2 * (1 - norm.cdf(abs(est / se))), n=r.n, levantadores=r.levantadores, media_y=r.media_y, federaciones=r.federaciones, a=f"{a[0]}|{a[1]}", b=f"{b[0]}|{b[1]}")
rows = []
# (a) anticipado menos inesperado, dentro del modelo
for m in ["L1", "L3a", "L3b", "L3c", "L5", "L5a", "L5b", "L5c", "C3_USPA", "C3_resto", "C5_sigue_sin_controles_todos", "C5_vuelve_a_controles_todos"]:
    rows.append(contrast(m, "dif_antic_menos_unexp", (m, "antic10"), (m, "unexp10")))
for m in ["L1s", "L3a_s", "L3b_s", "L3c_s", "C5_sigue_sin_controles_todos_s", "C5_vuelve_a_controles_todos_s", "L5_s"]:
    rows.append(contrast(m, "dif_antic_menos_unexp", (m, "antic_s10"), (m, "unexp_s10")))
# (b) por tramos: anticipado menos inesperado en la parte positiva y en la negativa
for m, sfx in [("L2", ""), ("L2s", "_s"), ("L6", "")]:
    for side in ["pos", "neg"]:
        rows.append(contrast(m, f"dif_antic_menos_unexp_{side}", (m, f"antic{sfx}10_{side}"), (m, f"unexp{sfx}10_{side}")))
# (c) el mismo componente entre posiciones (primer torneo sin controles frente a las otras tres)
for other, lab in [("L3b", "establecido_sin_controles"), ("L3c", "primer_torneo_con_controles"), ("L3a", "con_controles_nunca_sin")]:
    for t in ["antic10", "unexp10"]:
        rows.append(contrast("L1_vs_" + other, f"dif_{t}_primer_sin_controles_menos_{lab}", ("L1", t), (other, t)))
out = pd.DataFrame(rows); out.to_csv(f"{O}/boot_contrasts.csv", index=False)
print(out[["modelo", "termino", "estimacion", "ee_bootstrap", "p2_5", "p97_5", "p_normal"]].round(3).to_string(index=False))
