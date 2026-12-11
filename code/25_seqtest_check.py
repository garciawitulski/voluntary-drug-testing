# 25_seqtest_check.py - que devuelve la prueba de cuatro competencias cuando los datos salen del modelo dinamico ajustado
# Entrada: output/sim_model_params.csv (16_simulation.py). Salida: output/seqtest_montecarlo.csv
# Motivo: con el logit P(y_t = 1) = L(theta_i + gamma*y_{t-1} + delta_t), la probabilidad del orden de las dos competencias
# del medio, dado y2 + y3 = 1 y los extremos, no depende de theta_i solo si delta_3 = delta_4. El modelo ajustado tiene una
# deriva lineal (delta_3 distinto de delta_4), asi que la prueba es aproximada. Este script mide el tamanio de esa
# aproximacion: simula secuencias del modelo ajustado, aplica la misma prueba que 12_persistence.py y compara el resultado
# con el gamma verdadero. No usa los datos observados mas alla de los parametros ya estimados.
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]; O = f"{N}/output"
par = pd.read_csv(f"{O}/sim_model_params.csv").set_index("parametro").estimacion
L = lambda x: 1 / (1 + np.exp(-x))
def test_on_simulated(mu, sigma, gamma, delta, kappa, lam, n=20_000_000, seed=20261211):
    rng = np.random.default_rng(seed); th = rng.normal(mu, sigma, n)
    y1 = rng.random(n) < L(kappa + lam * th); y = [y1]
    for t in (2, 3, 4): y.append(rng.random(n) < L(th + gamma * y[-1] + delta * (t - 2)))
    y1, y2, y3, y4 = y; keep = (y2 != y3) & (y1 != y4)
    u = keep & y1; t_ = keep & ~y1                      # empiezan sin controles (terminan con controles) y al reves
    pu = (y2 & ~y3)[u].mean(); pt = (~y2 & y3)[t_].mean()  # orden persistente: cada competencia del medio junto a la de su mismo regimen
    lo_u, lo_t = np.log(pu / (1 - pu)), np.log(pt / (1 - pt))
    return dict(simulados=n, en_la_prueba=int(keep.sum()), pct_persistente_empieza_sin=100 * pu, pct_persistente_empieza_con=100 * pt,
                gamma_verdadero=gamma, gamma_de_la_prueba=(lo_u + lo_t) / 2, deriva_de_la_prueba=(lo_t - lo_u) / 2, delta_verdadero=delta)
rows = []
for esc, g, d in [("modelo ajustado", par["gamma"], par["delta"]), ("modelo ajustado sin deriva", par["gamma"], 0.0), ("modelo ajustado sin dependencia del ultimo regimen", 0.0, par["delta"]),
                  ("modelo ajustado con el doble de deriva", par["gamma"], 2 * par["delta"])]:
    r = test_on_simulated(par["mu"], par["sigma"], g, d, par["kappa"], par["lambda"]); r["escenario"] = esc; r["sesgo"] = r["gamma_de_la_prueba"] - g; rows.append(r)
out = pd.DataFrame(rows)[["escenario", "gamma_verdadero", "gamma_de_la_prueba", "sesgo", "delta_verdadero", "deriva_de_la_prueba", "pct_persistente_empieza_sin", "pct_persistente_empieza_con", "en_la_prueba", "simulados"]]
out.to_csv(f"{O}/seqtest_montecarlo.csv", index=False); print(out.round(4).to_string(index=False))
