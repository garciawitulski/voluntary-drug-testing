# 16_simulation.py - modelo dinamico parsimonioso de eleccion de regimen y simulaciones disciplinadas por los datos
# Entrada: data/base_panel.parquet
# Salidas (output/): sim_model_params.csv, sim_model_fit.csv, sim_validation.csv, sim_scenarios.csv
# Modelo: logit dinamico con propension individual. Para el levantador i en su competencia t (misma federacion mixta),
#   P(sin controles en t) = logistic(theta_i + gamma * y_{t-1} + delta * (t - 2)),  t = 2, 3, 4, ...
#   P(sin controles en la primera) = logistic(kappa + lambda * theta_i),            theta_i ~ N(mu, sigma^2).
# theta_i resume todo lo estable del levantador (ventaja comparativa, preferencias, costos de acceso), gamma la dependencia
# del regimen previo (costos de cambio, habito) y delta una deriva comun con la experiencia. Se estima por maxima
# verosimilitud sobre las 16 secuencias posibles de las cuatro primeras competencias (cuadratura de Gauss-Hermite) y se
# valida con la quinta competencia, que no entra en la estimacion. Las simulaciones cambian un parametro por vez; son
# ejercicios contables del modelo ajustado, no efectos causales estimados.
import pandas as pd, numpy as np, os, itertools
from scipy.optimize import minimize
N = os.environ["PIC_ROOT"]; SEED = 20261211
p = pd.read_parquet(f"{N}/data/base_panel.parquet")
m = p[p.in_main].sort_values(["Name", "k"]).copy(); m["pos"] = m.groupby("Name").cumcount()
u = m.pivot(index="Name", columns="pos", values="untested")
s4 = u[[0, 1, 2, 3]].dropna().astype(int)
seqs = list(itertools.product([0, 1], repeat=4))
cnt = s4.value_counts().reindex(seqs, fill_value=0).values.astype(float); n4 = cnt.sum()
xq, wq = np.polynomial.hermite_e.hermegauss(41); wq = wq / wq.sum()
lg = lambda z: 1 / (1 + np.exp(-z))
def seq_probs(par, T=4):
    mu, ls, gam, dlt, kap, lam = par; th = mu + np.exp(ls) * xq
    out = {}
    for s in itertools.product([0, 1], repeat=T):
        pr = lg(kap + lam * th); pr = pr if s[0] == 1 else 1 - pr
        for t in range(1, T):
            q = lg(th + gam * s[t - 1] + dlt * (t - 1)); pr = pr * (q if s[t] == 1 else 1 - q)
        out[s] = float((pr * wq).sum())
    return out
def nll(par):
    pr = seq_probs(par); return -sum(c * np.log(max(pr[s], 1e-300)) for s, c in zip(seqs, cnt))
best = None
for start in [(0, 0.5, 0.5, 0, 0, 1), (0.5, 1.0, 0.3, -0.2, 0.5, 0.8), (-0.5, 0.2, 1.0, 0, 0, 1.2)]:
    r = minimize(nll, start, method="BFGS", options=dict(maxiter=2000, gtol=1e-6))
    if best is None or r.fun < best.fun: best = r
par = best.x
names = ["mu", "log_sigma", "gamma", "delta", "kappa", "lambda"]
# errores estandar por bootstrap parametrico de los recuentos (multinomial), 200 replicas
rng = np.random.default_rng(SEED); pr0 = np.array([seq_probs(par)[s] for s in seqs]); bs = []
cnt0 = cnt.copy()
for b in range(200):
    cnt = rng.multinomial(int(n4), pr0 / pr0.sum()).astype(float)
    rb = minimize(nll, par, method="BFGS", options=dict(maxiter=500, gtol=1e-5)); bs.append(rb.x)
cnt = cnt0; bs = np.array(bs)
pp = pd.DataFrame({"parametro": names, "estimacion": par, "ee": bs.std(0, ddof=1)})
pp.loc[len(pp)] = ["sigma", np.exp(par[1]), np.exp(bs[:, 1]).std(ddof=1)]
pp.loc[len(pp)] = ["razon_de_odds_gamma", np.exp(par[2]), np.exp(bs[:, 2]).std(ddof=1)]
pp["levantadores"] = int(n4); pp["log_verosimilitud"] = -best.fun
sat = sum(c * np.log(c / n4) for c in cnt if c > 0); pp["desvio_respecto_del_saturado"] = 2 * (sat + best.fun); pp["gl"] = 15 - 6
pp.to_csv(f"{N}/output/sim_model_params.csv", index=False)
fit = pd.DataFrame({"secuencia": ["".join("TU"[x] for x in s) for s in seqs], "observada_pct": 100 * cnt / n4, "ajustada_pct": 100 * pr0})
fit.to_csv(f"{N}/output/sim_model_fit.csv", index=False)
print(pp.round(3).to_string(index=False)); print(fit.round(2).T.to_string())
# ---------- validacion con la quinta competencia (no usada al estimar)
s5 = u[[0, 1, 2, 3, 4]].dropna().astype(int); p5 = seq_probs(par, T=5); rows = []
for last in [0, 1]:
    for nu in range(5):
        sel = (s5[3] == last) & (s5[[0, 1, 2, 3]].sum(1) == nu)
        if sel.sum() < 30: continue
        num = sum(v for s, v in p5.items() if s[3] == last and sum(s[:4]) == nu and s[4] == 1); den = sum(v for s, v in p5.items() if s[3] == last and sum(s[:4]) == nu)
        rows.append(dict(cuarta="sin controles" if last else "con controles", sin_controles_en_las_cuatro=nu, n=int(sel.sum()), observada_pct=100 * s5.loc[sel, 4].mean(), predicha_pct=100 * num / den))
val = pd.DataFrame(rows); val["error_abs"] = (val.observada_pct - val.predicha_pct).abs()
val.to_csv(f"{N}/output/sim_validation.csv", index=False)
print(val.round(1).to_string(index=False)); print("error absoluto medio ponderado (pp): %.2f | levantadores con cinco competencias: %d" % (np.average(val.error_abs, weights=val.n), len(s5)))
# ---------- simulaciones: una cohorte de 200,000 levantadores durante ocho competencias, un cambio de parametro por vez
def simulate(par, n=200000, T=8, seed=SEED):
    mu, ls, gam, dlt, kap, lam = par; r = np.random.default_rng(seed); th = mu + np.exp(ls) * r.standard_normal(n)
    y = np.zeros((n, T), int); y[:, 0] = r.random(n) < lg(kap + lam * th)
    for t in range(1, T): y[:, t] = r.random(n) < lg(th + gam * y[:, t - 1] + dlt * min(t - 1, 2))      # la deriva se mantiene en el valor de la cuarta competencia
    sw = (np.diff(y, axis=1) != 0)
    return dict(pct_sin_controles_primera=100 * y[:, 0].mean(), pct_sin_controles_octava=100 * y[:, -1].mean(), pct_mismo_regimen_siempre=100 * (sw.sum(1) == 0).mean(),
                pct_siempre_sin_controles=100 * y.all(1).mean(), pct_siempre_con_controles=100 * (1 - y).all(1).mean(), cambios_promedio=sw.sum(1).mean(),
                pct_cambia_entre_competencias=100 * sw.mean(), corr_primera_octava=np.corrcoef(y[:, 0], y[:, -1])[0, 1])
def first_share(q):
    th = q[0] + np.exp(q[1]) * xq; return float((lg(q[4] + q[5] * th) * wq).sum())
def shift_first(par, target):
    """Desplaza la media de la propension individual (mu) hasta que la primera competencia sea sin controles con probabilidad target."""
    lo, hi = -12.0, 12.0; up = par[5] > 0
    for _ in range(80):
        mid = (lo + hi) / 2; q = par.copy(); q[0] += mid
        if (first_share(q) < target) == up: lo = mid
        else: hi = mid
    q = par.copy(); q[0] += (lo + hi) / 2; return q
def with_(par, **kw):
    q = par.copy()
    for k, v in kw.items(): q[names.index(k)] = v
    return q
base = simulate(par)
sc = [("Modelo ajustado", par),
      ("Sin dependencia del regimen previo (gamma = 0)", with_(par, gamma=0.0)),
      ("Dependencia del regimen previo duplicada", with_(par, gamma=2 * par[2])),
      ("Dependencia como en cualquier federacion (gamma = 0.84)", with_(par, gamma=0.84)),
      ("Mitad de heterogeneidad individual (sigma a la mitad)", with_(par, log_sigma=par[1] + np.log(0.5))),
      ("Sin heterogeneidad individual (sigma casi cero)", with_(par, log_sigma=np.log(1e-3))),
      ("Sin deriva comun (delta = 0)", with_(par, delta=0.0)),
      ("Debut con controles mas frecuente: 36% debuta sin controles", shift_first(par, 0.36)),
      ("Debut con controles menos frecuente: 78% debuta sin controles", shift_first(par, 0.78))]
out = pd.DataFrame([dict(escenario=lab, **simulate(q)) for lab, q in sc])
out.to_csv(f"{N}/output/sim_scenarios.csv", index=False)
pd.set_option("display.width", 250); print(out.round(2).to_string(index=False))
