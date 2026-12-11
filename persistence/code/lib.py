"""lib.py - utilidades compartidas por los scripts de persistence (rutas, estimaciones, pruebas y correcciones)."""
from pathlib import Path
import os, numpy as np, pandas as pd
from scipy import stats

ROOT = Path(os.environ.get("PERSISTENCE_ROOT", Path(__file__).resolve().parents[1]))
PIC = Path(os.environ.get("PIC_ROOT", ROOT.parent)); DATA = ROOT / "data"; OUT = ROOT / "output"; FIG = ROOT / "figures"
CONTROLS = "C(Sex) + C(ageband) + C(exp_bin) + C(dotsq_c) + C(gap_bin)"   # seccion 4 de la preespecificacion


def drop_singletons(df, fe):
    """Quita filas de niveles de efectos fijos con una sola observacion (las que pyfixest descarta), para fijar una muestra comun."""
    out = df
    while True:
        n0 = len(out)
        for f in ([fe] if isinstance(fe, str) else fe):
            out = out[out.groupby(f)[f].transform("size") > 1]
        if len(out) == n0:
            return out


def est(fit, term):
    """Coeficiente, error estandar, valor p, N y numero de clusters de un termino de un modelo de pyfixest."""
    G = getattr(fit, "_G", None)
    return dict(coef=float(fit.coef()[term]), se=float(fit.se()[term]), p=float(fit.pvalue()[term]), N=int(fit._N),
                G=int(min(G)) if G is not None and len(G) else np.nan)


def wald(fit, terms):
    """Prueba de Wald conjunta de que todos los terminos son cero, con la matriz de covarianza del modelo (F con G-1 gl)."""
    names = list(fit._coefnames); idx = [names.index(t) for t in terms]
    b = np.asarray(fit.coef().values)[idx]; V = np.asarray(fit._vcov)[np.ix_(idx, idx)]
    W = float(b @ np.linalg.solve(V, b)); k = len(idx)
    G = int(min(fit._G)) if getattr(fit, "_G", None) is not None else fit._N
    return dict(F=W / k, df1=k, df2=G - 1, p=float(stats.f.sf(W / k, k, G - 1)))


def lincom(fit, weights):
    """Combinacion lineal de coeficientes {termino: peso}: estimacion, error estandar y valor p (t con G-1 gl)."""
    names = list(fit._coefnames); idx = [names.index(t) for t in weights]; w = np.array(list(weights.values()), dtype=float)
    b = np.asarray(fit.coef().values)[idx]; V = np.asarray(fit._vcov)[np.ix_(idx, idx)]
    e = float(w @ b); se = float(np.sqrt(w @ V @ w)); G = int(min(fit._G))
    return dict(coef=e, se=se, p=float(2 * stats.t.sf(abs(e / se), G - 1)))


def holm(p):
    p = np.asarray(p, dtype=float); o = np.argsort(p); m = len(p); adj = np.empty(m); run = 0.0
    for r, i in enumerate(o):
        run = max(run, (m - r) * p[i]); adj[i] = min(1.0, run)
    return adj


def bh(p):
    p = np.asarray(p, dtype=float); o = np.argsort(p)[::-1]; m = len(p); adj = np.empty(m); run = 1.0
    for r, i in enumerate(o):
        run = min(run, p[i] * m / (m - r)); adj[i] = run
    return adj


def prop_cluster(y, cl):
    """Proporcion con error estandar robusto agrupado (sin correccion de muestra finita)."""
    y = np.asarray(y, dtype=float); m = y.mean(); n = len(y)
    s = pd.Series(y - m).groupby(np.asarray(cl)).sum().values
    return m, float(np.sqrt((s ** 2).sum()) / n), n


def seq4(u4, amb):
    """Prueba de cuatro competencias de 12_persistence.py: secuencias con y2+y3=1 e y1 distinto de y4; gamma promedia los log-odds
    de persistencia por regimen inicial, lo que cancela la deriva comun."""
    c = u4[(u4[1] + u4[2] == 1) & (u4[0] != u4[3])]; pers = (c[0] == c[1]) & (c[2] == c[3]); lo = {}; rows = []
    for key, sel in [("U", c[0] == 1), ("T", c[0] == 0)]:
        x = pers[sel]; ph = x.mean(); lo[key] = (np.log(ph / (1 - ph)), np.sqrt(1 / (len(x) * ph * (1 - ph))))
        rows.append(dict(ambito=amb, grupo="starts untested" if key == "U" else "starts tested", n=len(x), pct_persistent=100 * ph, log_odds=lo[key][0], se=lo[key][1]))
    g = (lo["U"][0] + lo["T"][0]) / 2; se = 0.5 * np.sqrt(lo["U"][1] ** 2 + lo["T"][1] ** 2)
    rows.append(dict(ambito=amb, grupo="state dependence (gamma)", n=len(c), log_odds=g, se=se, odds_ratio=np.exp(g), ci_low=np.exp(g - 1.96 * se), ci_high=np.exp(g + 1.96 * se),
                     p=float(2 * stats.norm.sf(abs(g / se)))))
    rows.append(dict(ambito=amb, grupo="common drift (delta)", n=len(c), log_odds=(lo["T"][0] - lo["U"][0]) / 2, se=se))
    return rows


def stars(p):
    return "***" if p < 0.01 else "**" if p < 0.05 else "*" if p < 0.1 else ""
