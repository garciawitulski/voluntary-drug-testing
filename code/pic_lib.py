# pic_lib.py - funciones comunes de la etapa B
# pairs_frame reconstruye, con las mismas lineas que 02_expectations.py, el marco de pares con todas las variables del
# ajuste (mismo orden de filas que data/pairs.parquet). analysis_frame arma las competencias indice de las cuatro
# muestras de 03_prepare_ladders.py con los resultados de seguimiento de 12, 24 y 36 meses.
import pandas as pd, numpy as np
from sklearn.model_selection import GroupKFold

BASE_NUM = ["gap_y", "gap_y2", "lvl_F", "lvl_M", "dlbw", "bw_miss"]
CATS = ["kbin", "sex_age", "Federation", "year"]
OPEN3 = ["g_s", "g_s2", "g_b", "g_b2", "g_d", "g_d2"]
OPEN1 = ["g_s", "g_s2"]


def pairs_frame(N):
    p = pd.read_parquet(f"{N}/data/base_panel.parquet")
    g = p.groupby("Name", sort=False)
    for c in ["Best3SquatKg", "Best3BenchKg", "Best3DeadliftKg", "BodyweightKg", "Dots", "meet_id", "o_sum", "n_failed", "n_attempts"]:
        p[f"prev_{c}"] = g[c].shift(1)
    d = p[p.prev_k.notna() & (p.prev_Federation == p.Federation)].copy()
    d["dY"] = d.TotalKg - d.prev_TotalKg
    d["gap_y"] = (d.Date - d.prev_Date).dt.days / 365.25
    d["kbin"] = np.minimum(d.k, 10).astype(int)
    d["age_g"] = np.select([d.Age.isna(), d.Age < 24, d.Age < 40], ["sin dato", "<24", "24-39"], "40+")
    d["lvl"] = d.prev_TotalKg / 100
    d["dlbw"] = np.log(d.BodyweightKg / d.prev_BodyweightKg); d["bw_miss"] = d.dlbw.isna().astype(float); d["dlbw"] = d.dlbw.fillna(0).clip(-0.3, 0.3)
    d["g_s"] = d.o_s - d.prev_Best3SquatKg; d["g_b"] = d.o_b - d.prev_Best3BenchKg; d["g_d"] = d.o_d - d.prev_Best3DeadliftKg
    d["pair"] = np.where(d.prev_untested == 0, "T", "U") + np.where(d.untested == 0, "T", "U")
    d["is_ref"] = (d.pair == "TT") & d.fed_mixed & (d.ever_u_before == 0) & d.dY.notna() & d.gap_y.notna() & d.lvl.notna()
    d = d[d.dY.notna() & d.gap_y.notna() & d.lvl.notna() & (d.gap_y > 0)].copy()
    d["sex_age"] = d.Sex + "_" + d.age_g
    d["gap_y2"] = d.gap_y ** 2; d["lvl_F"] = d.lvl * (d.Sex == "F"); d["lvl_M"] = d.lvl * (d.Sex != "F")
    for v in ["g_s", "g_b", "g_d"]: d[v + "2"] = d[v] ** 2
    d["dsq"] = d.Best3SquatKg - d.prev_Best3SquatKg          # cambio de la mejor sentadilla
    return d.reset_index(drop=True)


def design(df, extra, levels):
    """Constante, variables continuas, indicadores (niveles tomados de los pares de referencia) y, al final, los terminos de intentos."""
    cols = [np.ones(len(df))] + [df[v].values.astype(float) for v in BASE_NUM]
    for c in CATS:
        v = df[c].values
        for l in levels[c][1:]: cols.append((v == l).astype(float))
    cols += [df[v].values.astype(float) for v in extra]
    return np.column_stack(cols)


def fold_ids(names, n_splits=5):
    """Particion por levantador identica a la de 02_expectations.py (GroupKFold sobre las filas de ajuste, en su orden)."""
    f = np.empty(len(names), int)
    for i, (_, te) in enumerate(GroupKFold(n_splits=n_splits).split(np.zeros(len(names)), groups=names)): f[te] = i
    return f


def analysis_frame(d):
    """Competencias indice de las cuatro muestras (tipo d1_tu, d2_ut, d3_tt, d4_uu) con resultados a 12, 24 y 36 meses (0/100)."""
    END = d.Date.max()
    sets = {"d1_tu": (d.dir_main == "T->U") & (d.et_main == 0) & (d.pair == "TU"),
            "d2_ut": (d.dir_main == "U->T") & (d.et_main == 0) & (d.pair == "UT"),
            "d3_tt": (d.pair == "TT") & d.in_main & (d.ever_u_before == 0),
            "d4_uu": (d.pair == "UU") & d.in_main}
    tipo = pd.Series("", index=d.index)
    for k, m in sets.items(): tipo[m] = k
    a = d[tipo != ""].copy(); a["tipo"] = tipo[tipo != ""]
    gapn = (a.next_Date - a.Date).dt.days
    same = (a.next_untested == a.untested)
    for W, s in [(365, "12"), (730, ""), (1095, "36")]:
        a["elig" + s] = a.Date <= END - pd.Timedelta(days=W)
        ag = (a.next_k.notna() & (gapn <= W)).astype(int)
        a["again" + s] = ag; a["none" + s] = 100.0 * (1 - ag)
        a["stay" + s] = np.where(ag == 1, 100.0 * same, np.nan); a["leave" + s] = 100.0 - a["stay" + s]
        a["stay_all" + s] = 100.0 * ((ag == 1) & same); a["leave_all" + s] = 100.0 * ((ag == 1) & ~same)
    a["female"] = (a.Sex == "F").astype(int); a["kbin_f"] = "k" + a.kbin.astype(str)
    return a
