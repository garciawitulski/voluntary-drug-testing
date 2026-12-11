# 03_prepare_ladders.py - muestras de analisis para las escaleras (una fila por competencia indice)
# Entrada: data/pairs.parquet   Salidas: output/samples/{d1_tu,d2_ut,d3_tt,d4_uu}.csv y output/sample_counts.csv
# Competencia indice j (con su par previo j-1 en la misma federacion) y destino = primera competencia Raw posterior,
# en cualquier federacion, dentro de 24 meses. Solo indices con 24 meses de seguimiento posible (hasta 22/11/2024).
#   d1_tu  primer torneo sin controles de quienes cambian de con controles a sin controles (muestra principal)
#   d2_ut  primer torneo con controles de quienes cambian de sin controles a con controles (muestra principal)
#   d3_tt  torneos con controles de levantadores que nunca compitieron sin controles (muestra principal)
#   d4_uu  torneos sin controles precedidos por otro sin controles (muestra principal)
#   d5_entry torneos con controles de quienes nunca compitieron sin controles, incluido el primero (sin par previo)
#   pool   las cuatro primeras juntas, con su tipo
# Resultados (0/100): stay = el destino es del mismo regimen que el indice, entre quienes vuelven a competir en 24 meses;
#   leave = 100 - stay; none = no hay competencia en 24 meses (sobre todos los indices).
# Exposiciones en multiplos de 10 kg: anticipado (antic10), inesperado (unexp10), sus versiones con solo el intento de
# sentadilla (antic_s10, unexp_s10), realizado neto (res10) y las partes positiva y negativa de cada una.
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]; os.makedirs(f"{N}/output/samples", exist_ok=True)
d = pd.read_parquet(f"{N}/data/pairs.parquet")
END = d.Date.max(); W = 730
d["elig"] = d.Date <= END - pd.Timedelta(days=W)
gapn = (d.next_Date - d.Date).dt.days
d["again"] = (d.next_k.notna() & (gapn <= W)).astype(int)
d["none"] = 100.0 * (1 - d.again)
same = (d.next_untested == d.untested)
d["stay"] = np.where(d.again == 1, 100.0 * same, np.nan); d["leave"] = 100.0 - d.stay
d["again_open"] = d.next_k.notna().astype(int); d["stay_open"] = np.where(d.again_open == 1, 100.0 * same, np.nan)
for c in ["antic", "unexp", "antic_s", "unexp_s", "res"]:
    d[c + "10"] = d[c] / 10; d[c + "10_pos"] = d[c + "10"].clip(lower=0); d[c + "10_neg"] = d[c + "10"].clip(upper=0)
d["kbin_f"] = "k" + d.kbin.astype(str); d["female"] = (d.Sex == "F").astype(int)
d["first_in_regime"] = 1
sets = {
    "d1_tu": d[(d.dir_main == "T->U") & (d.et_main == 0) & (d.pair == "TU")],
    "d2_ut": d[(d.dir_main == "U->T") & (d.et_main == 0) & (d.pair == "UT")],
    "d3_tt": d[(d.pair == "TT") & d.in_main & (d.ever_u_before == 0)],
    "d4_uu": d[(d.pair == "UU") & d.in_main],
}
keep = ["Name","Federation","year","Date","female","age_g","lvl","kbin_f","gap_y","dlbw","elig","again","none","stay","leave","again_open","stay_open",
        "antic10","unexp10","antic_s10","unexp_s10","res10","antic10_pos","antic10_neg","unexp10_pos","unexp10_neg","res10_pos","res10_neg",
        "n_u_before","n_t_before","MeetCountry","Division","TotalKg","dY","untested"]
rows = []
for k, x in sets.items():
    x[keep].to_csv(f"{N}/output/samples/{k}.csv", index=False)
    e = x[x.elig]; a = e[e.again == 1]; ao = a[a.unexp10.notna()]
    rows.append(dict(muestra=k, indices=len(x), con_24m=len(e), reaparecen_24m=len(a), pct_reaparece=100*len(a)/len(e), pct_stay=a.stay.mean(),
                     con_intentos_y_reaparecen=len(ao), pct_stay_con_intentos=ao.stay.mean(), levantadores=e.Name.nunique(), federaciones=e.Federation.nunique(),
                     de_antic10=ao.antic10.std(), de_unexp10=ao.unexp10.std(), pct_eeuu=100*(e.MeetCountry=="USA").mean()))
# ---- muestra conjunta de los cuatro tipos de competencia indice (para la escalera de permanencia en competencia)
pool = pd.concat([x[keep].assign(tipo=k) for k, x in sets.items()], ignore_index=True)
pool.to_csv(f"{N}/output/samples/pool.csv", index=False)
# ---- d5_entry: torneos con controles de levantadores que nunca compitieron sin controles (muestra principal), incluido el primero
b = pd.read_parquet(f"{N}/data/base_panel.parquet")
b = b[b.in_main & (b.untested == 0) & (b.ever_u_before == 0) & b.Dots.notna()].copy()
b["elig"] = b.Date <= END - pd.Timedelta(days=W)
gn = (b.next_Date - b.Date).dt.days
b["again"] = (b.next_k.notna() & (gn <= W)).astype(int); b["none"] = 100.0 * (1 - b.again)
b["leave"] = np.where(b.again == 1, 100.0 * (b.next_untested == 1), np.nan)
b["dots50"] = b.Dots / 50; b["female"] = (b.Sex == "F").astype(int)
b["age_g"] = np.select([b.Age.isna(), b.Age < 24, b.Age < 40], ["sin dato", "<24", "24-39"], "40+")
b["kbin_f"] = "k" + np.minimum(b.k, 10).astype(int).astype(str)
b["dots_dec"] = b.groupby(["Sex", "year"]).Dots.transform(lambda x: pd.qcut(x, 10, labels=False, duplicates="drop")) + 1
b[["Name","Federation","year","female","age_g","kbin_f","elig","again","none","leave","dots50","dots_dec","Dots","k","MeetCountry"]].to_csv(f"{N}/output/samples/d5_entry.csv", index=False)
e5 = b[b.elig]; a5 = e5[e5.again == 1]
rows.append(dict(muestra="d5_entry", indices=len(b), con_24m=len(e5), reaparecen_24m=len(a5), pct_reaparece=100*len(a5)/len(e5), pct_stay=100 - a5.leave.mean(),
                 levantadores=e5.Name.nunique(), federaciones=e5.Federation.nunique(), pct_eeuu=100*(e5.MeetCountry=="USA").mean()))
c = pd.DataFrame(rows); c.to_csv(f"{N}/output/sample_counts.csv", index=False)
print(c.round(2).to_string(index=False))
