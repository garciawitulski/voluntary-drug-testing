# 05_dcdh_rps.py - estudio de eventos del primer cambio de con controles a sin controles, con y sin RPS
# Estimador de de Chaisemartin y D'Haultfoeuille en su version de Python (py-did-multiplegt-dyn), con la misma
# especificacion que la estimacion principal: muestra principal, resultado
# total en kg, tiempo en competencias de carrera, 4 efectos y 3 placebos, switchers que entran al tratamiento, control
# por la fecha en anios y tendencias no parametricas por federacion. La version de Stata da el mismo punto y errores
# estandar algo menores.
# Entrada: data/base_panel.parquet   Salida: output/dcdh_rps.csv
import pandas as pd, numpy as np, polars as pl, os, time
from did_multiplegt_dyn import DidMultiplegtDyn
N = os.environ["PIC_ROOT"]
p = pd.read_parquet(f"{N}/data/base_panel.parquet", columns=["Name","Federation","Date","k","untested","TotalKg","in_main","dir_main","et_main"])
m = p[p.in_main].copy()
m["gid"] = m.groupby("Name", sort=False).ngroup(); m["fed_id"] = m.groupby("Federation", sort=False).ngroup()
m["date_years"] = (m.Date - pd.Timestamp("2010-01-01")).dt.days / 365.25
out = []
for lab, d in [("muestra principal", m), ("sin RPS", m[m.Federation != "RPS"])]:
    t0 = time.time()
    df = pl.from_pandas(d[["gid","k","untested","TotalKg","fed_id","date_years"]].astype({"untested": "float64", "k": "int64"}))
    est = DidMultiplegtDyn(df, "TotalKg", "gid", "k", "untested", effects=4, placebo=3, switchers="in", normalized=False,
                           controls=["date_years"], trends_nonparam=["fed_id"], effects_equal=False)
    est.fit(); r = est.summary()
    r = pd.DataFrame(r) if not isinstance(r, pd.DataFrame) else r
    r.insert(0, "muestra", lab); r["levantadores"] = d.Name.nunique(); r["switchers_TU"] = d[d.dir_main == "T->U"].Name.nunique(); r["segundos"] = round(time.time() - t0)
    out.append(r); print(lab, "listo en", round(time.time() - t0), "s", flush=True)
o = pd.concat(out, ignore_index=True); o.to_csv(f"{N}/output/dcdh_rps.csv", index=False)
print(o.to_string(index=False))
