# 01_build_base.py - base de trayectorias: una fila por levantador x competencia Raw (2010 a 22/11/2026)
# Entradas (data/source: extracto de la version de OpenPowerlifting del 28/11/2026; los nombres de los levantadores se
# reemplazaron por claves anonimas que conservan su orden alfabetico):
#   data/source/panel_raw.parquet   panel Raw: una inscripcion por levantador y competencia (la de mayor total)
#   data/source/entries.parquet     inscripciones Raw de OpenPowerlifting con los nueve intentos
#   data/source/meets.parquet       lugar de cada competencia (pais, estado, ciudad sede) y entradas por regimen
# Salida: data/base_panel.parquet
# Definiciones
#   regimen        = untested (1 si la inscripcion es en una division sin controles), dato de OpenPowerlifting
#   k              = numero de competencia Raw del levantador (0 = primera en el panel)
#   intentos       = valor absoluto del primer intento de cada levantamiento (los fallidos figuran con signo negativo)
#   muestra principal = la primera federacion del levantador en el panel ofrece ambos regimenes (proporcion sin controles
#                    entre 2% y 98%), su panel se corta en la primera competencia en otra federacion y tiene 2 o mas
#                    competencias
import pandas as pd, numpy as np, os
N = os.environ["PIC_ROOT"]; R = f"{N}/data/source"
pan = pd.read_parquet(f"{R}/panel_raw.parquet", columns=["Name","Sex","Federation","Date","meet_id","TotalKg","Best3SquatKg","Best3BenchKg","Best3DeadliftKg","Dots","BodyweightKg","Age","n_attempts","n_failed","k","untested","year"])
for c in ["Name","Sex","Federation"]: pan[c] = pan[c].astype(str)
att = ["Squat1Kg","Squat2Kg","Squat3Kg","Bench1Kg","Bench2Kg","Bench3Kg","Deadlift1Kg","Deadlift2Kg","Deadlift3Kg"]
e = pd.read_parquet(f"{R}/entries.parquet", columns=["Name","Equipment","valid_total","TotalKg","meet_id","Division","Place"] + att)
e = e[e.valid_total & (e.Equipment.astype(str) == "Raw")].copy(); e["Name"] = e.Name.astype(str)
e["_row"] = np.arange(len(e))
e = e.sort_values(["Name","meet_id","TotalKg","_row"], ascending=[True,True,False,True]).drop_duplicates(["Name","meet_id"])
e["Division"] = e.Division.astype(str); e["Place"] = e.Place.astype(str)
p = pan.merge(e[["Name","meet_id","Division","Place"] + att], on=["Name","meet_id"], how="left")
for l, s in [("Squat","s"),("Bench","b"),("Deadlift","d")]:
    x = p[f"{l}1Kg"]; p[f"o_{s}"] = np.where(x.notna() & (x != 0), x.abs(), np.nan)
    p[f"ok1_{s}"] = np.where(x.notna() & (x != 0), (x > 0).astype(float), np.nan)        # primer intento valido
p["o_sum"] = p.o_s + p.o_b + p.o_d
p["openers"] = p.o_sum.notna().astype("int8")
meets = pd.read_parquet(f"{R}/meets.parquet")[["meet_id","MeetCountry","MeetState","MeetName","cid","n_t","n_u"]]
p = p.merge(meets, on="meet_id", how="left")
p = p.sort_values(["Name","k"]).reset_index(drop=True)
# ---- muestra principal
shu = p.groupby("Federation").untested.mean(); p["fed_mixed"] = p.Federation.map((shu > 0.02) & (shu < 0.98)).astype(bool)
g = p.groupby("Name", sort=False)
p["fed0"] = g.Federation.transform("first"); p["mixed0"] = g.fed_mixed.transform("first")
p["_mk"] = np.where(p.Federation != p.fed0, p.k, np.nan); p["mig_k"] = p.groupby("Name", sort=False)._mk.transform("min")
inm = p.mixed0 & (p.mig_k.isna() | (p.k < p.mig_k))
p["in_main"] = inm & (inm.groupby(p.Name).transform("sum") >= 2)
m = p[p.in_main]; g = m.groupby("Name", sort=False)
r0 = g.untested.transform("first"); ck = np.where(m.untested != r0, m.k, np.nan)
swk = pd.Series(ck, index=m.index).groupby(m.Name).transform("min")
p.loc[m.index, "swk_main"] = swk; p.loc[m.index, "r0_main"] = r0
p["dir_main"] = np.where(~p.in_main, "", np.where(p.swk_main.isna(), "never", np.where(p.r0_main == 0, "T->U", "U->T")))
p["et_main"] = p.k - p.swk_main
# ---- secuencia completa (cualquier federacion): regimen previo y siguiente, fechas y federacion siguiente
g = p.groupby("Name", sort=False)
for c in ["untested","Date","Federation","TotalKg","k"]:
    p[f"prev_{c}"] = g[c].shift(1); p[f"next_{c}"] = g[c].shift(-1)
p["n_meets"] = g.k.transform("size"); p["first_regime"] = g.untested.transform("first")
p["ever_u_before"] = (g.untested.cumsum() - p.untested > 0).astype("int8")              # compitio sin controles antes de esta competencia
p["n_u_before"] = (g.untested.cumsum() - p.untested).astype("int16"); p["n_t_before"] = (p.k - p.n_u_before).astype("int16")
p = p.drop(columns=["_mk"])
p.to_parquet(f"{N}/data/base_panel.parquet", index=False)
END = p.Date.max()
mm = p[p.in_main]
print("panel:", len(p), "filas |", p.Name.nunique(), "levantadores |", p.Federation.nunique(), "federaciones | hasta", END.date())
print("muestra principal:", len(mm), "filas |", mm.Name.nunique(), "levantadores |", mm.Federation.nunique(), "federaciones | T->U:", mm[mm.dir_main=="T->U"].Name.nunique(), "| U->T:", mm[mm.dir_main=="U->T"].Name.nunique())
print("intentos iniciales registrados: panel %.1f%% | muestra principal %.1f%% | primer torneo sin controles de los T->U %.1f%%" % (100*p.openers.mean(), 100*mm.openers.mean(), 100*mm[(mm.dir_main=="T->U") & (mm.et_main==0)].openers.mean()))
print("EE. UU.: %.1f%% de las filas del panel, %.1f%% de la muestra principal" % (100*(p.MeetCountry=="USA").mean(), 100*(mm.MeetCountry=="USA").mean()))
