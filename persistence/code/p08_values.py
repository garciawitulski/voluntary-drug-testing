"""p08_values.py - todas las cifras nuevas que citan el manuscrito y el suplemento, formateadas, en paper/values.json.

Las cifras de la primera etapa del proyecto se toman de paper/values.json de la raiz con el marcador {{o:clave}} (no se copian aca).
Cada valor sale de un archivo de persistence/output/ o de output/boot_summary.csv de la primera etapa; nada se escribe a mano.
"""
import os, sys, json
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *

V = {}
def fm(x, d=1):
    s = f"{x:,.{d}f}"
    return s.replace("-", "−")
def fi(x): return f"{int(round(x)):,}"
def pp(p): return "< 0.001" if p < 0.001 else f"= {p:.3f}"
def put(k, x, d=1): V[k] = fm(x, d)
rd = lambda f_: pd.read_csv(OUT / f_)

# ---------- muestra y eventos
sc = rd("v1_sample_counts.csv").set_index("concepto").valor
V["dec_all"] = fi(sc["decisiones de la muestra principal"]); V["dec_same"] = fi(sc["decisiones en eventos con ambos regimenes (mismo sexo)"])
V["dec_main"] = fi(sc["decisiones en eventos con ambos regimenes, sin federaciones con asignacion obligatoria (muestra principal)"])
V["lif_main"] = fi(sc["levantadores en la muestra principal"]); V["ev_main"] = fi(sc["eventos en la muestra principal"]); V["fed_main"] = fi(sc["federaciones en la muestra principal"])
put("pct_uspa_main", sc["decisiones principales en USPA (%)"]); V["n_forced"] = fi(sc["federaciones con asignacion obligatoria"])
put("months_between", sc["meses medianos entre competencias, sin cambio de regimen"])
V["dec_single"] = fi(sc["decisiones con ambos regimenes en el registro unico (mismo sexo)"]); V["dec_city"] = fi(sc["decisiones con coincidencia de ciudad, fecha y federacion"])
V["dec_age"] = fi(sc["decisiones con ambos regimenes en el evento por sexo y franja de edad"]); V["dec_region"] = fi(sc["decisiones con ambos regimenes en la region +-30 dias"])
V["deb_all"] = fi(sc["debuts en federaciones con ambos regimenes"]); V["deb_main"] = fi(sc["debuts en eventos con ambos regimenes, sin asignacion obligatoria"])
V["deb_one"] = fi(sc["de ellos, una sola competencia en el panel"]); put("deb_one_pct", 100 * sc["de ellos, una sola competencia en el panel"] / sc["debuts en eventos con ambos regimenes, sin asignacion obligatoria"])
et = rd("v1_event_types.csv").set_index("ev_type")
put("pct_pairs", et.loc["pair of single-regime records", "pct"]); put("pct_single", et.loc["single record", "pct"])
fsx = rd("v1_federation_status.csv"); V["forced_list"] = ", ".join(sorted(fsx[fsx.asignacion_obligatoria == 1].Federation))
tm = rd("v1_switch_timing.csv").set_index("Federation")
for k, c in [("tim_uspa_ut6", "pct_sin_a_con_en_6m"), ("tim_uspa_tu6", "pct_con_a_sin_en_6m"), ("tim_uspa_ut12", "pct_sin_a_con_en_12m"), ("tim_uspa_tu12", "pct_con_a_sin_en_12m"),
             ("tim_uspa_med_ut", "mediana_meses_sin_a_con"), ("tim_uspa_med_tu", "mediana_meses_con_a_sin")]:
    put(k, tm.loc["USPA", c])

# ---------- series de oportunidades
ser = rd("p1_opportunity_series.csv").set_index("year")
for y in [2014, 2016, 2019, 2020, 2022, 2023, 2024, 2025, 2026]:
    put(f"same_{y}", ser.loc[y, "pct_same_event"]); put(f"tested_{y}", ser.loc[y, "pct_tested"]); put(f"stay_{y}", ser.loc[y, "stay_rate"])
V["same_lo_1622"] = fm(ser.loc[2016:2022, "pct_same_event"].min()); V["same_hi_1622"] = fm(ser.loc[2016:2022, "pct_same_event"].max())
fs = rd("r1_first_stage.csv").set_index("q")
V["fs_days_pre_max"] = fm(fs.loc["2021Q1":"2022Q4", "pct_city_days_combined"].max()); put("fs_days_2023q2", fs.loc["2023Q2", "pct_city_days_combined"])
put("fs_days_2024q2", fs.loc["2024Q2", "pct_city_days_combined"]); put("fs_days_2024q3", fs.loc["2024Q3", "pct_city_days_combined"])
put("fs_days_2025q4", fs.loc["2025Q4", "pct_city_days_combined"]); put("fs_days_last", fs.pct_city_days_combined.iloc[-1]); V["fs_last_q"] = fs.index[-1]
put("fs_dec_2026q3", fs.loc["2026Q3", "pct_decisions_same_event"]); put("fs_dec_2024q2", fs.loc["2024Q2", "pct_decisions_same_event"])
ad = rd("r1_adoption.csv").set_index("year").venues
for y in ["2023", "2024", "2025", "2026"]:
    V[f"adopt_{y}"] = fi(ad.loc[y])
V["adopt_pre"] = fi(ad.loc["before 2023 (excluded)"])
cd = rd("r1_combined_days.csv").set_index("year").combined_city_days
for y in [2023, 2024, 2025]:
    V[f"comb_{y}"] = fi(cd.get(y, 0))
V["comb_pre"] = fi(cd[cd.index < 2023].sum()); V["adopt_total"] = fi(ad.loc[["2023", "2024", "2025", "2026"]].sum())

# ---------- persistencia
st = rd("p1_stay_rates.csv").set_index(["sample", "previous"])
for s_, k in [("same-event options", "same"), ("other decisions", "other"), ("all decisions", "all")]:
    for p_, kk in [("tested", "T"), ("untested", "U"), ("any", "any")]:
        put(f"stay_{k}_{kk}", st.loc[(s_, p_), "stay_rate"]); put(f"stay_{k}_{kk}_se", st.loc[(s_, p_), "se"], 2); V[f"stay_{k}_{kk}_n"] = fi(st.loc[(s_, p_), "n"])
put("sw_same_TU", 100 - st.loc[("same-event options", "tested"), "stay_rate"]); put("sw_same_UT", 100 - st.loc[("same-event options", "untested"), "stay_rate"])
lad = rd("p1_ladder.csv").set_index("column")
for c in ["(1)", "(2)", "(3)", "(4)", "(5)"]:
    k = c.strip("()"); put(f"lad{k}", 100 * lad.loc[c, "coef"]); put(f"lad{k}_se", 100 * lad.loc[c, "se"], 2)
V["lad_n"] = fi(lad.loc["(5)", "N"]); V["lad_lif"] = fi(lad.loc["(5)", "G"]); V["lad_ev"] = fi(lad.loc["(5)", "events"])
put("lad5_lo", 100 * (lad.loc["(5)", "coef"] - 1.96 * lad.loc["(5)", "se"])); put("lad5_hi", 100 * (lad.loc["(5)", "coef"] + 1.96 * lad.loc["(5)", "se"]))
rob = rd("p1_robustness.csv").set_index("check")
RK = {"same city, date and federation": "rob_city", "single records with both regimes": "rob_single", "both regimes for the same sex and age band": "rob_age",
      "including federations with forced assignment": "rob_forced", "errors clustered by event": "rob_clev", "event and person fixed effects (biased towards zero)": "rob_person",
      "USPA only": "rob_uspa", "federations other than USPA": "rob_other", "Tested/Open pairs only": "rob_pairs"}
for c, k in RK.items():
    put(k, 100 * rob.loc[c, "coef"]); put(k + "_se", 100 * rob.loc[c, "se"], 2); V[k + "_n"] = fi(rob.loc[c, "N"])
    put(k + "_stayU", rob.loc[c, "stay_untested"]); put(k + "_stayT", rob.loc[c, "stay_tested"])
core = ["same city, date and federation", "single records with both regimes", "both regimes for the same sex and age band", "including federations with forced assignment", "main specification (column 5)"]
put("rob_lo", 100 * rob.loc[core, "coef"].min()); put("rob_hi", 100 * rob.loc[core, "coef"].max())
sq = rd("p1_seq4.csv"); V["seq_restricted_n"] = fi(sq[(sq.ambito == "meets 2 to 4 at same-event options") & (sq.grupo.str.startswith("state"))].n.iloc[0])

# ---------- heterogeneidad
gp = rd("h1_gaps.csv"); gp["level"] = gp.level.astype(str)
for r in gp.itertuples():
    k = {"M": "men", "F": "women", "<=23": "age23", "24-39": "age2439", ">=40": "age40", "1": "exp1", "2-3": "exp23", "4-9": "exp49", ">=10": "exp10",
         "other": "champ0", "championship": "champ1"}.get(r.level, None)
    if r.dimension == "strength":
        k = f"q{r.level}"
    if r.dimension == "experience" and r.level == "1":
        k = "exp1"
    put(f"gap_{k}", 100 * r.gap); put(f"gap_{k}_se", 100 * r.se, 2); V[f"gap_{k}_n"] = fi(r.n)
ts = rd("h1_tests.csv").set_index("dimension")
for dmn, k in [("sex", "sex"), ("age", "age"), ("experience", "exp"), ("strength", "str"), ("competitive level", "champ")]:
    put(f"het_{k}_F", ts.loc[dmn, "F"], 2); V[f"het_{k}_p"] = pp(ts.loc[dmn, "p"]); V[f"het_{k}_holm"] = pp(ts.loc[dmn, "p_holm"])
cn = rd("h1_contrasts.csv"); cn["level"] = cn.level.astype(str)
for r in cn.itertuples():
    k = {"F": "women", "<=23": "age23", ">=40": "age40", "2-3": "exp23", "4-9": "exp49", ">=10": "exp10", "championship": "champ1"}.get(r.level) if r.dimension != "strength" else f"q{r.level}"
    put(f"dif_{k}", 100 * r.diff); put(f"dif_{k}_se", 100 * r.se, 2); V[f"dif_{k}_q"] = pp(r.q_bh); V[f"dif_{k}_p"] = pp(r.p)
sbg = rd("h1_stay_by_group.csv"); sbg["level"] = sbg.level.astype(str)
for lev, k in [("1", "exp1"), ("4-9", "exp49"), ("5", "q5"), ("1", "q1")]:
    dim = "strength" if k.startswith("q") else "experience"
    for prev in ["tested", "untested"]:
        put(f"sbg_{k}_{prev[0].upper()}", sbg[(sbg.dimension == dim) & (sbg.level == lev) & (sbg.previous == prev)].stay_rate.iloc[0])

# ---------- debutantes
co = rd("h2_debut_model.csv").set_index("term")
for t, k in [("C(Sex, Treatment('M'))[T.F]", "women"), ("C(ageband, Treatment('24-39'))[T.<=23]", "age23"), ("C(ageband, Treatment('24-39'))[T.>=40]", "age40"),
             ("C(dotsq_c, Treatment('1'))[T.2]", "q2"), ("C(dotsq_c, Treatment('1'))[T.3]", "q3"), ("C(dotsq_c, Treatment('1'))[T.4]", "q4"), ("C(dotsq_c, Treatment('1'))[T.5]", "q5")]:
    put(f"deb_{k}", 100 * co.loc[t, "coef"]); put(f"deb_{k}_se", 100 * co.loc[t, "se"], 2)
V["deb_n"] = fi(co.N.iloc[0]); V["deb_ev"] = fi(co.events.iloc[0])
dt = rd("h2_debut_tests.csv").set_index("characteristic")
for k in ["sex", "age", "strength"]:
    V[f"debt_{k}_holm"] = pp(dt.loc[k, "p_holm"]); put(f"debt_{k}_F", dt.loc[k, "F"], 1)
lv = rd("h2_debut_level.csv").iloc[0]; put("deb_champ", 100 * lv.coef); put("deb_champ_se", 100 * lv.se, 2); V["deb_champ_p"] = pp(lv.p); put("deb_champ_share", lv.share_champ)
c13 = rd("h2_debut_2013.csv").set_index("term"); put("deb13_q5", 100 * c13.loc["C(dotsq_c, Treatment('1'))[T.5]", "coef"]); put("deb13_women", 100 * c13.loc["C(Sex, Treatment('M'))[T.F]", "coef"])
dm = rd("h2_debut_means.csv"); dm["level"] = dm.level.astype(str)
g_ = lambda c, l: dm[(dm.characteristic == c) & (dm.level == l)].pct_tested.iloc[0]
put("debm_all", g_("all", "all")); put("debm_F", g_("sex", "F")); put("debm_M", g_("sex", "M")); put("debm_age23", g_("age", "<=23")); put("debm_age2439", g_("age", "24-39"))
put("debm_age40", g_("age", ">=40")); put("debm_q1", g_("strength", "1")); put("debm_q5", g_("strength", "5")); put("debm_q2", g_("strength", "2"))
rt = rd("h2_debut_return.csv")
put("ret_T", rt.iloc[0].pct_return24); put("ret_U", rt.iloc[1].pct_return24); put("one_T", rt.iloc[0].pct_one_timer); put("one_U", rt.iloc[1].pct_one_timer)
put("ret_dif", rt.iloc[2].pct_return24); put("ret_dif_se", rt.iloc[2].se, 2); V["ret_dif_p"] = pp(rt.iloc[2].p); V["ret_n"] = fi(rt.iloc[2].n)
V["ret_nT"] = fi(rt.iloc[0].n); V["ret_nU"] = fi(rt.iloc[1].n)
nv = rd("h2_novice_vs_experienced.csv").set_index("group").pct_tested
for g, k in [("1", "1"), ("2-3", "23"), ("4-9", "49"), (">=10", "10")]:
    put(f"nv{k}_T", nv[f"{g} previous meets, last tested"]); put(f"nv{k}_U", nv[f"{g} previous meets, last untested"])
nvn = rd("h2_novice_vs_experienced.csv").set_index("group").n
V["nv10_nT"] = fi(nvn[">=10 previous meets, last tested"]); V["nv10_nU"] = fi(nvn[">=10 previous meets, last untested"])

# ---------- expectativas
su = rd("e1_summary.csv").set_index("measure")
for m_ in ["pct", "win", "rec"]:
    put(f"ex_{m_}_mean", su.loc[f"delta_{m_}", "mean"]); put(f"ex_{m_}_sd", su.loc[f"delta_{m_}", "sd"]); put(f"ex_{m_}_sdev", su.loc[f"delta_{m_}", "sd_within_event"])
    put(f"ex_{m_}_sdlif", su.loc[f"delta_{m_}", "sd_within_person"]); put(f"ex_{m_}_pos", su.loc[f"delta_{m_}", "pct_positive"])
    put(f"ex_{m_}_T", su.loc[f"{m_}_T", "mean"]); put(f"ex_{m_}_U", su.loc[f"{m_}_U", "mean"])
V["ex_n"] = fi(su.loc["decisions with support (main sample)", "mean"]); put("ex_support", su.loc["share of main-sample decisions with support", "mean"])
em = rd("e1_main.csv").set_index("measure")
for m_ in ["pct", "win", "rec"]:
    put(f"em_{m_}", 100 * em.loc[m_, "coef"], 2); put(f"em_{m_}_se", 100 * em.loc[m_, "se"], 2); V[f"em_{m_}_p"] = pp(em.loc[m_, "p"]); V[f"em_{m_}_holm"] = pp(em.loc[m_, "p_holm"])
V["em_n"] = fi(em.N.iloc[0])
put("em_win_sdev_effect", 100 * em.loc["win", "coef"] * su.loc["delta_win", "sd_within_event"] / 10, 1)
put("em_pct_sdev_effect", 100 * em.loc["pct", "coef"] * su.loc["delta_pct", "sd_within_event"] / 10, 1)
ec = rd("e1_complement.csv"); ec = ec[ec.fe == "Name + year"].set_index("measure")
for m_ in ["pct", "win", "rec"]:
    put(f"ec_{m_}", 100 * ec.loc[m_, "coef"], 2); put(f"ec_{m_}_se", 100 * ec.loc[m_, "se"], 2)
V["ec_n"] = fi(ec.N.iloc[0]); V["ec_lif"] = fi(ec.lifters.iloc[0])
el = rd("e1_ladder.csv")
put("el_pct1", 100 * el[(el.measure == "pct") & (el.column == "(1)")].coef.iloc[0], 2)
put("el_win1", 100 * el[(el.measure == "win") & (el.column == "(1)")].coef.iloc[0], 2)
bn = rd("e1_bins.csv"); put("bin_lo", bn.pct_tested.iloc[0]); put("bin_lo_d", bn.d_pct.iloc[0]); put("bin_rest_lo", bn.pct_tested.iloc[1:].min()); put("bin_rest_hi", bn.pct_tested.iloc[1:].max())
put("bin_hi_d", bn.d_pct.iloc[-1])

# ---------- reglas de USPA
rm = rd("r1_main.csv").set_index("outcome"); es_ = rd("r1_event_study.csv")
for o in ["switch", "compete", "tested", "untested"]:
    put(f"ru_{o}", 100 * rm.loc[o, "coef"]); put(f"ru_{o}_se", 100 * rm.loc[o, "se"], 2); V[f"ru_{o}_holm"] = pp(rm.loc[o, "p_holm"]); put(f"ru_{o}_pre", 100 * rm.loc[o, "pre_mean_treated"])
    r2 = es_[(es_.outcome == o) & (es_.rel == -2)].iloc[0]; put(f"ru_{o}_m2", 100 * r2.coef); put(f"ru_{o}_m2_se", 100 * r2.se, 2)
put("ru_switch_lo", 100 * (rm.loc["switch", "coef"] - 1.96 * rm.loc["switch", "se"])); put("ru_switch_hi", 100 * (rm.loc["switch", "coef"] + 1.96 * rm.loc["switch", "se"]))
V["ru_stacks"] = fi(rm.stacks.iloc[0]); V["ru_treated"] = fi(rm.treated_lifters.iloc[0]); V["ru_controls"] = fi(rm.control_person_stacks.iloc[0]); V["ru_clusters"] = fi(rm.clusters.iloc[0])
V["ru_N"] = fi(rm.N.iloc[0])

# ---------- descomposicion original (bootstrap del manuscrito original)
B = pd.read_csv(PIC / "output" / "boot_summary.csv").set_index(["modelo", "termino"])
for (m_, t), k in [(("C5_sigue_sin_controles_todos", "antic10"), "dec_stay"), (("C5_sigue_sin_controles_todos", "unexp10"), "dec_stay_u"), (("L1", "antic10"), "dec_ret"),
                   (("L1", "unexp10"), "dec_ret_u"), (("L5", "antic10"), "dec_none")]:
    put(k, B.loc[(m_, t), "estimacion"], 2); put(k + "_se", B.loc[(m_, t), "ee_bootstrap"], 2)
V["dec_n"] = fi(B.loc[("C5_sigue_sin_controles_todos", "antic10"), "n"])

bb = pd.read_parquet(DATA / "debuts.parquet"); put("debm_all_full", 100 * bb[bb.main_event == 1].tested.mean())
V["n_mx"] = fi(lad.loc["(5)", "N"] - ts.loc["sex", "N"]); V["n_age_missing"] = fi(lad.loc["(5)", "N"] - ts.loc["age", "N"]); V["n_str_missing"] = fi(lad.loc["(5)", "N"] - ts.loc["strength", "N"])
evr = pd.read_parquet(DATA / "events.parquet"); V["n_records"] = fi(len(evr)); V["n_mixed_records"] = fi((evr.rec_kind == "mixed").sum())
V["n_events_both"] = fi(evr[evr.ev_both == 1].event_id.nunique()); V["n_pair_events"] = fi(evr[(evr.ev_both == 1) & (evr.ev_records > 1)].event_id.nunique())

# ---------- chequeos agregados exploratorios, agregados despues de ver los resultados (p03_stay_decomposition.py)
ss = rd("p1_stay_shiftshare.csv").set_index(["period", "component"]).value
put("ss_change_2326", ss[("2023-2026", "change")]); put("ss_comp_2326", ss[("2023-2026", "composition")])
put("ss_within_2326", ss[("2023-2026", "within")]); put("ss_comppct_2326", ss[("2023-2026", "composition_share_pct")], 0)
yr = rd("p1_stay_rates_year.csv").set_index(["year", "prev_tested"]).stay_rate
for y_ in (2023, 2026):
    put(f"ssame_T_{y_}", yr[(y_, 1)]); put(f"ssame_U_{y_}", yr[(y_, 0)])
gr = rd("p1_stay_gap_raw.csv").set_index("sample").raw_gap
put("rawgap_same", gr["same-event options"]); put("rawgap_other", gr["other decisions"])
dr = rd("p1_switch_direction.csv").set_index("sample")
put("into_T_same", dr.loc["same-event options", "pct_into_tested"]); put("into_T_other", dr.loc["other decisions", "pct_into_tested"])
V["sw_n_same"] = fi(dr.loc["same-event options", "switches"])
put("prevT_same", dr.loc["same-event options", "pct_prev_tested"]); put("prevT_other", dr.loc["other decisions", "pct_prev_tested"])
nl = rd("p1_noloc_counts.csv").iloc[0]
V["n_noloc"] = fi(nl.n_noloc); put("pct_noloc", nl.pct_noloc); V["n_noloc_both"] = fi(nl.n_noloc_both)
rn = rd("p1_robust_noloc.csv").iloc[0]
put("rob_noloc", 100 * rn.coef); put("rob_noloc_se", 100 * rn.se, 2); V["rob_noloc_n"] = fi(rn.N)

json.dump(V, open(ROOT / "paper" / "values.json", "w"), ensure_ascii=False, indent=0)
print(len(V), "values"); print({k: V[k] for k in list(V)[:40]})
