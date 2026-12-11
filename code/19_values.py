# 19_values.py - valores numericos que usa el manuscrito, tomados de las salidas (ningun numero se escribe a mano en el texto)
# Entradas: data/base_panel.parquet, data/pairs.parquet y los CSV de output/. Salida: paper/values.json
# Las estimaciones de regresion no pasan por este archivo: el armado del manuscrito (20_build_paper.py) las lee
# directamente de output/boot_summary.csv con marcadores {{est:MODELO:TERMINO}}, {{se:...}}, {{n:MODELO}}.
import pandas as pd, numpy as np, os, json
N = os.environ["PIC_ROOT"]; O = f"{N}/output"; V = {}
def c(x): return f"{int(round(x)):,}"
def f(x, d=1): return f"{x:.{d}f}".replace("-", "−")
p = pd.read_parquet(f"{N}/data/base_panel.parquet"); m = p[p.in_main]
V["panel_rows"] = c(len(p)); V["panel_lifters"] = c(p.Name.nunique()); V["panel_feds"] = c(p.Federation.nunique())
V["main_rows"] = c(len(m)); V["main_lifters"] = c(m.Name.nunique()); V["main_feds"] = c(m.Federation.nunique())
V["main_year0"] = str(int(m.year.min())); V["main_year1"] = str(int(m.year.max())); V["data_end"] = p.Date.max().strftime("%-d %B %Y")
V["main_pct_usa"] = f(100 * (m.MeetCountry == "USA").mean()); V["main_pct_uspa"] = f(100 * (m.Federation == "USPA").mean())
sw = m.drop_duplicates("Name"); V["n_tu"] = c((sw.dir_main == "T->U").sum()); V["n_ut"] = c((sw.dir_main == "U->T").sum())
V["main_pct_openers"] = f(100 * m.openers.mean()) if "openers" in m else ""
V["mixed_feds_us_rows"] = c(((p.MeetCountry == "USA") & p.fed_mixed).sum())
# ---- participacion con controles
ts = pd.read_csv(f"{O}/tested_share_mixed_us.csv")
for lab, key in [("Todas las participaciones", "all"), ("Primera competencia del levantador", "first"), ("Decil superior de fuerza", "top")]:
    for y in [2016, 2026]: V[f"ts_{key}_{y}"] = f(ts[(ts.serie == lab) & (ts.year == y)].pct_con_controles.iloc[0])
# ---- secuencias de tres competencias (24 meses) y transiciones
sq = pd.read_csv(f"{O}/sequence_test.csv").set_index("sec")
for k in ["TT", "UT", "TU", "UU"]: V[f"seq3_{k}"] = f(sq.loc[k, "pct_U_en_tercera"]); V[f"seq3_{k}_n"] = c(sq.loc[k, "con_tercera"])
V["seq3_dif"] = f(sq.loc["TU", "pct_U_en_tercera"] - sq.loc["UT", "pct_U_en_tercera"]); V["seq3_dif_se"] = f(np.sqrt(sq.loc["TU", "ee"] ** 2 + sq.loc["UT", "ee"] ** 2))
tr = pd.read_csv(f"{O}/transitions_24m.csv"); tr = tr[tr.muestra == "muestra principal"].set_index("origen")
for o, k in [("desde T", "T"), ("desde U", "U")]:
    V[f"tr_{k}_T"] = f(tr.loc[o, "pct_T"]); V[f"tr_{k}_U"] = f(tr.loc[o, "pct_U"]); V[f"tr_{k}_none"] = f(tr.loc[o, "pct_ninguna"])
# ---- cuatro competencias
s4 = pd.read_csv(f"{O}/seq_tests.csv"); s4 = s4[s4.prueba == "cuatro competencias"]
for amb, key in [("misma federacion", "same"), ("cualquier federacion", "any")]:
    x = s4[s4.ambito == amb]; u = x[x.historia.str.startswith("empieza sin")].iloc[0]; t = x[x.historia.str.startswith("empieza con")].iloc[0]
    g = x[x.historia.str.startswith("dependencia")].iloc[0]; dl = x[x.historia.str.startswith("deriva")].iloc[0]
    V[f"c4_{key}_u_pct"] = f(u.pct); V[f"c4_{key}_u_n"] = c(u.n); V[f"c4_{key}_t_pct"] = f(t.pct); V[f"c4_{key}_t_n"] = c(t.n); V[f"c4_{key}_n"] = c(g.n)
    V[f"c4_{key}_gamma"] = f(g.log_odds, 2); V[f"c4_{key}_gamma_se"] = f(g.ee_log_odds, 2); V[f"c4_{key}_or"] = f(g.razon_de_odds, 2); V[f"c4_{key}_or1"] = f(g.razon_de_odds, 1)
    V[f"c4_{key}_or_lo"] = f(np.exp(g.log_odds - 1.96 * g.ee_log_odds), 2); V[f"c4_{key}_or_hi"] = f(np.exp(g.log_odds + 1.96 * g.ee_log_odds), 2)
    V[f"c4_{key}_delta"] = f(dl.log_odds, 2)
s3 = pd.read_csv(f"{O}/seq_tests.csv"); s3 = s3[(s3.prueba == "tres competencias") & (s3.ambito == "misma federacion")].set_index("historia")
for k in ["TT", "UT", "TU", "UU"]: V[f"seq3same_{k}"] = f(s3.loc[k, "pct"])
V["seq3same_dif"] = f(s3.loc["TU menos UT", "pct"]); V["seq3same_dif_se"] = f(s3.loc["TU menos UT", "ee"])
# ---- modelo dinamico (escalera) y rachas
dl_ = pd.read_csv(f"{O}/ladders_dynamic.csv")
for t in ["lag_u", "hist_u"]:
    for s in [1, 4]:
        r = dl_[(dl_.term == t) & (dl_.spec == s)].iloc[0]; V[f"dyn_{t}_{s}"] = f(r.estimate); V[f"dyn_{t}_{s}_se"] = f(r.se, 2)
V["dyn_n"] = c(dl_.n.iloc[0]); V["dyn_lifters"] = c(dl_.lifters.iloc[0])
hz = pd.read_csv(f"{O}/spell_hazards.csv")
def hzv(reg, post, sl): return hz[(hz.regimen == reg) & (hz.tipo_racha.str.startswith("posterior") == post) & (hz.sl == sl)].pct_cambia.iloc[0]
for reg, k in [("sin controles", "U"), ("con controles", "T")]:
    for sl in [1, 2, 3, 4, 5]: V[f"hz_{k}_post_{sl}"] = f(hzv(reg, True, sl))
    for sl in [2, 3, 4, 5]: V[f"hz_{k}_init_{sl}"] = f(hzv(reg, False, sl))
sc = pd.read_csv(f"{O}/switch_counts.csv").set_index("competencias")
V["sw3_n"] = c(sc.loc["3 o mas", "levantadores"]); V["sw3_none"] = f(sc.loc["3 o mas", "pct_sin_cambios"]); V["sw3_two_plus"] = f(sc.loc["3 o mas", "pct_dos_cambios"] + sc.loc["3 o mas", "pct_tres_o_mas"])
V["sw5_n"] = c(sc.loc["5 o mas", "levantadores"]); V["sw5_none"] = f(sc.loc["5 o mas", "pct_sin_cambios"])
st = pd.read_csv(f"{O}/second_transitions.csv")
for num in [1, 2]:
    for s_, k in [("entra a sin controles", "U"), ("entra a con controles", "T")]:
        r = st[(st.cambio_numero == num) & (st.sentido == s_)].iloc[0]; V[f"st{num}_{k}_n"] = c(r.indices); V[f"st{num}_{k}_back"] = f(r.pct_vuelve_al_regimen_anterior); V[f"st{num}_{k}_none"] = f(r.pct_sin_torneo_24m)
# ---- modelo con propension individual y simulaciones
sp = pd.read_csv(f"{O}/sim_model_params.csv").set_index("parametro")
for k in ["gamma", "delta", "sigma", "razon_de_odds_gamma", "mu", "kappa", "lambda"]: V[f"re_{k}"] = f(sp.loc[k, "estimacion"], 2); V[f"re_{k}_se"] = f(sp.loc[k, "ee"], 2)
V["re_n"] = c(sp.levantadores.iloc[0]); V["re_dev"] = f(sp.desvio_respecto_del_saturado.iloc[0]); V["re_df"] = str(int(sp.gl.iloc[0]))
sv = pd.read_csv(f"{O}/sim_validation.csv"); V["re_val_mae"] = f(np.average(sv.error_abs, weights=sv.n)); V["re_val_n"] = c(sv.n.sum())
ss = pd.read_csv(f"{O}/sim_scenarios.csv")
for i, k in [(0, "base"), (1, "nogamma"), (2, "gamma2"), (4, "halfsig"), (5, "nosig"), (7, "debut36"), (8, "debut78")]:
    V[f"sim_{k}_never"] = f(ss.pct_mismo_regimen_siempre.iloc[i]); V[f"sim_{k}_u8"] = f(ss.pct_sin_controles_octava.iloc[i]); V[f"sim_{k}_sw"] = f(ss.pct_cambia_entre_competencias.iloc[i])
    V[f"sim_{k}_always_t"] = f(ss.pct_siempre_con_controles.iloc[i]); V[f"sim_{k}_always_u"] = f(ss.pct_siempre_sin_controles.iloc[i])
# ---- debut segun fuerza
fm = pd.read_csv(f"{O}/first_meet_regime_by_strength.csv")
for per, k in [("2016-2018", "p1"), ("2019-2022", "p2"), ("2023-2026", "p3")]:
    x = fm[fm.periodo == per].set_index("q").pct_sin_controles
    V[f"fm_{k}_q1"] = f(x.loc[1]); V[f"fm_{k}_q5"] = f(x.loc[5]); V[f"fm_{k}_q24_lo"] = f(x.loc[[2, 3, 4]].min()); V[f"fm_{k}_q24_hi"] = f(x.loc[[2, 3, 4]].max()); V[f"fm_{k}_q14_lo"] = f(x.loc[[1, 2, 3, 4]].min()); V[f"fm_{k}_q14_hi"] = f(x.loc[[1, 2, 3, 4]].max())
# ---- muestras del primer torneo sin controles y componentes
cn = pd.read_csv(f"{O}/sample_counts.csv").set_index("muestra")
for s_, k in [("d1_tu", "d1"), ("d2_ut", "d2"), ("d3_tt", "d3"), ("d4_uu", "d4")]:
    r = cn.loc[s_]; V[f"{k}_idx"] = c(r.indices); V[f"{k}_elig"] = c(r.con_24m); V[f"{k}_again"] = c(r.reaparecen_24m); V[f"{k}_pct_again"] = f(r.pct_reaparece); V[f"{k}_pct_stay"] = f(r.pct_stay); V[f"{k}_pct_leave"] = f(100 - r.pct_stay)
    V[f"{k}_pct_none"] = f(100 - r.pct_reaparece)
pr = pd.read_parquet(f"{N}/data/pairs.parquet"); rf = pr[pr.is_ref]
V["ref_pairs"] = c(len(rf)); V["ref_lifters"] = c(rf.Name.nunique()); V["pairs_all"] = c(len(pr))
def r2(pred): x = rf[rf[pred].notna()]; return 1 - ((x.dY - x[pred]) ** 2).sum() / ((x.dY - x.dY.mean()) ** 2).sum()
V["r2_T"] = f(r2("T_hat"), 2); V["r2_S"] = f(r2("S_hat"), 2); V["r2_A"] = f(r2("A_hat"), 2); V["ref_pairs_A"] = c(rf.A_hat.notna().sum())
V["sd_dY"] = f(rf.dY.std()); V["sd_res"] = f(rf.res.std()); V["sd_antic"] = f(rf.antic.std()); V["sd_unexp"] = f(rf.unexp.std()); V["corr_au"] = f(rf[["antic", "unexp"]].corr().iloc[0, 1], 3)
V["sd_antic_per10_pp"] = ""   # se completa en el armado con el coeficiente
d1 = pr[(pr.dir_main == "T->U") & (pr.et_main == 0) & (pr.pair == "TU")]
V["d1_mean_res"] = f(d1.res.mean(), 2); V["d1_mean_antic"] = f(d1.antic.mean(), 2); V["d1_mean_unexp"] = f(d1.unexp.mean(), 2); V["d1_with_openers"] = c(d1.A_hat.notna().sum()); V["d1_pct_openers"] = f(100 * d1.A_hat.notna().mean())
V["d1_sd_antic"] = f(d1.antic.std()); V["d1_sd_unexp"] = f(d1.unexp.std())
V["d1_prev1"] = c((d1.n_t_before == 1).sum()); V["d1_prev1_pct"] = f(100 * (d1.n_t_before == 1).mean()); V["d1_prev2p"] = c((d1.n_t_before >= 2).sum())
q = pd.read_csv(f"{O}/quintiles_24m.csv"); qa = q[(q.cambio == "T->U") & (q.componente == "antic10")].set_index("quintil"); qu = q[(q.cambio == "T->U") & (q.componente == "unexp10")].set_index("quintil")
V["q_antic_5"] = f(qa.loc[5, "pct_permanece"]); V["q_antic_lo"] = f(qa.loc[[1, 2, 3, 4], "pct_permanece"].min()); V["q_antic_hi"] = f(qa.loc[[1, 2, 3, 4], "pct_permanece"].max()); V["q_antic_5_kg"] = f(qa.loc[5, "media_kg"])
for i in range(1, 6): V[f"q_unexp_{i}"] = f(qu.loc[i, "pct_permanece"])
dm = pd.read_csv(f"{O}/fig_dest_means.csv").set_index(["destino", "componente"])
for dst, k in [("sigue sin controles", "stay"), ("vuelve a controles", "ret"), ("sin torneo", "none")]:
    V[f"dm_{k}_antic"] = f(dm.loc[(dst, "anticipado"), "media_kg"]); V[f"dm_{k}_antic_se"] = f(dm.loc[(dst, "anticipado"), "ee"]); V[f"dm_{k}_unexp"] = f(dm.loc[(dst, "inesperado"), "media_kg"]); V[f"dm_{k}_n"] = c(dm.loc[(dst, "anticipado"), "n"])
w = pd.read_csv(f"{O}/who_leaves_who_stays.csv"); w = w[w.indice == "primer torneo sin controles"].set_index("dest")
for dst, k in [("sigue sin controles", "stay"), ("vuelve a controles", "ret"), ("sin competencia", "none")]: V[f"who_{k}_n"] = c(w.loc[dst, "n"]); V[f"who_{k}_real"] = f(w.loc[dst, "realizado"])
# ---- descomposicion agregada
dc = pd.read_csv(f"{O}/decomp_tested_share.csv")
for amb, k in [("federaciones mixtas de EE. UU.", "us"), ("USPA", "uspa"), ("federaciones mixtas de EE. UU. sin USPA", "nouspa")]:
    x = dc[(dc.ambito == amb) & (dc.anio >= 2017)]
    for col, kk in [("cambio", "total"), ("cambios_de_quienes_siguen", "within"), ("repeso_de_quienes_siguen", "rew"), ("debutantes", "new"), ("otros_ingresos", "arr"), ("salidas", "exit")]: V[f"dc_{k}_{kk}"] = f(x[col].sum())
x = dc[dc.ambito == "federaciones mixtas de EE. UU."].set_index("anio")
for y in [2018, 2022, 2026]: V[f"dc_new_share_{y}"] = f(x.loc[y, "pct_con_controles_debutantes"]); V[f"dc_cont_share_{y}"] = f(x.loc[y, "pct_con_controles_quienes_siguen"]); V[f"dc_new_entries_{y}"] = f(x.loc[y, "pct_entradas_debutantes"])
cv = pd.read_csv(f"{O}/coverage_by_strength.csv").set_index("per")
for per, k in [("2014-17", "a"), ("2022-26", "b")]:
    r = cv.loc[per].astype(float); V[f"cov_{k}_top"] = f(r.iloc[9]); V[f"cov_{k}_rest_lo"] = f(r.iloc[:9].min()); V[f"cov_{k}_rest_hi"] = f(r.iloc[:9].max())
# ---- prediccion
pm = pd.read_csv(f"{O}/prediction_metrics.csv"); pb = pd.read_csv(f"{O}/prediction_boot.csv")
S = pm[pm.esquema.str.startswith("temporal estricto")]; B = pb[pb.esquema.str.startswith("temporal estricto")].set_index(["objetivo", "cantidad"])
for tg in ["y_u", "y_none", "y_ret"]:
    x = S[S.objetivo == tg].set_index("modelo")
    V[f"pr_{tg}_ntrain"] = c(x.n_entrenamiento.iloc[0]); V[f"pr_{tg}_ntest"] = c(x.n_prueba.iloc[0])
    for mo in ["M1", "M2", "M3", "M4", "M5"]:
        V[f"pr_{tg}_{mo}_auc"] = f(x.loc[mo, "auc"], 3); V[f"pr_{tg}_{mo}_brier"] = f(x.loc[mo, "brier"], 3)
        if (tg, f"auc_{mo}") in B.index: V[f"pr_{tg}_{mo}_lo"] = f(B.loc[(tg, f"auc_{mo}"), "p2_5"], 3); V[f"pr_{tg}_{mo}_hi"] = f(B.loc[(tg, f"auc_{mo}"), "p97_5"], 3)
    V[f"pr_{tg}_M0_brier"] = f(x.loc["M0", "brier"], 3)
    for qn, kk in [("auc_M3_menos_M2", "d32"), ("auc_M5_menos_M2", "d52")]: V[f"pr_{tg}_{kk}_lo"] = f(B.loc[(tg, qn), "p2_5"], 3); V[f"pr_{tg}_{kk}_hi"] = f(B.loc[(tg, qn), "p97_5"], 3)
    V[f"pr_{tg}_imp3"] = f(x.loc["M3", "cambio_abs_medio_pp"]); V[f"pr_{tg}_imp5"] = f(x.loc["M5", "cambio_abs_medio_pp"]); V[f"pr_{tg}_ap"] = f(x.loc["M5", "alfa_pos"], 1) if x.loc["M5", "alfa_pos"] % 1 else f(x.loc["M5", "alfa_pos"], 1); V[f"pr_{tg}_an"] = f(x.loc["M5", "alfa_neg"], 1)
    V[f"pr_{tg}_cal2"] = f(x.loc["M2", "cal_pendiente"], 2)
Lf = pm[~pm.esquema.str.startswith("temporal") & (pm.objetivo == "y_u")]; lf = Lf[Lf.esquema.str.startswith("sin la")]
V["lofo_n"] = str(lf.esquema.nunique()); V["lofo_M2_lo"] = f(lf[lf.modelo == "M2"].auc.min(), 2); V["lofo_M2_hi"] = f(lf[lf.modelo == "M2"].auc.max(), 2)
dd = lf[lf.modelo == "M3"].set_index("esquema").auc - lf[lf.modelo == "M2"].set_index("esquema").auc; V["lofo_d32_lo"] = f(dd.min(), 3); V["lofo_d32_hi"] = f(dd.max(), 3)
cc = Lf[~Lf.esquema.str.startswith("sin la")].set_index("modelo"); V["ctry_M2"] = f(cc.loc["M2", "auc"], 3); V["ctry_M3"] = f(cc.loc["M3", "auc"], 3); V["ctry_ntest"] = c(cc.n_prueba.iloc[0])
ag = pd.read_csv(f"{O}/prediction_aggregate.csv").set_index("anio")
for y in [2021, 2024]: V[f"ag_obs_{y}"] = f(ag.loc[y, "observada"]); V[f"ag_pred_{y}"] = f(ag.loc[y, "predicha_M2"])
V["ag_gap_lo"] = f((ag.predicha_M2 - ag.observada).min()); V["ag_gap_hi"] = f((ag.predicha_M2 - ag.observada).max())
g = pd.read_csv(f"{O}/prediction_rl_grid.csv"); g = g[g.esquema.str.startswith("temporal estricto") & (g.objetivo == "y_u")]
V["rl_dll"] = f(g.loglik_entrenamiento.max() - g[(g.alfa_pos == 0) & (g.alfa_neg == 0)].loglik_entrenamiento.iloc[0]); V["rl_lr"] = f(2 * (g.loglik_entrenamiento.max() - g[(g.alfa_pos == 0) & (g.alfa_neg == 0)].loglik_entrenamiento.iloc[0]))
# ---- efecto sobre el rendimiento (contexto), chequeos y auditoria
dd_ = pd.read_csv(f"{O}/dcdh_rps.csv"); V["_dcdh_cols"] = ",".join(dd_.columns)
pt = pd.read_csv(f"{O}/passthrough_ladders.csv"); x = pt[(pt.resultado == "g_bd") & (pt.spec == 4)].set_index("muestra")
V["pt_ref"] = f(x.loc["pares de referencia", "traspaso"], 3); V["pt_ref_se"] = f(x.loc["pares de referencia", "se"], 3); V["pt_ref_n"] = c(x.loc["pares de referencia", "n"])
V["pt_d1"] = f(x.loc["primer torneo sin controles", "traspaso"], 3); V["pt_d1_se"] = f(x.loc["primer torneo sin controles", "se"], 3); V["pt_d1_n"] = c(x.loc["primer torneo sin controles", "n"])
ec = pd.read_csv(f"{O}/effective_clusters.csv"); V["neff_l1"] = f(ec.grupos_efectivos.iloc[0], 1); V["neff_l1_share"] = f(ec.participacion_mayor.iloc[0]); V["neff_l1_feds"] = str(int(ec.federaciones.iloc[0]))
ck = pd.read_csv(f"{O}/checks_col4.csv").set_index(["modelo", "termino"])
for mod, k in [("C3_sin_RPS_realizado_neto", "norps"), ("L1r", "l1r"), ("C6_agrupado_por_torneo", "meet")]:
    for t in ck.xs(mod, level=0).index: V[f"ck_{k}_{t}"] = f(ck.loc[(mod, t), "estimacion"], 2); V[f"ck_{k}_{t}_se"] = f(ck.loc[(mod, t), "ee_analitico"], 2); V[f"ck_{k}_n"] = c(ck.loc[(mod, t), "n"])
os.makedirs(f"{N}/paper", exist_ok=True); json.dump(V, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
print(len(V), "valores |", V["_dcdh_cols"])
print({k: V[k] for k in ["main_rows", "main_lifters", "main_feds", "main_pct_usa", "main_pct_uspa", "n_tu", "n_ut", "main_pct_openers", "data_end", "r2_T", "r2_S", "r2_A", "sd_antic", "sd_unexp", "d1_prev1_pct", "rl_dll", "seq3_dif", "seq3_dif_se"]})
V2 = json.load(open(f"{N}/paper/values.json"))
for mu, k in [("muestra principal", "main"), ("sin RPS", "norps")]:
    for blk, kk in [("Effect_1", "e1"), ("Effect_2", "e2"), ("Average_Total_Effect", "avg")]:
        r = dd_[(dd_.muestra == mu) & (dd_.Block == blk)].iloc[0]; V2[f"dcdh_{k}_{kk}"] = f(r.Estimate, 2); V2[f"dcdh_{k}_{kk}_se"] = f(r.SE, 2)
    V2[f"dcdh_{k}_sw"] = c(dd_[(dd_.muestra == mu) & (dd_.Block == "Effect_1")].Switchers.iloc[0])
json.dump(V2, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
bsum = pd.read_csv(f"{O}/boot_summary.csv").set_index(["modelo", "termino"])
V2["mag_sd_stay"] = f(bsum.loc[("C5_sigue_sin_controles_todos", "antic10"), "estimacion"] * d1.antic.std() / 10); V2["mag_sd_ret"] = f(abs(bsum.loc[("L1", "antic10"), "estimacion"]) * d1.antic.std() / 10)
V2["l6_lo"] = f(bsum.xs("L6", level=0).loc[["antic10_pos", "antic10_neg", "unexp10_pos", "unexp10_neg"], "estimacion"].abs().min(), 1); V2["l6_hi"] = f(bsum.xs("L6", level=0).loc[["antic10_pos", "antic10_neg", "unexp10_pos", "unexp10_neg"], "estimacion"].abs().max(), 1)
lad = pd.read_csv(f"{O}/ladders.csv")
for pre, k in [("L4 entrada", "l4"), ("L4n entrada", "l4n")]:
    r = lad[lad.ladder.str.startswith(pre) & (lad.spec == 4)].iloc[0]; V2[f"{k}_est"] = f(r.estimate, 2); V2[f"{k}_se"] = f(r.se, 2); V2[f"{k}_n"] = c(r.n); V2[f"{k}_mean"] = f(r.mean_y)
V2["n_checks_boot"] = str(int(bsum.replicas.iloc[0]))
json.dump(V2, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
print("valores:", len(V2), {k: V2[k] for k in ["mag_sd_stay", "mag_sd_ret", "l6_lo", "l6_hi", "l4_est", "l4_se", "l4_n", "dcdh_main_e1", "dcdh_norps_e1"]})
V2["d1_prev_total"] = f(d1.prev_TotalKg.mean()); V2["dcdh_pct"] = f(100 * float(dd_[(dd_.muestra == "muestra principal") & (dd_.Block == "Effect_1")].Estimate.iloc[0]) / d1.prev_TotalKg.mean())
json.dump(V2, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
av_ = pd.read_csv(f"{O}/audit_valid_totals.csv").set_index("index"); ac_ = pd.read_csv(f"{O}/audit_counts.csv").set_index("concepto").valor
V2["audit_valid_U"] = f(av_.loc["sin controles", "pct_total_valido"]); V2["audit_valid_T"] = f(av_.loc["con controles", "pct_total_valido"])
V2["audit_op_uspa"] = f(ac_["pct intentos USPA"]); V2["audit_op_rest"] = f(ac_["pct intentos resto"])
V2["audit_prev1"] = c(ac_["T->U con 1 competencia previa"]); V2["audit_prev2"] = c(ac_["T->U con 2"]); V2["audit_prev3"] = c(ac_["T->U con 3 o mas"])
if os.path.exists(f"{O}/power_experiment.csv"):
    pw = pd.read_csv(f"{O}/power_experiment.csv"); r = pw[(pw.diferencia_pp == 10) & (pw.potencia == 0.8)].iloc[0]
    V2["pw_arm_10_80"] = c(r.por_brazo); V2["pw_tot2_10_80"] = c(2 * r.por_brazo); V2["pw_cell_10_80"] = c(r.por_celda_interaccion); V2["pw_tot4_10_80"] = c(4 * r.por_celda_interaccion)
json.dump(V2, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
for k_ in ["hz_U_post_1", "hz_T_post_1", "ts_all_2016", "ts_all_2026"]: V2[k_ + "_r"] = str(int(round(float(V2[k_]))))
json.dump(V2, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
# ---------- composicion de la muestra principal por sexo y edad
V3 = json.load(open(f"{N}/paper/values.json")); pp_ = pd.read_parquet(f"{N}/data/base_panel.parquet", columns=["Name", "Date", "Sex", "Age", "in_main"]); mm_ = pp_[pp_.in_main]
fl_ = mm_.sort_values(["Name", "Date"]).drop_duplicates("Name")
V3["main_pct_female"] = f(100 * (fl_.Sex == "F").mean()); V3["main_n_mx"] = c((fl_.Sex == "Mx").sum())
V3["main_age_median"] = f(mm_.Age.median(), 0); V3["main_age_q1"] = f(mm_.Age.quantile(0.25), 0); V3["main_age_q3"] = f(mm_.Age.quantile(0.75), 0)
V3["main_pct_age_missing"] = f(100 * mm_.Age.isna().mean()); V3["main_pct_under18"] = f(100 * (mm_.Age < 18).sum() / mm_.Age.notna().sum())
json.dump(V3, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
print({k_: V3[k_] for k_ in V3 if k_.startswith(("main_pct_female", "main_n_mx", "main_age", "main_pct_age", "main_pct_under"))})

# ---------- valores adicionales: brechas de cobertura, serie sin la federacion mas grande,
# auditoria del conjunto de eleccion y precision de la prueba de cuatro competencias en simulaciones (26 y 25)
V4 = json.load(open(f"{N}/paper/values.json"))
V4["ts_gap_2016"] = f(float(V4["ts_all_2016"]) - float(V4["ts_top_2016"])); V4["ts_gap_2026"] = f(float(V4["ts_all_2026"]) - float(V4["ts_top_2026"]))
nu_ = pd.read_csv(f"{O}/tested_share_no_uspa.csv").set_index("year").pct_con_controles
V4["nouspa_2016"] = f(nu_.loc[2016]); V4["nouspa_2026"] = f(nu_.loc[2026]); V4["nouspa_min_1419"] = f(nu_.loc[2014:2019].min()); V4["nouspa_max_1419"] = f(nu_.loc[2014:2019].max())
au_ = pd.read_csv(f"{O}/choice_set_audit.csv").valor.tolist()
V4["cs_pct_both"] = f(au_[0]); V4["cs_pct_one"] = f(100 - au_[0]); V4["cs_first_untested_forced"] = c(au_[2]); V4["uspa_first_tested"] = str(int(au_[5]))
mc_ = pd.read_csv(f"{O}/seqtest_montecarlo.csv").set_index("escenario")
V4["mc_bias"] = f(abs(mc_.loc["modelo ajustado", "sesgo"]), 3); V4["mc_bias2"] = f(abs(mc_.loc["modelo ajustado con el doble de deriva", "sesgo"]), 3); V4["mc_n"] = f"{int(mc_.simulados.iloc[0]) // 1_000_000} million"
json.dump(V4, open(f"{N}/paper/values.json", "w"), ensure_ascii=False, indent=1)
print({k_: V4[k_] for k_ in ["ts_gap_2016", "ts_gap_2026", "nouspa_2016", "nouspa_2026", "nouspa_min_1419", "nouspa_max_1419", "cs_pct_both", "cs_pct_one", "cs_first_untested_forced", "uspa_first_tested", "mc_bias", "mc_bias2", "mc_n"]})
