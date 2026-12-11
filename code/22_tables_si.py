# 22_tables_si.py - tablas de la informacion suplementaria en LaTeX
# Entradas: output/ladders.csv, ladders_B.csv, ladders_dynamic.csv, passthrough_ladders.csv, boot_summary.csv, checks_col4.csv,
#   seq_tests.csv, sequence_test.csv, spell_hazards.csv, switch_counts.csv, second_transitions.csv, prediction_metrics.csv,
#   sim_model_params.csv, sim_model_fit.csv, sim_scenarios.csv, decomp_tested_share.csv, sample_counts.csv, audit_*.csv, dcdh_rps.csv
# Salida: paper/tables/si_tables.tex (doce tablas). Formato de las escaleras: coeficiente con estrellas, error estandar
# analitico entre parentesis en las cuatro columnas y error estandar del bootstrap entre corchetes en la columna 4; filas
# Si/No solo para efectos fijos; los controles se describen en las notas.
import pandas as pd, numpy as np, os, json, re, glob
from scipy.stats import chi2
N = os.environ["PIC_ROOT"]; O = f"{N}/output"; os.makedirs(f"{N}/paper/tables", exist_ok=True)
SI = json.load(open(f"{N}/paper/si_numbers.json")); ST, SN = SI["st"], SI["sn"]   # numeros de tablas y notas suplementarias (orden de primera cita)
def st(p): return "$^{***}$" if p < 0.01 else "$^{**}$" if p < 0.05 else "$^{*}$" if p < 0.10 else ""
def fm(x, d=2): return f"{x:.{d}f}".replace("-", "$-$")
def ci(x): return f"{int(round(x)):,}"
def mc(n, text, w="13.6cm"):
    """Titulo de panel que ocupa n columnas y corta la linea dentro del ancho w (un multicolumn de tipo l ensancha la tabla); el asterisco evita el corte de pagina despues del titulo."""
    return f"\\multicolumn{{{n}}}{{@{{}}>{{\\raggedright\\arraybackslash}}p{{{w}}}@{{}}}}{{{text}}} \\\\*"
lad = pd.concat([pd.read_csv(f"{O}/ladders.csv"), pd.read_csv(f"{O}/ladders_B.csv"), pd.read_csv(f"{O}/ladders_dynamic.csv")], ignore_index=True)
lad["id"] = lad.ladder.str.split(" ").str[0].str.rstrip(":")
bs = pd.read_csv(f"{O}/boot_summary.csv").set_index(["modelo", "termino"])
BOOT = {"U1": "C5_sigue_sin_controles_todos", "U2": "C5_vuelve_a_controles_todos", "U1s": "C5_sigue_sin_controles_todos_s", "U2s": "C5_vuelve_a_controles_todos_s", "L5s": "L5_s"}
TERM = {"antic10": "Anticipated (per 10 kg)", "unexp10": "Unexpected (per 10 kg)", "antic_s10": "Anticipated, squat opener (per 10 kg)", "unexp_s10": "Remainder, squat opener (per 10 kg)",
        "res10": "Realized net of trajectory (per 10 kg)", "antic10_pos": "Anticipated, positive part", "antic10_neg": "Anticipated, negative part", "unexp10_pos": "Unexpected, positive part",
        "unexp10_neg": "Unexpected, negative part", "antic_s10_pos": "Anticipated (squat), positive part", "antic_s10_neg": "Anticipated (squat), negative part",
        "unexp_s10_pos": "Remainder (squat), positive part", "unexp_s10_neg": "Remainder (squat), negative part", "dots50": "Strength score (per 50 points)",
        "lag_u": "Previous meet untested", "hist_u": "Share of earlier meets untested"}
HEAD = "\\toprule\n & (1) & (2) & (3) & (4) \\\\\n\\midrule\n"
def panel(lid, title):
    x = lad[lad.id == lid]; out = [mc(5, f"\\textbf{{{title}}} ($N$ = {ci(x.n.iloc[0])}; mean of outcome {x.mean_y.iloc[0]:.1f}\\%)")]
    bid = BOOT.get(lid, lid)
    for t in x.term.drop_duplicates():
        r = x[x.term == t].sort_values("spec")
        hb = (bid, t) in bs.index   # columna 4: estrellas con el error estandar del bootstrap, como en el texto principal
        out.append(TERM[t] + " & " + " & ".join(fm(a.estimate) + (st(bs.loc[(bid, t), "p_normal"]) if (hb and a.spec == 4) else st(a.p)) for a in r.itertuples()) + " \\\\*")
        hasb = (bid, t) in bs.index; out.append(" & " + " & ".join(f"({fm(a.se)})" for a in r.itertuples()) + (" \\\\*" if hasb else " \\\\"))
        if hasb: out.append(f" & & & & [{fm(bs.loc[(bid, t), 'ee_bootstrap'])}] \\\\")
    if lid in ("L2", "L2s", "L6"):
        for t, labt in [("dif_antic_pos_menos_neg", "Anticipated, positive minus negative slope (column 4)"), ("dif_unexp_pos_menos_neg", "Unexpected, positive minus negative slope (column 4)")]:
            r = bs.loc[(lid, t)]; out.append(f"{labt} & & & & {fm(r.estimacion)}{st(r.p_normal)} \\\\*"); out.append(f" & & & & [{fm(r.ee_bootstrap)}] \\\\")
    return "\n".join(out) + "\n\\addlinespace\n"
FE = "\\midrule\nFederation fixed effects & No & No & Yes & Yes \\\\\nYear fixed effects & No & No & No & Yes \\\\\n"
CTRL = "Columns 2 to 4 control for sex, age group, the previous total, the number of the meet in the lifter's career, the years since the previous meet and the change in log body weight."
INF = "Analytical standard errors in parentheses (robust to heteroskedasticity with one meet per lifter, clustered by lifter otherwise); standard errors from the two-step bootstrap by lifter (999 replications) in square brackets for column 4. Stars use the analytical standard errors in columns 1 to 3 and the bootstrap standard errors in column 4 and for differences of slopes. * $P<0.10$, ** $P<0.05$, *** $P<0.01$, two-sided. The same observations enter the four columns."
def ladder_table(caption, label, panels, notes):
    body = "".join(panel(l, t) for l, t in panels)
    return ("{\\footnotesize\n\\begin{longtable}{@{}p{7.2cm}cccc@{}}\n\\caption{" + caption + "}\\label{" + label + "}\\\\\n" + HEAD + "\\endfirsthead\n" + HEAD + "\\endhead\n\\bottomrule\n\\endfoot\n" + body + FE
            + "\\end{longtable}\n}\n\\vspace{-0.6em}{\\footnotesize\\noindent Notes: " + notes + " " + CTRL + " " + INF + "\\par}\n\\clearpage\n")
def simple(caption, label, header, rows, notes, align=None, size="\\footnotesize", long=False):
    """Tabla simple. long=True la arma como longtable (puede cortar entre paginas); si no, el tabular va dentro de adjustbox, que solo lo achica si excede el ancho del texto."""
    align = align or ("@{}l" + "c" * (len(header) - 1) + "@{}")
    body = "\n".join(r if (r.startswith("\\") or r.rstrip().endswith("\\\\")) else r + " \\\\" for r in rows)
    head = "\\toprule\n" + ((" & ".join(header) + " \\\\\n\\midrule\n") if any(header) else "")
    if long:
        return ("{" + size + "\n\\begin{longtable}{" + align + "}\n\\caption{" + caption + "}\\label{" + label + "}\\\\\n" + head + "\\endfirsthead\n" + head + "\\endhead\n\\bottomrule\n\\endfoot\n" + body
                + "\n\\end{longtable}\n}\n\\vspace{-0.6em}{" + size + "\\noindent Notes: " + notes + "\\par}\n\\clearpage\n")
    return ("\\begin{table}[!ht]\n\\caption{" + caption + "}\\label{" + label + "}\n" + size + "\n\\begin{adjustbox}{max width=\\textwidth}\n\\begin{tabular}{" + align + "}\n" + head + body
            + "\n\\bottomrule\n\\end{tabular}\n\\end{adjustbox}\n\n\\vspace{0.4em}\\noindent Notes: " + notes + "\n\\end{table}\n\\clearpage\n")
T = []
# ---- 1 to 3: ladders
T.append(ladder_table("\\textbf{After the first untested meet: returning to the tested regime.} Linear probability models, percentage points.", "st:1",
    [("L1", "A. Three openers"), ("L1s", "B. Squat opener only"), ("L1r", "C. Realized change net of trajectory"), ("L2", "D. Separate slopes below and above zero, three openers"), ("L2s", "E. Separate slopes below and above zero, squat opener only"),
     ("U1", "F. Stays untested, over all eligible first untested meets"), ("U2", "G. Returns to tested, over all eligible first untested meets"),
     ("U1s", "H. As F, squat opener only"), ("U2s", "I. As G, squat opener only"), ("L5", "J. No meet within 24 months, over all eligible first untested meets"), ("L5s", "K. As J, squat opener only")],
    "Panels A to E use first untested meets of lifters who had competed only tested and who compete again within 24 months; the outcome equals 100 when the next meet is tested. Panels F to K use all such meets with 24 months of follow-up and recorded openers; panel J repeats panel A of Supplementary Table " + str(ST["nomeet"]) + "."))
T.append(ladder_table("\\textbf{Performance and the regime of the next meet, by position of the lifter.} Linear probability models, percentage points.", "st:2",
    [("L3b", "A. Untested meets preceded by an untested meet: next meet is tested"), ("L3b_s", "B. As A, squat opener only"), ("L3c", "C. First tested meet after untested competition: next meet is untested"), ("L3c_s", "D. As C, squat opener only"),
     ("L3a", "E. Tested meets of lifters never untested: next meet is untested"), ("L3a_s", "F. As E, squat opener only")],
    "Index meets with 24 months of follow-up whose lifter competes again within that horizon."))
T.append(ladder_table("\\textbf{No meet within 24 months, and relative strength.} Linear probability models, percentage points.", "st:3",
    [("L5", "A. First untested meet: no meet within 24 months"), ("L5c", "B. First tested meet after untested competition: no meet"), ("L5a", "C. Tested meets of lifters never untested: no meet"), ("L5b", "D. Untested meets preceded by an untested meet: no meet"),
     ("L6", "E. The four kinds of meet pooled, separate slopes: no meet"), ("L4", "F. Tested meets of lifters never untested: next meet is untested, by relative strength"), ("L4n", "G. As F: no meet within 24 months")],
    "All index meets with 24 months of follow-up. Panel E adds indicators for the kind of index meet to the controls. Panels F and G use the Dots score at the index meet, start at the lifter's second meet and control for sex, age group and the number of the meet; they have no bootstrap standard errors because the regressor is not estimated."))
# ---- 4: checks
ck = pd.read_csv(f"{O}/checks_col4.csv").set_index(["modelo", "termino"])
def cb(mod, t): r = bs.loc[(mod, t)]; return f"{fm(r.estimacion)}{st(r.p_normal)} ({fm(r.ee_bootstrap)})"
def ca(mod, t): r = ck.loc[(mod, t)]; return f"{fm(r.estimacion)}{st(r.p_analitico)} ({fm(r.ee_analitico)})"
def nb(mod): return ci(bs.xs(mod, level=0).n.iloc[0])
rows = [f"{lab} & {nb(m)} & {cb(m, 'antic10')} & {cb(m, 'unexp10')}" for lab, m in [
    ("Main specification (Table 1, column 1)", "L1"), ("Lifters with two or more tested meets before the switch", "C2_dos_o_mas_previos"), ("Lifters with one tested meet before the switch", "C2_un_previo"),
    ("Largest federation only", "C3_USPA"), ("All other federations", "C3_resto"), ("Federation-by-year fixed effects", "C4_fed_x_anio"),
    ("Outcome: stays untested, all eligible meets", "C5_sigue_sin_controles_todos"), ("Outcome: returns to tested, all eligible meets", "C5_vuelve_a_controles_todos"), ("Outcome: no meet within 24 months, all eligible meets", "L5"),
    ("Horizon of 12 months", "C5_12_meses"), ("Horizon of 36 months", "C5_36_meses")]]
rows += ["\\addlinespace", f"Main specification, analytical robust s.e. & {ci(ck.loc[('L1', 'antic10'), 'n'])} & {ca('L1', 'antic10')} & {ca('L1', 'unexp10')}",
         f"Main specification, s.e. clustered by meet & {ci(ck.loc[('C6_agrupado_por_torneo', 'antic10'), 'n'])} & {ca('C6_agrupado_por_torneo', 'antic10')} & {ca('C6_agrupado_por_torneo', 'unexp10')}",
         f"Realized change net of trajectory, all federations & {ci(ck.loc[('L1r', 'res10'), 'n'])} & \\multicolumn{{2}}{{c}}{{{ca('L1r', 'res10')}}}",
         f"Realized change net of trajectory, without the second-largest federation & {ci(ck.loc[('C3_sin_RPS_realizado_neto', 'res10'), 'n'])} & \\multicolumn{{2}}{{c}}{{{ca('C3_sin_RPS_realizado_neto', 'res10')}}}"]
T.append(simple("\\textbf{Checks on the main specification.} Coefficients per 10 kg, percentage points; column 4 of the build-up (controls, federation and year fixed effects).", "st:4",
    ["Check", "$N$", "Anticipated", "Unexpected"], rows,
    "The outcome is returning to the tested regime after a first untested meet among lifters who compete again within 24 months, unless stated. Standard errors in parentheses come from the two-step bootstrap by lifter in the upper block and are analytical in the lower block. The second-largest federation does not record the three openers and is therefore absent from the main specification; its exclusion is assessed with the realized change net of trajectory. The reading of each check was fixed in advance (Supplementary Note " + str(SN["rules"]) + "). * $P<0.10$, ** $P<0.05$, *** $P<0.01$.", align="@{}p{8.2cm}ccc@{}"))
# ---- 5: pass-through
pt = pd.read_csv(f"{O}/passthrough_ladders.csv"); rows = []
for mu, lab in [("pares de referencia", "Reference pairs"), ("primer torneo sin controles", "First untested meets")]:
    for y, yl in [("g_bd", "bench press plus deadlift openers"), ("g_b", "bench press opener"), ("g_d", "deadlift opener")]:
        x = pt[(pt.muestra == mu) & (pt.resultado == y)].sort_values("spec")
        rows.append(f"{lab}, {yl} & {ci(x.n.iloc[0])} & " + " & ".join(fm(a.traspaso, 3) + st(a.p) for a in x.itertuples())); rows.append(" & & " + " & ".join(f"({fm(a.se, 3)})" for a in x.itertuples()))
rows += ["\\midrule", "Federation fixed effects & & No & No & Yes & Yes", "Year fixed effects & & No & No & No & Yes"]
T.append(simple("\\textbf{Response of later openers to the unexpected part of the squat result on the same day.} Kilograms per kilogram.", "st:5", ["", "$N$", "(1)", "(2)", "(3)", "(4)"], rows,
    "The outcome is the opener measured against the lifter's best lift at the previous meet. The squat surprise is the change in the best squat minus its prediction from the trajectory and the squat opener, fitted on reference pairs with fivefold cross-fitting by lifter. Columns 2 to 4 control for the squat opener relative to the previous best squat (linear and squared) and for the controls of the main models. Standard errors clustered by lifter for reference pairs and robust for first untested meets. The rule fixed in advance treats a response above 0.10 among reference pairs as material. * $P<0.10$, ** $P<0.05$, *** $P<0.01$.", align="@{}p{7.2cm}ccccc@{}"))
# ---- 6: sequence tests and dynamic ladder
s3 = pd.read_csv(f"{O}/sequence_test.csv").set_index("sec"); sq = pd.read_csv(f"{O}/seq_tests.csv")
rows = [mc(4, "\\textbf{A. Third meet untested (\\%), by the regimes of the first two meets}", "14cm"), "Scope & First two meets & Lifters & Share (s.e.) \\\\"]
for k, lab in [("TT", "tested, tested"), ("UT", "untested, tested"), ("TU", "tested, untested"), ("UU", "untested, untested")]:
    rows.append(f"Any federation, within 24 months & {lab} & {ci(s3.loc[k, 'con_tercera'])} & {s3.loc[k, 'pct_U_en_tercera']:.1f} ({s3.loc[k, 'ee']:.1f})")
for amb, al in [("misma federacion", "Same federation"), ("cualquier federacion", "Any federation, no horizon")]:
    x = sq[(sq.ambito == amb) & (sq.prueba == "tres competencias")].set_index("historia")
    for k, lab in [("TT", "tested, tested"), ("UT", "untested, tested"), ("TU", "tested, untested"), ("UU", "untested, untested")]: rows.append(f"{al} & {lab} & {ci(x.loc[k, 'n'])} & {x.loc[k, 'pct']:.1f} ({x.loc[k, 'ee']:.1f})")
rows += ["\\addlinespace", mc(4, "\\textbf{B. Four-meet test: share of sequences in the persistent order (\\%) and implied dependence on the last regime}", "14cm"), "Scope & Quantity & Lifters & Estimate (s.e.) \\\\"]
for amb, al in [("misma federacion", "Same federation"), ("cualquier federacion", "Any federation")]:
    x = sq[(sq.ambito == amb) & (sq.prueba == "cuatro competencias")]
    u = x[x.historia.str.startswith("empieza sin")].iloc[0]; t = x[x.historia.str.startswith("empieza con")].iloc[0]; g = x[x.historia.str.startswith("dependencia")].iloc[0]; dl = x[x.historia.str.startswith("deriva")].iloc[0]
    rows += [f"{al} & Begins untested, ends tested & {ci(u.n)} & {u.pct:.1f} ({u.ee:.1f})", f"{al} & Begins tested, ends untested & {ci(t.n)} & {t.pct:.1f} ({t.ee:.1f})",
             f"{al} & Log-odds $\\gamma$ & {ci(g.n)} & {fm(g.log_odds, 3)} ({fm(g.ee_log_odds, 3)})", f"{al} & Odds ratio $e^{{\\gamma}}$ & {ci(g.n)} & {g.razon_de_odds:.2f}", f"{al} & Common drift $\\delta_3 - \\delta_2$ & {ci(dl.n)} & {fm(dl.log_odds, 3)} ({fm(dl.ee_log_odds, 3)})"]
mcx = pd.read_csv(f"{O}/seqtest_montecarlo.csv")
SCN = {"modelo ajustado": "Fitted model (linear drift)", "modelo ajustado sin deriva": "Fitted model without drift", "modelo ajustado sin dependencia del ultimo regimen": "Fitted model without dependence on the last regime", "modelo ajustado con el doble de deriva": "Fitted model with twice the drift"}
rows += ["\\addlinespace", mc(4, "\\textbf{C. The test applied to sequences simulated from the fitted dynamic logit model}", "14cm"), "Scenario & & True $\\gamma$ & Test estimate (difference) \\\\"]
for a in mcx.itertuples(): rows.append(f"{SCN[a.escenario]} & & {a.gamma_verdadero:.3f} & {a.gamma_de_la_prueba:.3f} ({fm(a.sesgo, 4)})")
T.append(simple("\\textbf{Sequence tests of persistence.}", "st:6", ["", "", "", ""], rows, "Panel A reports the share of third meets that were untested. Panel B uses lifters with one change of regime between the second and third meets and different regimes at the first and fourth; the persistent order places each middle meet next to the like regime. Panel C applies the test of panel B (same federation) to the first four meets of " + f"{int(mcx.simulados.iloc[0]):,}" + " lifters simulated from the dynamic logit model of Supplementary Table " + str(ST["dyn"]) + ", whose drift differs between the third and fourth meets, so that the condition under which the test is exact does not hold.", align="@{}p{5.3cm}p{4.9cm}cc@{}"))
# ---- 7: spells
hz = pd.read_csv(f"{O}/spell_hazards.csv"); rows = []
for reg, rl in [("sin controles", "Untested"), ("con controles", "Tested")]:
    for post, pl in [(True, "after a change of regime"), (False, "since the first meet")]:
        x = hz[(hz.regimen == reg) & (hz.tipo_racha.str.startswith("posterior") == post)].sort_values("sl")
        for a in x.itertuples(): rows.append(f"{rl}, {pl} & {a.racha.replace(' o mas', '+')} & {ci(a.indices)} & {a.pct_sin_torneo_24m:.1f} & {ci(a.reaparecen)} & {a.pct_cambia:.1f} ({a.ee_cambia:.1f})")
        rows.append("\\addlinespace")
T.append(simple("\\textbf{Changes of regime by time spent in the current regime.}", "st:7", ["Spell", "\\makecell{Consecutive\\\\meets}", "\\makecell{Index\\\\meets}", "\\makecell{No meet in\\\\24 months (\\%)}", "\\makecell{Compete\\\\again}", "\\makecell{Next meet in the other\\\\regime, \\% (s.e.)}"], rows[:-1],
    "Index meets of the main sample from the lifter's second meet onwards with 24 months of follow-up. The last column is computed among lifters who compete again within 24 months.", align="@{}p{5.8cm}ccccc@{}"))
# ---- 8: prediction
pm = pd.read_csv(f"{O}/prediction_metrics.csv"); rows = []
TG = {"y_u": "Next meet untested", "y_none": "No meet within 24 months", "y_ret": "Return to tested after a first untested meet"}
ML = {"M0": "Base rate", "M1": "Current regime", "M2": "+ history and characteristics", "M3": "+ performance components", "M4": "Boosted trees, same predictors", "M5": "History + learning term"}
for sch, sl in [("temporal estricto (indices hasta 2018)", "Trained on index meets up to 2018"), ("temporal fijado de antemano (indices hasta 2020)", "Trained on index meets up to 2020 (split fixed in advance)")]:
    for tg in ["y_u", "y_none", "y_ret"]:
        x = pm[(pm.esquema == sch) & (pm.objetivo == tg)]
        rows.append(mc(6, f"\\textbf{{{sl}: {TG[tg].lower()}}} (train {ci(x.n_entrenamiento.iloc[0])}, test {ci(x.n_prueba.iloc[0])})", "13.4cm"))
        for a in x.itertuples(): rows.append(f"{ML[a.modelo]} & {'--' if a.modelo == 'M0' else f'{a.auc:.3f}'} & {a.brier:.3f} & {a.logloss:.3f} & {'--' if a.modelo == 'M0' else fm(a.cal_pendiente)} & {'' if pd.isna(a.cambio_abs_medio_pp) else f'{a.cambio_abs_medio_pp:.1f}'}")
        rows.append("\\addlinespace")
m5 = pm[pm.esquema.str.startswith("temporal estricto") & (pm.objetivo == "y_u") & (pm.modelo == "M5")].iloc[0]
g_ = pd.read_csv(f"{O}/prediction_rl_grid.csv"); g_ = g_[g_.esquema.str.startswith("temporal estricto") & (g_.objetivo == "y_u")]; dll = g_.loglik_entrenamiento.max() - g_[(g_.alfa_pos == 0) & (g_.alfa_neg == 0)].loglik_entrenamiento.iloc[0]
gall = pd.read_csv(f"{O}/prediction_rl_grid.csv"); gall = gall[gall.esquema.str.startswith("temporal estricto")]
TGT = {"y_u": "regime of the next meet", "y_none": "no meet", "y_ret": "return to testing"}
RLR = "; ".join(f"{gall[gall.objetivo == k].loc[gall[gall.objetivo == k].loglik_entrenamiento.idxmax(), 'alfa_pos']:g} and {gall[gall.objetivo == k].loc[gall[gall.objetivo == k].loglik_entrenamiento.idxmax(), 'alfa_neg']:g} for the {v}" for k, v in TGT.items())
x = pm[~pm.esquema.str.startswith("temporal") & (pm.objetivo == "y_u")]
rows.append(mc(6, "\\textbf{Held-out federations and countries: next meet untested, area under the curve}", "13.4cm")); rows.append("Held out & \\makecell{Test\\\\meets} & \\makecell{Current\\\\regime} & + history & + performance & \\makecell{Boosted\\\\trees} \\\\*"); rows.append("\\midrule")
for sch in sorted(x.esquema.unique()):
    y = x[x.esquema == sch].set_index("modelo"); lab = "All meets outside the United States" if "paises" in sch else sch.replace("sin la federacion ", "")
    rows.append(f"{lab} & {ci(y.n_prueba.iloc[0])} & {y.loc['M1', 'auc']:.3f} & {y.loc['M2', 'auc']:.3f} & {y.loc['M3', 'auc']:.3f} & {y.loc['M4', 'auc']:.3f}")
T.append(simple("\\textbf{Out-of-sample prediction of institutional choices.}", "st:8", ["Model", "AUC", "\\makecell{Brier\\\\score}", "\\makecell{Log\\\\loss}", "\\makecell{Calibration\\\\slope}", "\\makecell{Mean change\\\\(pp)}"], rows,
    "Test meets are index meets from 2021 with 24 months of follow-up in the temporal schemes. The calibration slope is the coefficient of a logistic regression of the outcome on the log-odds of the prediction. Mean change is the mean absolute change in the predicted probability, in percentage points, when the performance components (or the learning term) are set to zero in the test set. The learning term uses learning rates of " + f"{m5.alfa_pos:.1f}" + " for positive and " + f"{m5.alfa_neg:.1f}" + " for negative errors for the regime of the next meet, chosen on a grid by the training likelihood, which it raises by " + f"{dll:.1f}" + " log points over the model without it. Both values start at zero for each lifter, only the value of the regime just chosen is updated, towards the performance net of trajectory, and the rates are chosen separately for each target on the grid 0, 0.1, 0.25, 0.5, 0.75 and 1 (positive and negative: " + RLR + "). One rate lies on the boundary of the grid for two targets and no interval or recovery check was computed, so the rates are not interpreted as properties of learning.", align="@{}p{4.8cm}ccccc@{}", long=True))
# ---- 9: dynamic logit and simulations
sp = pd.read_csv(f"{O}/sim_model_params.csv").set_index("parametro"); ss = pd.read_csv(f"{O}/sim_scenarios.csv"); sf = pd.read_csv(f"{O}/sim_model_fit.csv")
PL = {"mu": "Mean of the individual propensity $\\mu$", "sigma": "Standard deviation of the propensity $\\sigma$", "gamma": "Dependence on the last regime $\\gamma$", "razon_de_odds_gamma": "Odds ratio $e^{\\gamma}$",
      "delta": "Drift per meet $\\delta$", "kappa": "First meet, intercept $\\kappa$", "lambda": "First meet, loading on the propensity $\\lambda$"}
rows = [mc(7, "\\textbf{A. Parameters} (" + ci(sp.levantadores.iloc[0]) + " lifters; deviance against the saturated model " + f"{sp.desvio_respecto_del_saturado.iloc[0]:.1f}" + " on " + str(int(sp.gl.iloc[0])) + " degrees of freedom; P " + ("< 0.001" if chi2.sf(sp.desvio_respecto_del_saturado.iloc[0], int(sp.gl.iloc[0])) < 0.001 else "= " + f"{chi2.sf(sp.desvio_respecto_del_saturado.iloc[0], int(sp.gl.iloc[0])):.3f}") + ", so the model is rejected against the saturated one)", "14cm")]
for k, l in PL.items(): rows.append(f"{l} & \\multicolumn{{6}}{{l}}{{{fm(sp.loc[k, 'estimacion'], 3)} ({fm(sp.loc[k, 'ee'], 3)})}}")
rows += ["\\addlinespace", mc(7, "\\textbf{B. Simulated cohorts of 200,000 lifters over eight meets}", "14cm"),
         "Scenario & \\makecell{Untested at\\\\first meet} & \\makecell{Untested at\\\\eighth meet} & \\makecell{Never\\\\switch} & \\makecell{Always\\\\untested} & \\makecell{Always\\\\tested} & \\makecell{Switches\\\\per lifter} \\\\"]
SL = ["Fitted model", "No dependence ($\\gamma = 0$)", "Dependence doubled", "Any-federation dependence ($\\gamma = 0.84$)", "Half the spread of propensities", "No spread of propensities", "No drift ($\\delta = 0$)",
      "Shifted propensities, 36\\% start untested", "Shifted propensities, 78\\% start untested"]
for l, a in zip(SL, ss.itertuples()): rows.append(f"{l} & {a.pct_sin_controles_primera:.1f} & {a.pct_sin_controles_octava:.1f} & {a.pct_mismo_regimen_siempre:.1f} & {a.pct_siempre_sin_controles:.1f} & {a.pct_siempre_con_controles:.1f} & {a.cambios_promedio:.2f}")
T.append(simple("\\textbf{Dynamic logit model with individual propensities, and simulations.}", "st:9", ["", "", "", "", "", "", ""], rows,
    "Maximum likelihood on the 16 sequences of the first four meets in the lifter's original federation; standard errors from a parametric bootstrap with 200 replications. Observed and fitted sequence shares differ by at most " + f"{(sf.observada_pct - sf.ajustada_pct).abs().max():.1f}" + " percentage points. Panel B reports percentages except in the last column; each scenario changes one parameter of the fitted model and is an accounting exercise.", align="@{}p{6.0cm}cccccc@{}"))
# ---- 10: decomposition
dc = pd.read_csv(f"{O}/decomp_tested_share.csv"); rows = []
for amb, al in [("federaciones mixtas de EE. UU.", "A. United States federations with both regimes"), ("USPA", "B. Largest federation"), ("federaciones mixtas de EE. UU. sin USPA", "C. Other United States federations with both regimes")]:
    x = dc[(dc.ambito == amb) & (dc.anio >= 2017)]; rows.append(f"\\multicolumn{{8}}{{@{{}}l}}{{\\textbf{{{al}}}}} \\\\")
    for a in x.itertuples(): rows.append(f"{a.anio} & {a.participacion_con_controles:.1f} & {fm(a.cambio, 1)} & {fm(a.cambios_de_quienes_siguen, 1)} & {fm(a.repeso_de_quienes_siguen, 1)} & {fm(a.debutantes, 1)} & {fm(a.otros_ingresos, 1)} & {fm(a.salidas, 1)}")
    rows.append(f"Sum 2017--26 & & {fm(x.cambio.sum(), 1)} & {fm(x.cambios_de_quienes_siguen.sum(), 1)} & {fm(x.repeso_de_quienes_siguen.sum(), 1)} & {fm(x.debutantes.sum(), 1)} & {fm(x.otros_ingresos.sum(), 1)} & {fm(x.salidas.sum(), 1)}"); rows.append("\\addlinespace")
T.append(simple("\\textbf{Year-by-year decomposition of the change in the tested share of entries.} Percentage points.", "st:10",
    ["Year", "\\makecell{Tested\\\\share (\\%)}", "Change", "\\makecell{Continuing lifters\\\\change regime}", "\\makecell{Reweighting among\\\\continuing lifters}", "\\makecell{First-time\\\\lifters}", "\\makecell{Other\\\\arrivals}", "Exits"], rows[:-1],
    "Each yearly change in the tested share is the sum of the five components (Methods). First-time lifters are at their first Raw meet in the database; other arrivals competed before but not in these federations in the previous year."))
# ---- 11: samples and audit (dos tabulares: el panel B tiene dos columnas y no comparte las del panel A)
cn = pd.read_csv(f"{O}/sample_counts.csv").set_index("muestra"); av = pd.read_csv(f"{O}/audit_valid_totals.csv").set_index("index"); ac = pd.read_csv(f"{O}/audit_counts.csv").set_index("concepto").valor
ra = []
for k, l in [("d1_tu", "First untested meet after tested competition"), ("d2_ut", "First tested meet after untested competition"), ("d3_tt", "Tested meets of lifters never untested"), ("d4_uu", "Untested meets preceded by an untested meet")]:
    r = cn.loc[k]; ra.append(f"{l} & {ci(r.indices)} & {ci(r.con_24m)} & {r.pct_reaparece:.1f} & {r.pct_stay:.1f} & {ci(r.con_intentos_y_reaparecen)} \\\\")
rb = [f"Raw entries with a valid total, untested (\\%) & {av.loc['sin controles', 'pct_total_valido']:.1f} of {ci(av.loc['sin controles', 'inscripciones'])} entries; disqualified {av.loc['sin controles', 'pct_dq']:.1f} \\\\",
      f"Raw entries with a valid total, tested (\\%) & {av.loc['con controles', 'pct_total_valido']:.1f} of {ci(av.loc['con controles', 'inscripciones'])} entries; disqualified {av.loc['con controles', 'pct_dq']:.1f} \\\\",
      f"First untested meets with three openers recorded, largest federation (\\%) & {ac['pct intentos USPA']:.1f} \\\\", f"First untested meets with three openers recorded, other federations (\\%) & {ac['pct intentos resto']:.1f} \\\\",
      f"Switchers to untested with one, two, three or more earlier tested meets & {ci(ac['T->U con 1 competencia previa'])}, {ci(ac['T->U con 2'])}, {ci(ac['T->U con 3 o mas'])} \\\\",
      f"Switchers to untested in the largest federation; in the United States (\\%) & {ac['pct T->U en USPA']:.1f}; {ac['pct T->U en EE. UU.']:.1f} \\\\"]
T.append("\\begin{table}[!ht]\n\\caption{\\textbf{Samples and audit of the records.}}\\label{st:11}\n\\footnotesize\n\\textbf{A. Index meets by position of the lifter}\\par\\vspace{0.3em}\n\\begin{adjustbox}{max width=\\textwidth}\n\\begin{tabular}{@{}>{\\raggedright\\arraybackslash}p{6.0cm}ccccc@{}}\n\\toprule\n"
         "Kind of index meet & \\makecell{Index\\\\meets} & \\makecell{With 24-month\\\\follow-up} & \\makecell{Compete\\\\again (\\%)} & \\makecell{Next meet in the\\\\same regime (\\%)} & \\makecell{With openers and\\\\a next meet} \\\\\n\\midrule\n" + "\n".join(ra)
         + "\n\\bottomrule\n\\end{tabular}\n\\end{adjustbox}\n\n\\vspace{1.2em}\\textbf{B. Audit of recorded entries in federations with both regimes}\\par\\vspace{0.3em}\n\\begin{tabular}{@{}p{9.6cm}p{5.6cm}@{}}\n\\toprule\n" + "\n".join(rb)
         + "\n\\bottomrule\n\\end{tabular}\n\n\\vspace{0.4em}\\noindent Notes: Main sample. Follow-up is the first subsequent Raw meet in any federation within 24 months. In panel A the share with a next meet in the same regime is computed among lifters who compete again within 24 months.\n\\end{table}\n\\clearpage\n")
# ---- 12: event study
dd = pd.read_csv(f"{O}/dcdh_rps.csv"); rows = []
BL = {"Effect_1": "First untested meet", "Effect_2": "Next observed meet", "Effect_3": "Second meet after", "Effect_4": "Third meet after", "Average_Total_Effect": "Average over these meets", "Placebo_1": "Placebo, one meet before", "Placebo_2": "Placebo, two meets before", "Placebo_3": "Placebo, three meets before"}
for b, l in BL.items():
    a = dd[(dd.muestra == "muestra principal") & (dd.Block == b)].iloc[0]; c = dd[(dd.muestra == "sin RPS") & (dd.Block == b)].iloc[0]
    rows.append(f"{l} & {fm(a.Estimate)} ({fm(a.SE)}) & {ci(a.Switchers)} & {fm(c.Estimate)} ({fm(c.SE)}) & {ci(c.Switchers)}")
T.append(simple("\\textbf{Total lifted around a first switch from tested to untested competition.} Kilograms.", "st:12", ["", "\\makecell{Main sample,\\\\estimate (s.e.)}", "Switchers", "\\makecell{Without the second-largest\\\\federation, estimate (s.e.)}", "Switchers"], rows,
    "Difference-in-differences event-study estimates that compare lifters who switch with lifters of the same federation who remain tested at the same career meets, with the last tested meet as the reference, a linear control for calendar time and standard errors clustered by lifter."))
T.append(ladder_table("\\textbf{Regime of the current meet, regime of the previous meet and earlier history.} Linear probability model, percentage points.", "st:13",
    [("D1", "Meets from the lifter's third onwards in the main sample: the meet is untested")], "The share of earlier meets untested excludes the previous meet. The coefficient on the previous regime does not identify state dependence, because the earlier history does not exhaust differences between lifters; the four-meet test of Supplementary Table " + str(ST["seq"]) + " does."))
# un archivo por tabla, con la etiqueta por clave; el armado las incluye en el orden de paper/si_numbers.json
OLD = {"st:1": "first", "st:2": "position", "st:3": "nomeet", "st:4": "checks", "st:5": "pass", "st:6": "seq", "st:7": "spells", "st:8": "pred", "st:9": "dyn", "st:10": "decomp", "st:11": "samples", "st:12": "event", "st:13": "d1"}
for f in glob.glob(f"{N}/paper/tables/si_tables.tex") + glob.glob(f"{N}/paper/tables/st_*.tex"):
    if not f.endswith("st_power.tex"): os.remove(f)
for tex in T:
    lab = re.search(r"\\label\{(st:\d+)\}", tex).group(1); k = OLD[lab]
    open(f"{N}/paper/tables/st_{k}.tex", "w", encoding="utf-8").write(tex.replace("\\label{" + lab + "}", "\\label{st:" + k + "}"))
# ---- contrastes entre coeficientes (24_contrasts.py), tabla aparte
ct = pd.read_csv(f"{O}/boot_contrasts.csv")
def crow(lab_, mod, term):
    r = ct[(ct.modelo == mod) & (ct.termino == term)].iloc[0]; pv = "$<$0.001" if r.p_normal < 0.001 else f"{r.p_normal:.3f}"
    return f"{lab_} & {ci(r.n)} & {fm(r.estimacion)} & ({fm(r.ee_bootstrap)}) & {fm(r.p2_5)} to {fm(r.p97_5)} & {pv} \\\\"   # fin de fila explicito: algunas etiquetas empiezan con \\quad
D = "dif_antic_menos_unexp"
rows = [mc(6, "\\textbf{A. First untested meet: anticipated minus unexpected component}", "14.4cm"),
        crow("Stays untested, all eligible meets", "C5_sigue_sin_controles_todos", D), crow("\\quad squat opener only", "C5_sigue_sin_controles_todos_s", D),
        crow("Returns to tested, all eligible meets", "C5_vuelve_a_controles_todos", D), crow("\\quad squat opener only", "C5_vuelve_a_controles_todos_s", D),
        crow("No meet within 24 months, all eligible meets", "L5", D), crow("\\quad squat opener only", "L5_s", D),
        crow("Returns to tested, lifters who compete again", "L1", D), crow("\\quad squat opener only", "L1s", D),
        crow("Returns to tested, positive parts", "L2", D + "_pos"), crow("Returns to tested, negative parts", "L2", D + "_neg"),
        crow("\\quad squat opener only, positive parts", "L2s", D + "_pos"), crow("\\quad squat opener only, negative parts", "L2s", D + "_neg"), "\\addlinespace",
        mc(6, "\\textbf{B. Other positions: anticipated minus unexpected component}", "14.4cm"),
        crow("Untested, established: next meet tested", "L3b", D), crow("\\quad squat opener only", "L3b_s", D),
        crow("First tested meet: next meet untested", "L3c", D), crow("\\quad squat opener only", "L3c_s", D),
        crow("Tested, never untested: next meet untested", "L3a", D), crow("\\quad squat opener only", "L3a_s", D),
        crow("Untested, established: no meet", "L5b", D), crow("First tested meet: no meet", "L5c", D), crow("Tested, never untested: no meet", "L5a", D),
        crow("Four kinds pooled, no meet, positive parts", "L6", D + "_pos"), crow("Four kinds pooled, no meet, negative parts", "L6", D + "_neg"), "\\addlinespace",
        mc(6, "\\textbf{C. Same component, first untested meet minus another position (next meet in the other regime)}", "14.4cm")]
for oth, lab_ in [("L3b", "untested, established"), ("L3c", "first tested meet"), ("L3a", "tested, never untested")]:
    for t_, tl in [("antic10", "Anticipated"), ("unexp10", "Unexpected")]:
        stem = {"L3b": "establecido_sin_controles", "L3c": "primer_torneo_con_controles", "L3a": "con_controles_nunca_sin"}[oth]
        rows.append(crow(f"{tl}, minus {lab_}", "L1_vs_" + oth, f"dif_{t_}_primer_sin_controles_menos_{stem}"))
open(f"{N}/paper/tables/st_contrasts.tex", "w", encoding="utf-8").write(simple("\\textbf{Contrasts between coefficients of the main specification.} Percentage points per 10 kg.", "st:contrasts",
    ["Contrast", "$N$", "Difference", "s.e.", "95\\% interval", "$P$"], rows,
    "Differences between coefficients of the column-4 specifications (controls and federation and year fixed effects). Standard errors and percentile intervals come from the same 999 bootstrap replications by lifter used throughout, in each of which every specification is re-estimated on one resample of lifters. For contrasts between positions, $N$ is that of the first untested meets. $P$ values use the normal approximation, are two-sided and are not adjusted for multiple comparisons. These contrasts were not among the analyses fixed in advance (Supplementary Note " + str(SN["rules"]) + ").",
    align="@{}>{\\raggedright\\arraybackslash}p{6.4cm}ccccc@{}"))
print("tablas suplementarias:", len(T))
