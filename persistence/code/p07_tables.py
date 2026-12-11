"""p07_tables.py - tablas LaTeX desde los resultados de output/ (ninguna cifra se escribe a mano).

Salidas: paper/tables/t1_ladder.tex (Tabla 1 del manuscrito) y paper/tables/st_*.tex (tablas suplementarias nuevas); copia, con
las referencias internas ajustadas, las tablas de la primera etapa que el suplemento conserva (st_seq, st_dyn, st_first, st_decomp,
st_pred), sin modificar los archivos originales.
Formato: coeficiente con estrellas y error estandar entre parentesis; filas Yes/No solo para efectos fijos.
"""
import os, sys, re
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from lib import *

TAB = ROOT / "paper" / "tables"; TAB.mkdir(parents=True, exist_ok=True)
def f(x, d=2):
    if pd.isna(x): return ""
    s = f"{x:,.{d}f}"
    return s.replace("-", "$-$") if s.startswith("-") else s
def es(c, p, d=2): return f(c, d) + (f"$^{{{stars(p)}}}$" if stars(p) else "")
def n(x): return f"{int(x):,}"
def pv(p): return "$<$0.001" if p < 0.001 else f"{p:.3f}"
def table(name, caption, label, colspec, header, body, notes, size="\\footnotesize"):
    t = ("\\begin{table}[!ht]\n\\caption{\\textbf{" + caption + "}}\\label{" + label + "}\n" + size + "\n\\begin{adjustbox}{max width=\\textwidth}\n"
         "\\begin{tabular}{" + colspec + "}\n\\toprule\n" + header + "\\midrule\n" + body + "\\bottomrule\n\\end{tabular}\n\\end{adjustbox}\n"
         "\\par\\vspace{0.3em}{\\footnotesize\\raggedright " + notes + "\\par}\n\\end{table}\n")
    (TAB / f"{name}.tex").write_text(t, encoding="utf-8")
STARS = "* $P<0.10$, ** $P<0.05$, *** $P<0.01$, two-sided."

# ---------------------------------------------------------------- Tabla 1: escalera de la brecha de persistencia
lad = pd.read_csv(OUT / "p1_ladder.csv")
fe = {"(1)": ("No", "No", "No"), "(2)": ("No", "No", "No"), "(3)": ("Yes", "No", "No"), "(4)": ("Yes", "Yes", "No"), "(5)": ("No", "No", "Yes")}
body = "Previous meet tested & " + " & ".join(es(100 * r.coef, r.p) for r in lad.itertuples()) + " \\\\\n"
body += " & " + " & ".join(f"({f(100 * r.se)})" for r in lad.itertuples()) + " \\\\\n\\addlinespace\n"
for i, lab in enumerate(["City fixed effects", "Year fixed effects", "Event fixed effects"]):
    body += lab + " & " + " & ".join(fe[r.column][i] for r in lad.itertuples()) + " \\\\\n"
body += "Observations & " + " & ".join(n(r.N) for r in lad.itertuples()) + " \\\\\n"
body += "Lifters (clusters) & " + " & ".join(n(r.G) for r in lad.itertuples()) + " \\\\\n"
body += "Events & " + " & ".join(n(r.events) for r in lad.itertuples()) + " \\\\\n"
body += "$R^2$ & " + " & ".join(f(r.r2, 3) for r in lad.itertuples()) + " \\\\\n"
t = ("\\begin{table}[!t]\n\\caption{\\textbf{Persistence of regime choice at events that offered both regimes}}\\label{tab:1}\n\\small\n\\begin{threeparttable}\n"
     "\\begin{tabular}{@{}lccccc@{}}\n\\toprule\n & (1) & (2) & (3) & (4) & (5) \\\\\n\\midrule\n" + body + "\\bottomrule\n\\end{tabular}\n"
     "\\begin{tablenotes}\\footnotesize\n\\item Linear probability models of competing in the tested regime, in percentage points. The sample is every decision from the second meet of a lifter "
     "in the main sample at an event that offered both regimes to the lifter's sex, outside federations that assign the regime by status, in events with at least two such decisions. "
     "Columns 2 to 5 control for sex, age group, experience, the strength quintile of the previous meet and the months since it. Column 5, fixed in advance as the main specification, "
     "compares lifters at the same event. Standard errors clustered by lifter in parentheses. " + STARS + "\n\\end{tablenotes}\n\\end{threeparttable}\n\\end{table}\n")
(TAB / "t1_ladder.tex").write_text(t, encoding="utf-8")

# ---------------------------------------------------------------- S: muestra
sc = pd.read_csv(OUT / "v1_sample_counts.csv"); et = pd.read_csv(OUT / "v1_event_types.csv")
LABS = {"decisiones de la muestra principal": "Decisions in the main sample (second and later meets)", "levantadores con decisiones": "Lifters with decisions",
        "decisiones en eventos con ambos regimenes (mismo sexo)": "Decisions at events with both regimes for the lifter's sex",
        "decisiones en eventos con ambos regimenes, sin federaciones con asignacion obligatoria (muestra principal)": "\\quad of which outside federations with forced assignment",
        "levantadores en la muestra principal": "\\quad lifters", "eventos en la muestra principal": "\\quad events", "federaciones en la muestra principal": "\\quad federations",
        "decisiones principales en USPA (%)": "\\quad share in the largest federation (\\%)",
        "decisiones con ambos regimenes en el registro unico (mismo sexo)": "Decisions with both regimes in a single meet record",
        "decisiones con coincidencia de ciudad, fecha y federacion": "Decisions with both regimes in the same city, date and federation",
        "decisiones con ambos regimenes en el evento por sexo y franja de edad": "Decisions with both regimes for the same sex and age band",
        "decisiones con ambos regimenes en la region +-30 dias": "Decisions with both regimes in the region within 30 days",
        "federaciones con asignacion obligatoria": "Federations with forced assignment", "meses medianos entre competencias, sin cambio de regimen": "Median months between meets, no change of regime",
        "debuts en federaciones con ambos regimenes": "First meets in federations with both regimes", "debuts en eventos con ambos regimenes, sin asignacion obligatoria": "\\quad at events with both regimes, outside forced federations",
        "de ellos, una sola competencia en el panel": "\\quad\\quad of which the only meet in the panel"}
body = "".join(f"{LABS[r.concepto]} & {f(r.valor, 1) if ('%' in r.concepto or 'meses' in r.concepto) else n(r.valor)} \\\\\n" for r in sc.itertuples())
body += "\\addlinespace\n\\multicolumn{2}{@{}l}{\\textit{Main-sample decisions by kind of event}} \\\\\n"
EVL = {"single record": "Single meet record with both regimes", "pair of single-regime records": "Tested/Open pair of records", "pair with mixed record": "Pair including a mixed record"}
body += "".join(f"{EVL[r.ev_type]} & {n(r.decisiones)} ({f(r.pct, 1)}\\%) \\\\\n" for r in et.itertuples())
table("st_sample", "Samples and events with both regimes.", "st:sample", "@{}p{11cm}r@{}", "Quantity & Value \\\\\n", body,
      "The main sample is that of the first stage of the project (lifters whose first federation offers both regimes, with two or more meets there, each sequence ending at the first meet in another federation). "
      "An event is a meet record or a group of records of the same federation, date and city (country and state outside the United States) whose names coincide once the words that denote the regime are removed.")

# ---------------------------------------------------------------- S: federaciones con asignacion obligatoria
fsx = pd.read_csv(OUT / "v1_federation_status.csv")
show = pd.concat([fsx.head(12), fsx[(fsx.asignacion_obligatoria == 1) & ~fsx.Federation.isin(fsx.head(12).Federation)]])
body = "".join(f"{r.Federation} & {n(r.inscripciones)} & {f(r.pct_con_controles, 1)} & {f(r.pct_sin_controles_en_pro_elite, 1)} & {f(r.pct_con_controles_en_amateur, 1)} & {'Yes' if r.asignacion_obligatoria else 'No'} \\\\\n" for r in show.itertuples())
table("st_forced", "Federations that assign the regime by status.", "st:forced", "@{}lrrrrc@{}",
      "Federation & Entries & Tested (\\%) & \\makecell{Untested entries in\\\\Pro or Elite (\\%)} & \\makecell{Tested entries in\\\\Amateur (\\%)} & Forced \\\\\n", body,
      "Raw entries 2010--2026 in federations that offer both regimes; the twelve largest federations and every other federation classified as assigning the regime by status. "
      "The rule, fixed before estimation, classifies a federation as forced when it is RPS (a Pro total obliges untested Pro competition unless the lifter pays for testing in Elite) or when 50\\% or more of its untested entries are in divisions named Pro or Elite, or 50\\% or more of its tested entries in divisions named Amateur.")

# ---------------------------------------------------------------- S: tiempo hasta los cambios de regimen
tm = pd.read_csv(OUT / "v1_switch_timing.csv").head(12)
body = "".join(f"{r.Federation} & {n(r.cambios)} & {f(r.pct_a_con_controles, 1)} & {f(r.pct_sin_a_con_en_6m, 1)} & {f(r.pct_sin_a_con_en_12m, 1)} & {f(r.pct_con_a_sin_en_6m, 1)} & {f(r.pct_con_a_sin_en_12m, 1)} & {f(r.mediana_meses_sin_a_con, 1)} & {f(r.mediana_meses_con_a_sin, 1)} \\\\\n" for r in tm.itertuples())
table("st_timing", "Timing of changes of regime within federations.", "st:timing", "@{}lrrrrrrrr@{}",
      " & & & \\multicolumn{2}{c}{Untested to tested} & \\multicolumn{2}{c}{Tested to untested} & \\multicolumn{2}{c}{Median months} \\\\\n\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}\n"
      "Federation & Changes & To tested (\\%) & $\\le$6 months & $\\le$12 months & $\\le$6 months & $\\le$12 months & To tested & To untested \\\\\n", body,
      "Changes of regime between consecutive meets of the main sample, twelve federations with most changes. Shares are percentages of the changes in each direction. "
      "Comparable timing in the two directions, and medians close to the 6.4 months between meets without a change, show no waiting period that would delay entry to the tested regime.")

# ---------------------------------------------------------------- S: robustez de la brecha de persistencia
rob = pd.read_csv(OUT / "p1_robustness.csv")
if (OUT / "p1_robust_noloc.csv").exists():                      # chequeo exploratorio agregado despues de ver los resultados (p03_stay_decomposition.py)
    rob = pd.concat([rob, pd.read_csv(OUT / "p1_robust_noloc.csv")], ignore_index=True)
RL = {"main definition plus single records without a recorded location": "Option: adding single records without a recorded location (exploratory)","main specification (column 5)": "Main specification (Table 1, column 5)", "same city, date and federation": "Option: same city, date and federation",
      "single records with both regimes": "Option: single meet records only", "both regimes for the same sex and age band": "Eligibility: same sex and age band",
      "including federations with forced assignment": "Federations with forced assignment included", "errors clustered by event": "Standard errors clustered by event",
      "event and person fixed effects (biased towards zero)": "Event and person fixed effects", "USPA only": "Largest federation only (exploratory)",
      "federations other than USPA": "Other federations (exploratory)", "Tested/Open pairs only": "Tested/Open pairs only (exploratory)"}
body = "".join(f"{RL[r.check]} & {es(100 * r.coef, r.p)} & ({f(100 * r.se)}) & {n(r.N)} & {n(r.lifters)} & {n(r.groups)} & {f(r.stay_tested, 1)} & {f(r.stay_untested, 1)} \\\\\n" for r in rob.itertuples())
table("st_robust", "Robustness of the persistence gap.", "st:robust", "@{}p{6.2cm}rrrrrrr@{}",
      "Specification & Gap & (s.e.) & Observations & Lifters & \\makecell{Events or\\\\cells} & \\makecell{Stay after\\\\tested (\\%)} & \\makecell{Stay after\\\\untested (\\%)} \\\\\n", body,
      "Coefficient on the previous regime in linear probability models of competing tested, percentage points, with event fixed effects (or fixed effects of the cell that defines the option) and the controls of Table 1. "
      "Standard errors clustered by lifter unless stated. Person fixed effects with a lagged regime in panels of two or three decisions per lifter are biased towards zero and are shown only as a bound. " + STARS)

# ---------------------------------------------------------------- S: tasas de permanencia y pruebas de cuatro competencias
st = pd.read_csv(OUT / "p1_stay_rates.csv"); sq = pd.read_csv(OUT / "p1_seq4.csv")
SL = {"same-event options": "Events with both regimes", "other decisions": "Other decisions", "all decisions": "All decisions"}
body = "\\multicolumn{5}{@{}l}{\\textit{A. Share that kept the previous regime (\\%)}} \\\\\n"
body += "".join(f"{SL[r.sample]} & {r.previous} & {f(r.stay_rate, 1)} & ({f(r.se)}) & {n(r.n)} \\\\\n" for r in st.itertuples())
body += "\\addlinespace\n\\multicolumn{5}{@{}l}{\\textit{B. Four-meet sequence test}} \\\\\n"
for r in sq.itertuples():
    if r.grupo in ("starts untested", "starts tested"):
        body += f"{r.ambito} & {r.grupo} & {f(r.pct_persistent, 1)} & & {n(r.n)} \\\\\n"
    elif r.grupo.startswith("state"):
        body += (f"{r.ambito} & odds ratio & {f(r.odds_ratio)} & [{f(r.ci_low)}, {f(r.ci_high)}] & {n(r.n)} \\\\\n" if np.isfinite(r.odds_ratio) else f"{r.ambito} & odds ratio & not estimable & & {n(r.n)} \\\\\n")
# paneles C y D: chequeos exploratorios agregados despues de ver los resultados (p03_stay_decomposition.py)
gr = pd.read_csv(OUT / "p1_stay_gap_raw.csv").set_index("sample").raw_gap; dr = pd.read_csv(OUT / "p1_switch_direction.csv").set_index("sample")
body += "\\addlinespace\n\\multicolumn{5}{@{}l}{\\textit{C. Raw persistence gap and direction of changes (exploratory)}} \\\\\n"
for k_ in ["same-event options", "other decisions"]:
    body += f"{SL[k_]} & raw gap (points) & {f(gr[k_], 1)} & & \\\\\n"
    body += f"{SL[k_]} & changes into testing (\\%) & {f(dr.loc[k_, 'pct_into_tested'], 1)} & & {n(dr.loc[k_, 'switches'])} \\\\\n"
ss = pd.read_csv(OUT / "p1_stay_shiftshare.csv").set_index(["period", "component"]).value
body += "\\addlinespace\n\\multicolumn{5}{@{}l}{\\textit{D. Change in the share that kept the previous regime, 2023 to 2026 (exploratory)}} \\\\\n"
for k_, lab_ in [("stay_start", "share in 2023 (\\%)"), ("stay_end", "share in 2026 (\\%)"), ("change", "change (points)"),
                 ("composition", "composition (points)"), ("within", "within cells (points)")]:
    body += f"All decisions & {lab_} & {f(ss[('2023-2026', k_)], 1)} & & \\\\\n"
table("st_stay", "Persistence by previous regime, four-meet sequence tests and aggregate checks.", "st:stay", "@{}p{6.4cm}lrrr@{}", "Sample & Group & Estimate & (s.e.) or [95\\% CI] & N \\\\\n", body,
      "Panel A: decisions outside federations with forced assignment; standard errors clustered by lifter. Panel B: sequences of the first four meets in the lifter's first federation with one change between the second and third meets and different regimes at the first and fourth; "
      "the share is that in the persistent order, and the odds ratio averages the two log-odds, which cancels a common drift. The restricted version requires the second to fourth meets to be events with both regimes and has too few informative sequences to be estimated. "
      "Panel C: the raw gap is the share that stayed after a tested meet plus the share that stayed after an untested meet minus 100; changes into testing are the share of changes of regime that went from the untested to the tested regime (N, number of changes). "
      "Panel D: shift-share decomposition with midpoint weights over cells defined by the type of decision (event with both regimes, other decision, meet without a recorded location) and the regime of the previous meet; "
      "composition collects the change in the weights of the cells and within cells the change in their shares, and the two add up to the change. Panels C and D were added after the main results were seen.")

# ---------------------------------------------------------------- S: heterogeneidad
gp = pd.read_csv(OUT / "h1_gaps.csv"); tsx = pd.read_csv(OUT / "h1_tests.csv").set_index("dimension"); cn = pd.read_csv(OUT / "h1_contrasts.csv")
body = ""
for dmn in ["sex", "age", "experience", "strength", "competitive level"]:
    t_ = tsx.loc[dmn]
    body += f"\\multicolumn{{6}}{{@{{}}l}}{{\\textit{{{dmn.capitalize()}: joint test F = {f(t_.F)}, P = {pv(t_.p)}, Holm P = {pv(t_.p_holm)}}}}} \\\\\n"
    for r in gp[gp.dimension == dmn].itertuples():
        c = cn[(cn.dimension == dmn) & (cn.level.astype(str) == str(r.level))]
        diff = f"{es(100 * c['diff'].iloc[0], c.p.iloc[0])} ({f(100 * c.se.iloc[0])})" if len(c) else "reference"
        q = f"{c.q_bh.iloc[0]:.3f}" if len(c) else ""
        body += f"\\quad {r.group} & {n(r.n)} & {f(100 * r.gap)} & ({f(100 * r.se)}) & {diff} & {q} \\\\\n"
table("st_het", "Heterogeneity of the persistence gap.", "st:het", "@{}p{5.2cm}rrrlr@{}",
      "Group & Decisions & Gap & (s.e.) & Difference from reference & BH q \\\\\n", body,
      "One linear probability model per dimension on the sample of Table 1, column 5, with the previous regime interacted with group indicators; percentage points. "
      "The joint test is the Wald test that the gap is equal across the groups of a dimension; Holm P adjusts the five joint tests; BH q is the Benjamini--Hochberg q value over the eleven differences. "
      "Strength is the quintile of the Dots score of the previous meet within sex and year; the championship flag marks a previous meet named a national, world or other international championship. Standard errors clustered by lifter. " + STARS)

# ---------------------------------------------------------------- S: debutantes
co = pd.read_csv(OUT / "h2_debut_model.csv"); c13 = pd.read_csv(OUT / "h2_debut_2013.csv"); dt = pd.read_csv(OUT / "h2_debut_tests.csv"); lv = pd.read_csv(OUT / "h2_debut_level.csv").iloc[0]
TL = {"C(Sex, Treatment('M'))[T.F]": "Women", "C(ageband, Treatment('24-39'))[T.<=23]": "Aged 23 or younger", "C(ageband, Treatment('24-39'))[T.>=40]": "Aged 40 or older",
      "C(ageband, Treatment('24-39'))[T.missing]": "Age not recorded", "C(dotsq_c, Treatment('1'))[T.2]": "Strength quintile 2", "C(dotsq_c, Treatment('1'))[T.3]": "Strength quintile 3",
      "C(dotsq_c, Treatment('1'))[T.4]": "Strength quintile 4", "C(dotsq_c, Treatment('1'))[T.5]": "Strength quintile 5", "C(dotsq_c, Treatment('1'))[T.missing]": "Strength not recorded"}
body = ""
for r in co.itertuples():
    r2 = c13[c13.term == r.term].iloc[0]
    body += f"{TL[r.term]} & {es(100 * r.coef, r.p)} & {es(100 * r2.coef, r2.p)} \\\\\n & ({f(100 * r.se)}) & ({f(100 * r2.se)}) \\\\\n"
body += "\\addlinespace\nEvent fixed effects & Yes & Yes \\\\\n"
body += f"Observations & {n(co.N.iloc[0])} & {n(c13.N.iloc[0])} \\\\\nEvents & {n(co.events.iloc[0])} & \\\\\n\\addlinespace\n"
body += "\\multicolumn{3}{@{}l}{\\textit{Joint tests, column 1 (Holm-adjusted over three)}} \\\\\n"
body += "".join(f"\\quad {r.characteristic.capitalize()} & F = {f(r.F)} & Holm P = {pv(r.p_holm)} \\\\\n" for r in dt.itertuples())
body += f"\\addlinespace\nChampionship-named debut event (federation-by-year fixed effects) & {es(100 * lv.coef, lv.p)} & ({f(100 * lv.se)}) \\\\\n"
table("st_debut", "First choice of regime at events that offered both regimes.", "st:debut", "@{}p{7.2cm}cc@{}", " & (1) All debuts & (2) Debuts from 2013 \\\\\n", body,
      "Linear probability models of debuting in the tested regime, percentage points, for first Raw meets in the panel at events with both regimes for the lifter's sex, outside federations with forced assignment, one-timers included. "
      "Reference groups: men, aged 24 to 39, strength quintile 1. Column 2 limits left-censoring of careers that began before the panel. The level of the debut event is constant within events and is estimated in a separate model with federation-by-year fixed effects and the same characteristics. "
      "Standard errors clustered by event. " + STARS)

# ---------------------------------------------------------------- S: vuelta a competir y debutantes frente a experimentados
rt = pd.read_csv(OUT / "h2_debut_return.csv"); nv = pd.read_csv(OUT / "h2_novice_vs_experienced.csv")
body = "\\multicolumn{4}{@{}l}{\\textit{A. Debuts with 24 months of follow-up}} \\\\\n"
for r in rt.itertuples():
    if r.debut in ("tested", "untested"):
        body += f"Debut {r.debut} & {f(r.pct_return24, 1)} & {f(r.pct_one_timer, 1)} & {n(r.n)} \\\\\n"
    else:
        body += f"Difference, tested minus untested (event fixed effects) & {es(r.pct_return24, r.p)} ({f(r.se)}) & & {n(r.n)} \\\\\n"
body += "\\addlinespace\n\\multicolumn{4}{@{}l}{\\textit{B. Share tested at events with both regimes (\\%)}} \\\\\n"
body += "".join(f"{r.group.replace('>=10', '10 or more').replace('1 previous meets', '1 previous meet').replace('-', ' to ')} & {f(r.pct_tested, 1)} & & {n(r.n)} \\\\\n" for r in nv.itertuples())
table("st_return", "Debutants and experienced lifters.", "st:return", "@{}p{8.6cm}rrr@{}", " & Competes again within 24 months (\\%) & Only meet in the panel (\\%) & N \\\\\n", body,
      "Panel A: debuts at events with both regimes, outside federations with forced assignment, at least 24 months before the end of the data; the difference controls for sex, age group and strength quintile, with standard errors clustered by event. "
      "Panel B: the first row is the share of debuts in the tested regime; the other rows are decisions of the main sample at events with both regimes, by number of previous meets in the federation and regime of the previous meet. " + STARS)

# ---------------------------------------------------------------- S: medidas de expectativas
su = pd.read_csv(OUT / "e1_summary.csv")
ML = {"pct": "Expected percentile", "win": "Win probability", "rec": "Record probability"}
body = ""
for m_ in ["pct", "win", "rec"]:
    rT = su[su.measure == f"{m_}_T"].iloc[0]; rU = su[su.measure == f"{m_}_U"].iloc[0]; rd = su[su.measure == f"delta_{m_}"].iloc[0]
    body += f"{ML[m_]} & {f(rT['mean'], 1)} & {f(rU['mean'], 1)} & {f(rd['mean'], 1)} & {f(rd['sd'], 1)} & {f(rd.sd_within_event, 1)} & {f(rd.sd_within_person, 1)} & {f(rd.pct_positive, 1)} \\\\\n"
g_ = lambda k: float(su[su.measure == k]["mean"].iloc[0])
notes_x = (f"Both measures are available for {n(g_('decisions with support (main sample)'))} decisions ({f(g_('share of main-sample decisions with support'), 1)}\\% of the main sample), "
           f"and the finest cell (federation, sex, weight class and age band) is used for {f(g_('share with own cell (federation x sex x class x age), tested'), 1)}\\% of tested and "
           f"{f(g_('share with own cell (federation x sex x class x age), untested'), 1)}\\% of untested reference distributions")
table("st_expsum", "Competitive expectations in each regime.", "st:expsum", "@{}lrrrrrrr@{}",
      " & Tested & Untested & \\multicolumn{5}{c}{Difference, tested minus untested} \\\\\n\\cmidrule(lr){4-8}\nMeasure (\\%) & mean & mean & Mean & SD & SD within event & SD within lifter & Positive (\\%) \\\\\n", body,
      "Decisions at events with both regimes outside federations with forced assignment. Reference distributions: totals of other lifters of the same federation, sex, weight class and age band in the 730 days before the month of the decision (coarser cells below 15 totals), own totals excluded. "
      "The win probability uses the median division size of each regime; the record probability treats the next total as normal around the previous total plus the mean change for the lifter's experience, estimated in earlier years. " + notes_x + ".")

# ---------------------------------------------------------------- S: escaleras de expectativas
el = pd.read_csv(OUT / "e1_ladder.csv"); em = pd.read_csv(OUT / "e1_main.csv").set_index("measure"); ec = pd.read_csv(OUT / "e1_complement.csv")
body = ""
for m_ in ["pct", "win", "rec"]:
    rr = el[el.measure == m_]
    body += f"{ML[m_]} (per 10 points) & " + " & ".join(es(100 * r.coef, r.p) for r in rr.itertuples()) + " & " + " & ".join(es(100 * r.coef, r.p) for r in ec[ec.measure == m_].itertuples()) + " \\\\\n"
    body += " & " + " & ".join(f"({f(100 * r.se)})" for r in rr.itertuples()) + " & " + " & ".join(f"({f(100 * r.se)})" for r in ec[ec.measure == m_].itertuples()) + " \\\\\n"
body += "\\addlinespace\nPerson fixed effects & No & No & Yes & Yes & No & Yes & Yes \\\\\nYear fixed effects & No & No & No & Yes & No & No & Yes \\\\\nEvent fixed effects & No & No & No & No & Yes & No & No \\\\\n"
body += f"Observations & \\multicolumn{{5}}{{c}}{{{n(el.N.iloc[0])}}} & \\multicolumn{{2}}{{c}}{{{n(ec.N.iloc[0])}}} \\\\\n"
body += "Holm P, column 5 & \\multicolumn{5}{l}{" + "; ".join(f"{ML[m_].lower()} {pv(em.loc[m_, 'p_holm'])}" for m_ in ["pct", "win", "rec"]) + "} & & \\\\\n"
table("st_explad", "Competitive expectations and the choice of regime.", "st:explad", "@{}p{4.4cm}ccccccc@{}",
      " & \\multicolumn{5}{c}{Events with both regimes} & \\multicolumn{2}{c}{Both regimes in the region} \\\\\n\\cmidrule(lr){2-6}\\cmidrule(lr){7-8}\n & (1) & (2) & (3) & (4) & (5) & (6) & (7) \\\\\n", body,
      "Linear probability models of competing tested; each row is a separate set of models with one measure, entered per 10 percentage points of the difference between regimes; coefficients in percentage points. "
      "Columns 2 to 7 control for the previous regime, age group, experience, strength quintile and months since the previous meet, and columns 2 and 5 also for sex. Column 5 is the main specification; columns 6 and 7 use decisions with both regimes in the federation and region within 30 days. Standard errors clustered by lifter. " + STARS)

# ---------------------------------------------------------------- S: reglas de USPA
ad = pd.read_csv(OUT / "r1_adoption.csv"); es_ = pd.read_csv(OUT / "r1_event_study.csv"); rm = pd.read_csv(OUT / "r1_main.csv").set_index("outcome")
OL = {"switch": "Competes in the other regime", "compete": "Competes", "tested": "Competes tested", "untested": "Competes untested"}
body = "\\multicolumn{6}{@{}l}{\\textit{A. Half-year coefficients (half-year $-$1 is the reference)}} \\\\\n"
for o in ["switch", "compete", "tested", "untested"]:
    rr = es_[(es_.outcome == o) & (es_.rel != -1)].set_index("rel")
    body += f"{OL[o]} & " + " & ".join(f"{es(100 * rr.loc[k, 'coef'], rr.loc[k, 'p'])} ({f(100 * rr.loc[k, 'se'])})" for k in [-2, 0, 1])
    r_ = rm.loc[o]; body += f" & {es(100 * r_.coef, r_.p)} ({f(100 * r_.se)}) & {pv(r_.p_holm)} \\\\\n"
r_ = rm.iloc[0]
body += f"\\addlinespace\n\\multicolumn{{6}}{{@{{}}l}}{{\\textit{{B. Design}}: {int(r_.stacks)} stacks, {n(r_.treated_lifters)} treated lifters, {n(r_.control_person_stacks)} comparison lifter-stacks, {int(r_.clusters)} venue clusters, {n(r_.N)} person-half-years}} \\\\\n"
body += "\\multicolumn{6}{@{}l}{Venues by year of first combined day: " + "; ".join(f"{r.year}: {int(r.venues)}" for r in ad.itertuples()) + "} \\\\\n"
table("st_rules", "Venue-level arrival of combined USPA events.", "st:rules", "@{}p{4.4cm}ccccc@{}",
      "Outcome & $-$12 to $-$6 months & 0 to 6 months & 6 to 12 months & Average of 0 to 12 & Holm P \\\\\n", body,
      "Stacked event study around each venue's first day with entries of both USPA regimes in the city from 1 January 2023 (venues with such a day before 2023 excluded; stacks need a full year of follow-up and at least one comparison venue). "
      "Treated lifters are main-sample lifters whose last USPA meet in the previous 365 days was at the venue; comparison lifters had their last meet at a venue without a combined day until a year later. Linear probability models with person-by-stack and half-year-by-stack fixed effects, in percentage points; standard errors clustered by venue; Holm P adjusts the four averages. " + STARS)

# ---------------------------------------------------------------- tablas conservadas del analisis original (copias con referencias ajustadas)
ORIG = PIC / "paper" / "tables"
for nm in ["st_seq", "st_dyn", "st_first", "st_decomp", "st_pred"]:
    t = (ORIG / f"{nm}.tex").read_text(encoding="utf-8")
    t = t.replace("Supplementary Table 2", "Supplementary Table~\\ref{st:dyn}")
    t = t.replace("panel J repeats panel A of Supplementary Table 10", "panel J repeats a model of the first stage of the project for lifters without a further meet")
    (TAB / f"{nm}.tex").write_text(t, encoding="utf-8")
print(sorted(p.name for p in TAB.glob("*.tex")))
