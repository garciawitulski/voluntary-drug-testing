"""p09_figures.py - main figures of the manuscript, 183 mm wide (double column).

Inputs: output/ (p1_*, h1_*, h2_*, e1_*, r1_*), paper/values.json of this folder and paper/values.json of the first stage of
the project at the root of the repository (four-meet sequence tests). Outputs: figures/fig1_opportunities.pdf ... fig6_rules.pdf (vector, TrueType fonts embedded) and
figures/png/*.png (600 dpi). The style is set here with plain matplotlib: an Arial-compatible sans-serif (Arial, Helvetica or
Liberation Sans, whichever is installed; FIG_FONT_DIR can point to a folder of .ttf files), 7 pt text, 8 pt bold panel letters,
0.6 pt axes and Okabe-Ito colours (tested blue, untested vermillion, events with both regimes bluish green).
Paths: PERSISTENCE_ROOT (default: the folder above code/) and PIC_ROOT (default: the folder above PERSISTENCE_ROOT, the root of
the repository).
"""
import glob, json, os
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib as mpl
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
from matplotlib import font_manager
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

ROOT = Path(os.environ.get("PERSISTENCE_ROOT", Path(__file__).resolve().parents[1]))
EARLIER = Path(os.environ.get("PIC_ROOT", ROOT.parent))
OUT, FIG = ROOT / "output", ROOT / "figures"
(FIG / "png").mkdir(parents=True, exist_ok=True)
V = json.load(open(ROOT / "paper" / "values.json", encoding="utf-8"))
VO = json.load(open(EARLIER / "paper" / "values.json", encoding="utf-8"))

# ---------------------------------------------------------------- style
for d_ in [os.environ.get("FIG_FONT_DIR", ""), "/opt/npm-tools/node_modules/pdfjs-dist/standard_fonts"]:
    if d_ and os.path.isdir(d_):
        for f_ in glob.glob(os.path.join(d_, "*.ttf")):
            try:
                font_manager.fontManager.addfont(f_)
            except Exception:
                pass
FS = 7
mpl.rcParams.update({
    "font.family": "sans-serif", "font.sans-serif": ["Arial", "Helvetica", "Liberation Sans", "DejaVu Sans"],
    "font.size": FS, "axes.titlesize": FS, "axes.labelsize": FS, "xtick.labelsize": FS, "ytick.labelsize": FS, "legend.fontsize": FS,
    "axes.titleweight": "bold", "axes.titlelocation": "left", "axes.titlepad": 5, "axes.labelpad": 3,
    "axes.linewidth": 0.6, "axes.edgecolor": "#222222", "axes.labelcolor": "#111111", "text.color": "#111111",
    "xtick.color": "#222222", "ytick.color": "#222222", "xtick.major.width": 0.6, "ytick.major.width": 0.6,
    "xtick.major.size": 2.5, "ytick.major.size": 2.5, "xtick.major.pad": 2, "ytick.major.pad": 2,
    "xtick.direction": "out", "ytick.direction": "out", "axes.spines.top": False, "axes.spines.right": False,
    "lines.linewidth": 1.2, "lines.markersize": 3.6, "lines.solid_capstyle": "round", "errorbar.capsize": 0,
    "legend.frameon": False, "legend.handlelength": 1.8, "legend.handletextpad": 0.5, "legend.borderaxespad": 0.2, "legend.columnspacing": 1.4,
    "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none", "savefig.dpi": 600, "savefig.bbox": "standard",
    "axes.unicode_minus": True, "mathtext.default": "regular", "figure.dpi": 100})
C_T, C_U, C_EV, C_K, C_G, C_LG = "#0072B2", "#D55E00", "#009E73", "#1A1A1A", "#8C8C8C", "#EDEDED"
W = 183 / 25.4
FIGS = {}


def num(s):
    return float(str(s).replace(",", "").replace("−", "-").replace("<", "").replace("=", "").strip())


def wilson(k, n, z=1.96):
    p = k / n; den = 1 + z * z / n; c = (p + z * z / (2 * n)) / den; h = z * np.sqrt(p * (1 - p) / n + z * z / (4 * n * n)) / den
    return 100 * c, 100 * (c - h), 100 * (c + h)


def letters(fig, pairs, pad=0.022):
    """Bold 8 pt panel letters at the top-left corner of each panel, outside the axes and its labels."""
    fig.canvas.draw(); r = fig.canvas.get_renderer(); inv = fig.transFigure.inverted()
    for ax, l in pairs:
        bb = ax.get_tightbbox(r).transformed(inv); pos = ax.get_position()
        fig.text(min(bb.x0, pos.x0 - pad), max(bb.y1, pos.y1 + 0.01), l, fontsize=8, fontweight="bold", ha="left", va="top")


def save(fig, name):
    fig.savefig(FIG / f"{name}.pdf")
    fig.savefig(FIG / "png" / f"{name}.png", dpi=600)
    FIGS[name] = fig


lad = pd.read_csv(OUT / "p1_ladder.csv")
MAIN = 100 * lad.loc[lad.column == "(5)", "coef"].iloc[0]

# ---------------------------------------------------------------- Figure 1: opportunities to switch and coverage
ser = pd.read_csv(OUT / "p1_opportunity_series.csv"); ser = ser[ser.year >= 2013]
fs = pd.read_csv(OUT / "r1_first_stage.csv")
fs["date"] = pd.PeriodIndex(fs.q, freq="Q").to_timestamp(how="start") + pd.Timedelta(days=45)
fs = fs[fs.date >= "2021-01-01"]
# Methods: fig1_opportunities.pdf, fig1_opportunities.png
# 1. Panel a: decisions of the main sample (second and later meets in the lifter's first federation offering both regimes), federations that assign the regime by status excluded, 2013-2026.
# 2. For each year, the share of decisions taken at events offering both regimes to the lifter's sex, the share in the tested regime and the share keeping the regime of the previous meet.
# 3. Panel b: the largest federation (USPA) by quarter, 2021-2026; the same three shares and the share of its city-days with entries in both regimes.
# 4. Vertical lines mark the rule changes of 1 January 2023 (same day, separate sessions) and 13 March 2024 (same competition, separate flights).
fig = plt.figure(figsize=(W, 2.6))
gs = fig.add_gridspec(1, 2, width_ratios=[1, 1.12], left=0.068, right=0.985, bottom=0.15, top=0.74, wspace=0.2)
a = fig.add_subplot(gs[0]); b = fig.add_subplot(gs[1])
S = {"ev": dict(color=C_EV, lw=1.5, marker="o", ms=2.8), "t": dict(color=C_T, lw=1.5, marker="o", ms=2.8),
     "k": dict(color=C_K, lw=1.5, marker="o", ms=2.8, ls=(0, (4, 1.6))),
     "d": dict(color=C_EV, lw=1.0, marker="s", ms=2.6, mfc="white", mew=0.8, ls=(0, (1, 1.3)))}
a.axvspan(2022.5, 2026.7, color=C_LG, lw=0, zorder=0)
a.text(2022.65, 99, "Rule changes", ha="left", va="top", color="#444444")
a.plot(ser.year, ser.pct_same_event, **S["ev"]); a.plot(ser.year, ser.pct_tested, **S["t"]); a.plot(ser.year, ser.stay_rate, **S["k"])
a.set_xlim(2012.5, 2026.7); a.set_ylim(0, 100); a.set_xticks(range(2014, 2027, 2))
a.set_ylabel("Share of decisions (%)"); a.set_xlabel("Year"); a.set_title("All federations offering both regimes")
b.plot(fs.date, fs.pct_city_days_combined, **S["d"])
b.plot(fs.date, fs.pct_decisions_same_event, **S["ev"]); b.plot(fs.date, fs.pct_tested, **S["t"]); b.plot(fs.date, fs.stay_rate, **S["k"])
for d_, lab_, ha_, dx_ in [("2023-01-01", "Same day\nallowed", "right", -20), ("2024-03-13", "Same meet\nallowed", "left", 20)]:
    b.axvline(pd.Timestamp(d_), color=C_G, lw=0.7, zorder=0)
    b.text(pd.Timestamp(d_) + pd.Timedelta(days=dx_), 99, lab_, ha=ha_, va="top", color="#444444")
b.set_ylim(0, 100); b.set_xlim(pd.Timestamp("2020-12-01"), pd.Timestamp("2026-12-31"))
b.xaxis.set_major_locator(mdates.YearLocator()); b.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
b.set_ylabel("Share (%)"); b.set_xlabel("Quarter"); b.set_title("Largest federation (USPA), by quarter")
hl = [Line2D([], [], **S["ev"], label="Decisions at events offering both regimes"), Line2D([], [], **S["t"], label="Decisions in the tested regime"),
      Line2D([], [], **S["k"], label="Decisions keeping the previous regime"), Line2D([], [], **S["d"], label="City-days offering both regimes (USPA)")]
fig.legend(handles=hl, loc="upper left", ncol=2, bbox_to_anchor=(0.06, 1.0), handlelength=2.6)
letters(fig, [(a, "a"), (b, "b")]); save(fig, "fig1_opportunities")

# ---------------------------------------------------------------- Figure 3: persistence where both regimes are offered
st = pd.read_csv(OUT / "p1_stay_rates.csv"); gr = pd.read_csv(OUT / "p1_stay_gap_raw.csv").set_index("sample").raw_gap
rob = pd.read_csv(OUT / "p1_robustness.csv").set_index("check"); rn = pd.read_csv(OUT / "p1_robust_noloc.csv").iloc[0]
# Methods: fig3_persistence.pdf, fig3_persistence.png
# 1. Panel a: share of decisions keeping the previous regime, by previous regime, at events offering both regimes to the lifter's sex and at other decisions (federations that assign the regime excluded); 95% intervals clustered by lifter; the raw gap is the sum of the two shares minus 100.
# 2. Panel b: persistence gap (coefficient on the previous regime in linear probability models of competing tested) with 95% intervals clustered by lifter (by event where stated): the specification ladder on one sample, checks fixed in advance, exploratory checks and the bound with person fixed effects.
# 3. Panel c: four-meet sequence tests from the earlier stage of the project (meets in the lifter's first federation and in any federation); share of informative sequences in the persistent order with Wilson 95% intervals and the odds ratio for the last regime.
fig = plt.figure(figsize=(W, 4.35))
gs = fig.add_gridspec(2, 3, width_ratios=[0.98, 0.92, 1.25], left=0.075, right=0.935, bottom=0.085, top=0.9, wspace=0.06, hspace=0.62)
a = fig.add_subplot(gs[0, 0]); c = fig.add_subplot(gs[1, 0]); b = fig.add_subplot(gs[:, 2])
for i, (g_, lab_) in enumerate([("same-event options", "Events offering\nboth regimes"), ("other decisions", "Other\ndecisions")]):
    for prev, col, dx in [("tested", C_T, -0.19), ("untested", C_U, 0.19)]:
        r = st[(st["sample"] == g_) & (st.previous == prev)].iloc[0]
        a.bar(i + dx, r.stay_rate, width=0.36, color=col, lw=0, zorder=2)
        a.errorbar(i + dx, r.stay_rate, yerr=1.96 * r.se, fmt="none", ecolor=C_K, elinewidth=0.7, zorder=3)
        a.text(i + dx, r.stay_rate + 2.2, f"{r.stay_rate:.1f}", ha="center", va="bottom")
    a.text(i, 112, f"Raw gap {gr[g_]:.1f} pp", ha="center", va="bottom")
a.set_xticks([0, 1]); a.set_xticklabels(["Events offering\nboth regimes", "Other\ndecisions"]); a.set_xlim(-0.55, 1.55)
a.set_ylim(0, 122); a.set_yticks(range(0, 101, 20)); a.set_ylabel("Kept the previous regime (%)")
a.spines["left"].set_bounds(0, 100)
a.legend(handles=[Patch(color=C_T, label="After a tested meet"), Patch(color=C_U, label="After an untested meet")],
         loc="lower left", bbox_to_anchor=(0.0, 1.02), ncol=2, handlelength=1.0, columnspacing=1.0, borderaxespad=0)
rows = [("Specification ladder (Table 1)", None, None, "h")]
names = {"(1)": "(1) No controls", "(2)": "(2) Controls", "(3)": "(3) Plus city fixed effects", "(4)": "(4) Plus year fixed effects", "(5)": "(5) Event fixed effects"}
for r in lad.itertuples():
    rows.append((names[r.column], 100 * r.coef, 100 * r.se, "main" if r.column == "(5)" else "pre"))
rows.append(("Checks fixed in advance", None, None, "h"))
for k_, l_ in [("same city, date and federation", "Same city, date and federation"), ("single records with both regimes", "Single meet records only"),
               ("both regimes for the same sex and age band", "Both regimes in the age band"), ("including federations with forced assignment", "Forced-assignment federations"),
               ("errors clustered by event", "Errors clustered by event")]:
    rows.append((l_, 100 * rob.loc[k_, "coef"], 100 * rob.loc[k_, "se"], "pre"))
rows.append(("Exploratory checks", None, None, "h"))
for k_, l_ in [("USPA only", "Largest federation only"), ("federations other than USPA", "Other federations"), ("Tested/Open pairs only", "Events recorded as two meets")]:
    rows.append((l_, 100 * rob.loc[k_, "coef"], 100 * rob.loc[k_, "se"], "ex"))
rows.append(("Records without location added", 100 * rn.coef, 100 * rn.se, "ex"))
rows.append(("Bound, biased towards zero", None, None, "h"))
k_ = "event and person fixed effects (biased towards zero)"
rows.append(("Event and person fixed effects", 100 * rob.loc[k_, "coef"], 100 * rob.loc[k_, "se"], "bd"))
yy = np.arange(len(rows))[::-1]
b.axvline(0, color=C_G, lw=0.6, zorder=0); b.axvline(MAIN, color=C_G, lw=0.6, ls=(0, (3, 2)), zorder=0)
for (l_, e_, s_, k_), y in zip(rows, yy):
    if k_ == "h":
        continue
    if k_ == "main":
        b.axhspan(y - 0.45, y + 0.45, color=C_LG, lw=0, zorder=0)
    col = C_K if k_ in ("pre", "main", "bd") else C_G
    b.errorbar(e_, y, xerr=1.96 * s_, fmt="o", ms=4.2 if k_ == "main" else 3.6, mfc="white" if k_ == "bd" else col, mec=col, ecolor=col, elinewidth=0.9, mew=0.9)
    b.text(1.02, y, f"{e_:.1f}".replace("-", "\u2212"), transform=b.get_yaxis_transform(), ha="left", va="center", color="#333333")
b.set_yticks(yy); b.set_yticklabels([r[0] for r in rows]); b.tick_params(axis="y", length=0)
for t_, r in zip(b.get_yticklabels(), rows):
    if r[3] == "h":
        t_.set_fontweight("bold")
b.set_ylim(-0.7, len(rows) - 0.3); b.set_xlim(-15, 75); b.set_xticks(range(-10, 71, 10))
b.set_xlabel("Persistence gap (percentage points)"); b.spines["left"].set_visible(False)
b.text(1.02, len(rows) - 0.3, "pp", transform=b.get_yaxis_transform(), ha="left", va="bottom", color="#333333")
for j, (k_, lab_) in enumerate([("same", "First federation"), ("any", "Any federation")]):
    for start, col, dx in [("u", C_U, -0.14), ("t", C_T, 0.14)]:
        n_ = num(VO[f"c4_{k_}_{start}_n"]); p_ = num(VO[f"c4_{k_}_{start}_pct"]) / 100
        m_, lo_, hi_ = wilson(round(p_ * n_), n_)
        c.errorbar(j + dx, m_, yerr=[[m_ - lo_], [hi_ - m_]], fmt="o", color=col, ms=4.2, elinewidth=0.9)
    c.text(j, 31, f"OR {VO[f'c4_{k_}_or']}", ha="center", va="bottom")
c.axhline(50, color=C_G, lw=0.7, ls=(0, (3, 2)), zorder=0)
c.text(1.5, 47.5, "No pull of the last regime", ha="right", va="top", color="#444444")
c.set_xlim(-0.5, 1.5); c.set_ylim(25, 100); c.set_xticks([0, 1]); c.set_xticklabels(["First federation", "Any federation"])
c.set_ylabel("In persistent order (%)"); c.set_title("Four-meet sequences")
c.legend(handles=[Line2D([], [], marker="o", color=C_U, ls="none", ms=4.2, label="Started untested"),
                  Line2D([], [], marker="o", color=C_T, ls="none", ms=4.2, label="Started tested")], loc="upper left", ncol=1)
letters(fig, [(a, "a"), (b, "b"), (c, "c")]); save(fig, "fig3_persistence")

# ---------------------------------------------------------------- Figure 4: heterogeneity of persistence
gp = pd.read_csv(OUT / "h1_gaps.csv"); ts = pd.read_csv(OUT / "h1_tests.csv").set_index("dimension")
# Methods: fig4_heterogeneity.pdf, fig4_heterogeneity.png
# 1. Decisions of the main specification (events offering both regimes to the lifter's sex, federations that assign the regime excluded, events with two or more decisions).
# 2. Persistence gap for each group from one linear probability model per dimension with event fixed effects, the pre-set controls and the previous regime interacted with group indicators.
# 3. Bars are 95% intervals clustered by lifter; P values test equal gaps within a dimension and are Holm-adjusted across the five dimensions; the dashed line is the main estimate.
# 4. Strength is the quintile of the Dots score of the previous meet within sex and year; open markers flag groups with fewer than 200 decisions.
dims = ["sex", "age", "experience", "strength", "competitive level"]
titles = {"sex": "Sex", "age": "Age (years)", "experience": "Previous meets", "strength": "Strength quintile", "competitive level": "Championship"}
short = {"men": "Men", "women": "Women", "23 or younger": "≤23", "24 to 39": "24–39", "40 or older": "≥40", "1 previous meet": "1",
         "2 to 3": "2–3", "4 to 9": "4–9", "10 or more": "≥10", "previous meet a championship": "Yes", "other previous meet": "No"}
ORDER = {"age": ["<=23", "24-39", ">=40"], "experience": ["1", "2-3", "4-9", ">=10"], "strength": ["1", "2", "3", "4", "5"], "sex": ["M", "F"],
         "competitive level": ["other", "championship"]}
fig, ax = plt.subplots(1, 5, figsize=(W, 2.35), sharey=True, gridspec_kw=dict(width_ratios=[2, 3, 4, 5, 2], left=0.072, right=0.99, bottom=0.14, top=0.86, wspace=0.13))
for a_, dmn in zip(ax, dims):
    g = gp[gp.dimension == dmn].set_index("level").loc[ORDER[dmn]].reset_index()
    labels = [short.get(x_, x_.replace("quintile ", "")) for x_ in g.group]
    a_.axhline(MAIN, color=C_G, lw=0.6, ls=(0, (3, 2)), zorder=0)
    for xi, r in zip(range(len(g)), g.itertuples()):
        small = r.n < 200
        a_.errorbar(xi, 100 * r.gap, yerr=1.96 * 100 * r.se, fmt="o", color=C_K, mfc="white" if small else C_K, ms=4.0, elinewidth=0.9, mew=0.9)
    a_.set_xticks(range(len(g))); a_.set_xticklabels(labels); a_.set_xlim(-0.6, len(g) - 0.4); a_.set_title(titles[dmn])
    ph = ts.loc[dmn, "p_holm"]
    a_.text(0.5, 0.03, "P " + ("< 0.001" if ph < 0.001 else f"= {ph:.3f}"), transform=a_.transAxes, ha="center", va="bottom", color="#333333")
ax[0].set_ylabel("Persistence gap (percentage points)"); ax[0].set_ylim(20, 100)
for a_ in ax[1:]:
    a_.tick_params(axis="y", length=0); a_.spines["left"].set_color("#BBBBBB")
save(fig, "fig4_heterogeneity")

# ---------------------------------------------------------------- Figure 2: first choices (sorting) and the next choice by experience
co = pd.read_csv(OUT / "h2_debut_model.csv").set_index("term"); nv = pd.read_csv(OUT / "h2_novice_vs_experienced.csv"); dm = pd.read_csv(OUT / "h2_debut_means.csv")
base = num(V["debm_all_full"])
# Methods: fig2_sorting.pdf, fig2_sorting.png
# 1. Panel a: first Raw meets in the panel at events offering both regimes to the lifter's sex, outside federations that assign the regime, lifters with a single meet included.
# 2. Coefficients of a linear probability model of debuting tested on sex, age group and strength quintile at the debut, with event fixed effects and 95% intervals clustered by event; reference groups sit at zero.
# 3. Panel b: share of decisions in the tested regime at events offering both regimes, by number of previous meets in the federation and regime of the previous meet, with binomial 95% intervals; the dashed line is the share of debuts in the tested regime.
# 4. Open markers flag groups with fewer than 200 decisions (10 or more previous meets).
fig = plt.figure(figsize=(W, 2.75))
gs = fig.add_gridspec(1, 2, width_ratios=[1.0, 1.0], left=0.205, right=0.985, bottom=0.16, top=0.88, wspace=0.38)
a = fig.add_subplot(gs[0]); b = fig.add_subplot(gs[1])
rows = [("Sex", None), ("Men (reference)", "ref"), ("Women", "C(Sex, Treatment('M'))[T.F]"),
        ("Age (years)", None), ("24 to 39 (reference)", "ref"), ("23 or younger", "C(ageband, Treatment('24-39'))[T.<=23]"), ("40 or older", "C(ageband, Treatment('24-39'))[T.>=40]"),
        ("Strength quintile at debut", None), ("1, weakest (reference)", "ref"), ("2", "C(dotsq_c, Treatment('1'))[T.2]"), ("3", "C(dotsq_c, Treatment('1'))[T.3]"),
        ("4", "C(dotsq_c, Treatment('1'))[T.4]"), ("5, strongest", "C(dotsq_c, Treatment('1'))[T.5]")]
yy = np.arange(len(rows))[::-1]
a.axvline(0, color=C_G, lw=0.6, zorder=0)
for (l_, t_), y in zip(rows, yy):
    if t_ is None:
        continue
    if t_ == "ref":
        a.plot(0, y, "o", ms=4.0, mfc="white", mec=C_K, mew=0.9)
    else:
        a.errorbar(100 * co.loc[t_, "coef"], y, xerr=1.96 * 100 * co.loc[t_, "se"], fmt="o", color=C_K, ms=4.0, elinewidth=0.9)
a.set_yticks(yy); a.set_yticklabels([r[0] for r in rows]); a.tick_params(axis="y", length=0); a.spines["left"].set_visible(False)
for t_, r in zip(a.get_yticklabels(), rows):
    if r[1] is None:
        t_.set_fontweight("bold")
a.set_xlim(-36, 16); a.set_ylim(-0.7, len(rows) - 0.3)
a.set_xlabel("Difference in debuting tested (percentage points)"); a.set_title("Debuting in the tested regime")
a.text(15.5, yy[0], f"{base:.1f}% of debuts tested", ha="right", va="center", color="#333333")
grp = ["1", "2-3", "4-9", ">=10"]; xl = ["1", "2–3", "4–9", "≥10"]
for prev, col, dx in [("tested", C_T, -0.07), ("untested", C_U, 0.07)]:
    vals = [nv[nv.group == f"{g_} previous meets, last {prev}"].iloc[0] for g_ in grp]
    p_ = np.array([v.pct_tested for v in vals]) / 100; n_ = np.array([v.n for v in vals]); se_ = np.sqrt(p_ * (1 - p_) / n_)
    xs_ = np.arange(4) + dx
    b.plot(xs_, 100 * p_, color=col, lw=1.2, zorder=2)
    for x_, m_, s_, nn_ in zip(xs_, 100 * p_, 100 * 1.96 * se_, n_):
        b.errorbar(x_, m_, yerr=s_, fmt="o", color=col, mfc="white" if nn_ < 200 else col, ms=4.0, elinewidth=0.9, mew=0.9, zorder=3)
b.axhline(base, color=C_G, lw=0.7, ls=(0, (3, 2)), zorder=0)
b.text(3.45, base - 2, "Debuts", ha="right", va="top", color="#444444")
b.text(-0.3, 107, "After a tested meet", ha="left", va="top"); b.text(-0.3, 43, "After an untested meet", ha="left", va="bottom")
b.set_xticks(range(4)); b.set_xticklabels(xl); b.set_xlim(-0.4, 3.5); b.set_ylim(0, 108); b.set_yticks(range(0, 101, 20)); b.spines["left"].set_bounds(0, 100)
b.set_xlabel("Previous meets in the federation"); b.set_ylabel("Next decision in the tested regime (%)"); b.set_title("Choices after the first meet")
letters(fig, [(a, "a"), (b, "b")]); save(fig, "fig2_sorting")

# ---------------------------------------------------------------- Figure 5: competitive prospects
bins = pd.read_csv(OUT / "e1_bins.csv"); em = pd.read_csv(OUT / "e1_main.csv"); ec = pd.read_csv(OUT / "e1_complement.csv")
# Methods: fig5_expectations.pdf, fig5_expectations.png
# 1. Expected percentile, winning probability and record probability of the lifter's previous total in each regime, from the totals of other lifters of the same federation, sex, weight class and age band in the previous 730 days; differences are tested minus untested.
# 2. Panel a: decisions at events offering both regimes in tenths of the difference in expected percentile; share tested with binomial 95% intervals; the dotted line is the share over all tenths.
# 3. Panel b: change in the probability of competing tested per 10 points of each difference, with event fixed effects and the controls of Table 1 (filled) or person and year fixed effects in decisions with both regimes in the region within 30 days (open); 95% intervals clustered by lifter.
# 4. Panel c: the persistence gap of Table 1, column 5, beside the change implied by one within-event standard deviation of the differences in expected percentile and winning probability (panel b, filled estimates).
fig = plt.figure(figsize=(W, 2.5))
gs = fig.add_gridspec(1, 3, width_ratios=[1.0, 0.95, 0.95], left=0.065, right=0.985, bottom=0.2, top=0.87, wspace=0.95)
a = fig.add_subplot(gs[0]); b = fig.add_subplot(gs[1]); c = fig.add_subplot(gs[2])
p_ = bins.pct_tested / 100; se_ = np.sqrt(p_ * (1 - p_) / bins.decisions)
overall = float((bins.pct_tested * bins.decisions).sum() / bins.decisions.sum())
a.axhline(overall, color=C_G, lw=0.7, ls=(0, (1, 1.3)), zorder=0); a.axvline(0, color=C_G, lw=0.6, zorder=0)
a.errorbar(bins.d_pct, 100 * p_, yerr=1.96 * 100 * se_, fmt="o", color=C_K, ms=3.8, elinewidth=0.9)
a.set_ylim(0, 100); a.set_xlim(-25, 37)
a.text(-24, 4, "Untested\nranks higher", ha="left", va="bottom", color="#444444"); a.text(36, 4, "Tested\nranks higher", ha="right", va="bottom", color="#444444")
a.set_xlabel("Expected percentile, tested minus untested"); a.set_ylabel("Decisions in the tested regime (%)"); a.set_title("Tested share by expected rank")
names = {"pct": "Expected percentile", "win": "Winning probability", "rec": "Record probability"}
yb = np.array([2, 1, 0])
b.axvline(0, color=C_G, lw=0.6, zorder=0)
for i, m_ in enumerate(["pct", "win", "rec"]):
    r = em[em.measure == m_].iloc[0]; rc = ec[(ec.measure == m_) & (ec.fe == "Name + year")].iloc[0]
    b.errorbar(100 * r.coef, yb[i] + 0.14, xerr=1.96 * 100 * r.se, fmt="o", color=C_K, ms=3.8, elinewidth=0.9)
    b.errorbar(100 * rc.coef, yb[i] - 0.14, xerr=1.96 * 100 * rc.se, fmt="o", mfc="white", mec=C_K, ecolor=C_K, ms=3.8, elinewidth=0.9, mew=0.9)
b.set_yticks(yb); b.set_yticklabels([names[m] for m in ["pct", "win", "rec"]]); b.tick_params(axis="y", length=0); b.spines["left"].set_visible(False)
b.set_xlim(-2.5, 1.5); b.set_ylim(-0.6, 3.0); b.set_xlabel("Change per 10 points (pp)"); b.set_title("Association with the choice")
b.legend(handles=[Line2D([], [], marker="o", color=C_K, ls="none", ms=3.8, label="Same event"),
                  Line2D([], [], marker="o", mfc="white", mec=C_K, ls="none", ms=3.8, label="Same lifter")], loc="upper left", ncol=2, bbox_to_anchor=(0, 1.0))
mag = [("Previous meet tested", MAIN, C_K), ("1 s.d. expected rank", num(V["em_pct_sdev_effect"]), C_G), ("1 s.d. winning chance", num(V["em_win_sdev_effect"]), C_G)]
yc = np.array([2, 1, 0])
for (l_, v_, col), y in zip(mag, yc):
    c.barh(y, v_, height=0.55, color=col, lw=0)
    c.text(max(v_, 0) + 1.5, y, f"{v_:.1f}".replace("-", "\u2212"), ha="left", va="center")
c.axvline(0, color=C_G, lw=0.6, zorder=0)
c.set_yticks(yc); c.set_yticklabels([m[0] for m in mag]); c.tick_params(axis="y", length=0); c.spines["left"].set_visible(False)
c.set_xlim(-3, 70); c.set_ylim(-0.6, 2.6); c.set_xlabel("Change in competing tested (pp)"); c.set_title("Sizes compared")
letters(fig, [(a, "a"), (b, "b"), (c, "c")]); save(fig, "fig5_expectations")

# ---------------------------------------------------------------- Figure 6: combined events reaching a lifter's venue
es = pd.read_csv(OUT / "r1_event_study.csv")
# Methods: fig6_rules.pdf, fig6_rules.png
# 1. Stacked event study around each city's first day with entries of both USPA regimes from 2023 (72 cities with a full year of follow-up and at least one comparison city).
# 2. Treated: main-sample lifters whose last USPA meet in the previous 365 days was in that city; comparison: lifters whose last meet was in a city without such a day until a year later.
# 3. Outcomes per half-year: competing in the regime opposite to the last meet before that day, competing at all, competing tested and competing untested; person-by-stack and half-year-by-stack fixed effects, the half-year before the first combined day as reference.
# 4. Coefficients in percentage points with 95% intervals clustered by city; the text in panel a gives the mean of the two half-years after, with its interval.
fig = plt.figure(figsize=(W, 2.45))
gs = fig.add_gridspec(1, 4, width_ratios=[1.45, 1, 1, 1], left=0.07, right=0.99, bottom=0.2, top=0.84, wspace=0.32)
a = fig.add_subplot(gs[0]); bs = [fig.add_subplot(gs[k]) for k in (1, 2, 3)]
for bb_ in bs[1:]:
    bb_.sharey(bs[0])


def es_panel(ax_, outcome, col, ylim):
    r = es[es.outcome == outcome].sort_values("rel")
    x_ = list(r.rel) + [-1]; y_ = list(100 * r.coef) + [0.0]; e_ = list(1.96 * 100 * r.se) + [0.0]
    o = np.argsort(x_); x_, y_, e_ = np.array(x_)[o], np.array(y_)[o], np.array(e_)[o]
    ax_.axvspan(-0.5, 1.5, color=C_LG, lw=0, zorder=0); ax_.axhline(0, color=C_G, lw=0.6, zorder=0)
    ax_.plot(x_, y_, color=col, lw=0.9, zorder=2)
    for xx_, yv_, ee_ in zip(x_, y_, e_):
        if xx_ == -1:
            ax_.plot(xx_, yv_, "o", ms=4.0, mfc="white", mec=col, mew=0.9, zorder=3)
        else:
            ax_.errorbar(xx_, yv_, yerr=ee_, fmt="o", color=col, ms=4.0, elinewidth=0.9, zorder=3)
    ax_.set_xticks([-2, -1, 0, 1]); ax_.set_xticklabels(["−2", "−1", "0", "1"]); ax_.set_xlim(-2.5, 1.5); ax_.set_ylim(*ylim)


es_panel(a, "switch", C_K, (-6, 9))
a.set_title("Competes in the other regime"); a.set_ylabel("Difference from comparison (pp)"); a.set_xlabel("Half-years since the first combined day")
a.text(-2.4, 8.8, f"Mean of the two half-years after\n{V['ru_switch']} pp (95% CI {V['ru_switch_lo']} to {V['ru_switch_hi']})", ha="left", va="top", color="#333333")
for ax_, (o_, col, t_) in zip(bs, [("compete", C_K, "Competes"), ("tested", C_T, "Competes tested"), ("untested", C_U, "Competes untested")]):
    es_panel(ax_, o_, col, (-40, 50)); ax_.set_title(t_)
bs[0].set_ylabel("Difference (pp)")
for ax_ in bs[1:]:
    ax_.tick_params(axis="y", labelleft=False)
fig.text((bs[0].get_position().x0 + bs[2].get_position().x1) / 2, 0.035, "Half-years since the first combined day", ha="center", va="bottom")
letters(fig, [(a, "a"), (bs[0], "b"), (bs[1], "c"), (bs[2], "d")]); save(fig, "fig6_rules")

if __name__ == "__main__":
    plt.close("all")
