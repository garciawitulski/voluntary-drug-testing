# 23_power.py - calculo de potencia para el experimento complementario propuesto (no realizado)
# Entrada: output/sample_counts.csv (tasa base observada de permanencia tras el primer torneo sin controles)
# Salidas: output/power_experiment.csv y paper/tables/st_power.tex
# Comparacion de dos proporciones con aproximacion normal, prueba bilateral al 5%: participantes por brazo para detectar
# una diferencia en la probabilidad de permanecer en el regimen sin monitoreo entre dos condiciones asignadas al azar, y
# participantes por celda para detectar una interaccion del mismo tamanio en un diseno de 2 x 2 (eleccion libre o
# asignada por signo de la sorpresa). La tasa base es la proporcion que sigue sin controles entre quienes vuelven a
# competir tras el primer torneo sin controles.
import pandas as pd, numpy as np, os
from scipy.stats import norm
N = os.environ["PIC_ROOT"]
p0 = pd.read_csv(f"{N}/output/sample_counts.csv").set_index("muestra").loc["d1_tu", "pct_stay"] / 100
rows = []
for d in [0.05, 0.075, 0.10, 0.15]:
    for pw in [0.80, 0.90]:
        z = norm.ppf(0.975) + norm.ppf(pw); p1 = p0 + d
        n2 = z ** 2 * (p0 * (1 - p0) + p1 * (1 - p1)) / d ** 2                       # dos brazos
        nint = z ** 2 * (2 * p0 * (1 - p0) + p1 * (1 - p1) + p0 * (1 - p0)) / d ** 2   # interaccion: tres celdas en la base y una con efecto
        rows.append(dict(diferencia_pp=100 * d, potencia=pw, tasa_base=100 * p0, por_brazo=int(np.ceil(n2)), por_celda_interaccion=int(np.ceil(nint))))
o = pd.DataFrame(rows); o.to_csv(f"{N}/output/power_experiment.csv", index=False)
L = ["\\begin{table}[!ht]", "\\caption{\\textbf{Sample sizes for the proposed experiment.}}\\label{st:power}", "\\footnotesize", "\\begin{tabular}{@{}ccccc@{}}", "\\toprule",
     "\\makecell{Difference in the probability\\\\of staying (percentage points)} & Power & \\makecell{Participants per arm,\\\\two conditions} & \\makecell{Participants per cell,\\\\2 $\\times$ 2 interaction} & \\makecell{Total,\\\\2 $\\times$ 2 design} \\\\", "\\midrule"]
for r in o.itertuples(): L.append(f"{r.diferencia_pp:g} & {r.potencia:.2f} & {r.por_brazo:,} & {r.por_celda_interaccion:,} & {4 * r.por_celda_interaccion:,} \\\\")
L += ["\\bottomrule", "\\end{tabular}", "", f"\\vspace{{0.4em}}\\noindent Notes: Two-sided tests at the 5\\% level with the normal approximation for two proportions and a base rate of {100 * p0:.1f}\\%, the share of lifters who stayed untested among those who competed again after a first untested meet. The interaction contrast compares the effect of a favourable surprise under free and under assigned choice.", "\\end{table}", "\\clearpage"]
os.makedirs(f"{N}/paper/tables", exist_ok=True); open(f"{N}/paper/tables/st_power.tex", "w", encoding="utf-8").write("\n".join(L) + "\n")
print(o.to_string(index=False))
