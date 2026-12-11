# Voluntary drug testing: replication package

Code and data for *Sorting and persistence under voluntary regulation*, by Christian García-Witulski (Facultad de Ciencias Económicas, Pontificia Universidad Católica Argentina; Facultad de Emprendimiento, Negocios y Economía, Universidad Espíritu Santo).

The study follows powerlifters whose federations offer both drug-tested and untested competition. It describes who chooses each regime at a first meet, measures how persistent the choice is where both regimes are offered at the same event, separates a pull of the last regime from stable differences between lifters, relates choices to the competitive prospects of each regime and follows the arrival of combined tested and untested events at the venues of the largest federation. Every number, table and figure is rebuilt from the public competition records of OpenPowerlifting.

The repository holds two pipelines. The one at the root (`code/`) builds the panel of lifters and meets that both use and runs the analyses of the first stage of the project, which the paper reports without re-estimating them: the four-meet sequence tests, the dynamic logit model, the decomposition of performance into anticipated and unexpected parts, the decomposition of the growth of tested competition and the out-of-sample prediction of the next choice. The one in `persistence/` runs the analyses of the paper itself.

## Contents

| Folder | What it holds |
|---|---|
| `code/` | Scripts of the first stage, numbered in the order in which they run (`run_all.sh` runs them all). Comments and output labels are in Spanish. |
| `data/source/` | The extract of OpenPowerlifting used in the analysis (see below). The scripts write the analysis panels (`data/base_panel.parquet`, `data/pairs.parquet`) next to it. |
| `output/` | Estimates and intermediate results of the first stage as CSV files. The analysis samples (`output/samples/`) and the bootstrap replications (`output/boot_reps.parquet`) are rebuilt by the scripts and are not tracked. |
| `figures/` | Figures of the first stage (PDF and PNG). |
| `paper/` | Every number of the first stage that the paper cites (`values.json`), the supplementary tables of the first stage in LaTeX (`tables/`) and the numbering that `22_tables_si.py` reads (`si_numbers.json`). |
| `persistence/code/` | Scripts of the paper's analysis, numbered in the order in which they run (`persistence/run_all.sh` runs them all): decisions and events (`p01`), persistence and its checks (`p02`, `p03`), heterogeneity and debuts (`p04`), competitive prospects (`p05`), rule changes of the largest federation (`p06`), tables (`p07`), cited numbers (`p08`) and figures (`p09`). Comments name the section of the pre-specification (Supplementary Note 1 of the paper) behind each analysis and mark as exploratory the checks added after the results were seen. |
| `persistence/output/` | Estimates of the paper's analysis as CSV files. The decision, debut and event files (`persistence/data/`) are rebuilt by `p01_decisions.py` and are not tracked. |
| `persistence/figures/` | Figures 1 to 6 of the paper, as vector PDF files and as PNG files at 600 dpi (`png/`). |
| `persistence/paper/` | Every number of the paper's analysis that the text cites (`values.json`) and Table 1 and the supplementary tables in LaTeX (`tables/`). |

## Data source

OpenPowerlifting (https://www.openpowerlifting.org) publishes the results of powerlifting competitions as a bulk file (https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html). The analysis used the release of 28 November 2026, which the bulk file replaces at each update, so the repository carries the extract used, with results up to 22 November 2026:

* `panel_raw.parquet`: one Raw (unequipped) entry per lifter and meet from 1 January 2010, the entry with the highest total, with sex, federation, date, body weight, age, best lifts, total, Dots score, numbers of attempts and failed attempts, the position of the meet in the lifter's sequence of Raw meets (`k`) and whether the division was untested (`untested`).
* `entries.parquet`: every Raw entry, with the nine attempts, division, place, testing status and flags for valid totals, disqualifications and guest lifters.
* `meets.parquet`: country, state, host city and name of each meet, with its numbers of tested and untested entries.

Each lifter's name is replaced by an anonymous key (`L0000001`, `L0000002`, ... in the alphabetical order of the names), which plays the role of the name in the analysis. Because the keys keep the order of the names, rerunning the analysis with the keys reproduces the results obtained with the names.

## Running the code

From the root of this repository:

```
bash run_all.sh                       # both pipelines, in order
bash run_all.sh 09 15                 # selected steps of the first stage, by the number that opens each script name
bash persistence/run_all.sh           # the paper's analysis, once step 01 has written data/base_panel.parquet
bash persistence/run_all.sh p05 p08   # selected steps of the paper's analysis
```

`run_all.sh` sets `PIC_ROOT`, the variable that every script uses to find its inputs, to the root of the repository, and calls `python3` and `Rscript` (set `PYTHON` or `RSCRIPT` to use others); `persistence/run_all.sh` also sets `PERSISTENCE_ROOT` to its own folder. The first stage was produced with Python 3.13 (pandas 3.0.5, NumPy 2.5.3, SciPy 1.18.1, scikit-learn 1.9.1, pyarrow 26.0.1, polars 2.2.0 and py-did-multiplegt-dyn 0.2.0) and R 4.4.3 (fixest 0.14.2, dplyr 1.2.1, readr 2.2.0, ggplot2 4.0.5 and patchwork 1.3.2), and the paper's analysis with Python 3.13.18 (pandas 3.0.5, NumPy 2.5.3, SciPy 1.18.1, pyfixest 0.70.1, pyarrow 26.0.1 and matplotlib 3.11.2). A full run of the first stage takes about seven minutes on a machine with two cores, about four of them in the bootstrap of `09_bootstrap.py` (999 replications), and the paper's analysis adds about a minute and a half. The figures use an Arial-compatible font (Arial, Helvetica or Liberation Sans, whichever is installed; `FIG_FONT_DIR` can point to a folder of `.ttf` files) and fall back to DejaVu Sans, which changes their lettering but not their content.

## Privacy

The analysis links competition records by name within the public source in order to follow each lifter over time. No file in this repository contains lifters' names, and all results are reported in aggregate.
