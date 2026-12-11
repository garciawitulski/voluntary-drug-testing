# Voluntary drug testing: replication package

Code and data for *Self-selection on anticipated gains under voluntary regulation*, by Christian García-Witulski (Facultad de Ciencias Económicas, Pontificia Universidad Católica Argentina).

The study follows powerlifters whose federations offer both drug-tested and untested competition. It measures how persistent their choice between the two regimes is, separates the part of each result that the lifter's declared opening attempts anticipated from the part revealed on the day, relates both parts to the next choice, evaluates how well that choice can be predicted out of sample and decomposes the growth of tested competition. Every number, table and figure is rebuilt from the public competition records of OpenPowerlifting.

## Contents

| Folder | What it holds |
|---|---|
| `code/` | Scripts, numbered in the order in which they run (`run_all.sh` runs them all). Comments and output labels are in Spanish. |
| `data/source/` | The extract of OpenPowerlifting used in the analysis (see below). The scripts write the analysis panels (`data/base_panel.parquet`, `data/pairs.parquet`) next to it. |
| `output/` | Estimates and intermediate results as CSV files. The analysis samples (`output/samples/`) and the bootstrap replications (`output/boot_reps.parquet`) are rebuilt by the scripts and are not tracked. |
| `figures/` | Figures 1 to 6 (PDF and PNG). |
| `paper/` | Every number cited in the text (`values.json`), the supplementary tables in LaTeX (`tables/`) and the numbering of supplementary tables and notes that `22_tables_si.py` reads (`si_numbers.json`). |

## Data source

OpenPowerlifting (https://www.openpowerlifting.org) publishes the results of powerlifting competitions as a bulk file (https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html). The analysis used the release of 28 November 2026, which the bulk file replaces at each update, so the repository carries the extract used, with results up to 22 November 2026:

* `panel_raw.parquet`: one Raw (unequipped) entry per lifter and meet from 1 January 2010, the entry with the highest total, with sex, federation, date, body weight, age, best lifts, total, Dots score, numbers of attempts and failed attempts, the position of the meet in the lifter's sequence of Raw meets (`k`) and whether the division was untested (`untested`).
* `entries.parquet`: every Raw entry, with the nine attempts, division, place, testing status and flags for valid totals, disqualifications and guest lifters.
* `meets.parquet`: country, state, host city and name of each meet, with its numbers of tested and untested entries.

Each lifter's name is replaced by an anonymous key (`L0000001`, `L0000002`, ... in the alphabetical order of the names), which plays the role of the name in the analysis. Because the keys keep the order of the names, rerunning the analysis with the keys reproduces the results obtained with the names.

## Running the code

From the root of this repository:

```
bash run_all.sh            # all steps, in order
bash run_all.sh 09 15      # selected steps, by the number that opens each script name
```

`run_all.sh` sets `PIC_ROOT`, the variable that every script uses to find its inputs, to the root of the repository, and calls `python3` and `Rscript` (set `PYTHON` or `RSCRIPT` to use others). The results were produced with Python 3.13 (pandas 3.0.5, NumPy 2.5.3, SciPy 1.18.1, scikit-learn 1.9.1, pyarrow 26.0.1, polars 2.2.0 and py-did-multiplegt-dyn 0.2.0) and R 4.4.3 (fixest 0.14.2, dplyr 1.2.1, readr 2.2.0, ggplot2 4.0.5 and patchwork 1.3.2). A full run takes about seven minutes on a machine with two cores, about four of them in the bootstrap of `09_bootstrap.py` (999 replications).

## Privacy

The analysis links competition records by name within the public source in order to follow each lifter over time. No file in this repository contains lifters' names, and all results are reported in aggregate.
