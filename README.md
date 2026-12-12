# Sorting and persistence under voluntary regulation

Christian García-Witulski  
Pontificia Universidad Católica Argentina and Universidad Espíritu Santo

When a powerlifting meet offers both drug-tested and untested divisions, how often do lifters choose the same regime as at their previous meet? The paper follows lifters across competitions and compares those facing the same choice at the same event. It also examines how lifters sort into divisions at their first meet and how participation changes when a venue begins to offer both regimes.

## Replication

Download the repository and run the following command from its root directory.

```sh
Rscript run.R main
```

This builds the panel, estimates the models in Table 1 and runs the analyses of sorting, persistence, competitive prospects and the USPA rule changes. The estimates go to `work/results/` and the LaTeX table to `work/persistence/tables/t1_ladder.tex`.

The last column of Table 1 uses 11,626 decisions by 8,043 lifters at 1,403 events. The coefficient on a tested entry at the previous meet is 57.36 percentage points, with a standard error of 0.98 clustered by lifter.

| Command | Coverage |
| --- | --- |
| `Rscript run.R main` | Main analysis, Table 1 and comparison with the 38 archived results files |
| `Rscript run.R all` | Main analysis plus the sequence tests, simulations, performance models, bootstrap, predictions and event studies |
| `Rscript run.R figures` | Draw both sets of figures after the full run |
| `Rscript run.R check` | Compare an existing run with the archived estimates |

The full run includes 999 bootstrap samples drawn by lifter. It requires several gigabytes of working space. Set `PIC_WORK` to use a different working directory. The scripts leave the archived results unchanged.

## Software

The analysis was tested with R 4.6.1. To install missing packages, run the following in R.

```r
packages <- c("data.table", "DBI", "duckdb", "fixest", "Matrix", "MASS",
              "dplyr", "readr", "lmtest", "sandwich", "ggplot2", "patchwork")
install.packages(setdiff(packages, rownames(installed.packages())))
```

The event study uses routines from DIDmultiplegtDYN 2.2.0. The source, attribution and changes to panel handling are in `code/did/`.

## Data

The three files in `data/source/` come from the [OpenPowerlifting bulk release](https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html) of 28 November 2026. The panel covers Raw competitions from January 2010 through 22 November 2026. Anonymous identifiers link each lifter's results across meets.

- `panel_raw.parquet` contains one observation per lifter and meet, retaining the highest valid Raw total.
- `entries.parquet` contains the individual attempts, division, placing and entry status.
- `meets.parquet` records meet dates, locations and participation by regime.

Testing status describes the division entered. It does not establish whether a particular lifter was tested or used a prohibited substance.

## Files and checks

The main analyses are in `persistence/code/`. The shared panel and additional analyses are in `code/`. In each part of the repository, `output/` holds the estimates used in the paper, `figures/` holds the published-format plots, and `paper/` contains the LaTeX tables and the values cited in the text. Supplementary table layouts and the JSON files are archived separately from the R calculations.

The main analysis reproduces all 4,353 entries in the 38 reference files at the stated numerical tolerance. The comparison checks labels and designated counts exactly. For continuous values it allows an absolute difference of 10⁻⁸ plus 10⁻⁸ times the absolute reference value.

The 43 additional results files include simulations, bootstrap intervals and out-of-sample predictions. R draws its own random samples with seed 20261211. Resampling results therefore vary from the archived estimates. The histogram gradient boosting model can also choose different splits and stopping points. The comparison writes differences by column to `work/audit.csv` and `work/audit_stage1.csv`. The figure scripts use the new estimates and may differ in layout from the archived plots.
