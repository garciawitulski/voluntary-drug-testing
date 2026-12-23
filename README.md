# Maximal Strength and Selection under Voluntary Drug Testing: Evidence from Powerlifting

Christian García-Witulski · Pontificia Universidad Católica Argentina

Replication files for the article. [Stata analysis](stata) · [R analysis](code) · [Lifters who start under testing and sensitivity analyses](selection) · [Figures](R) · [Archived estimates](output_stata) · [Data](data/source)

## Contents

| Folder | What it holds |
| --- | --- |
| [`stata/`](stata) | Main analysis in Stata: data construction, static specifications, event studies, robustness, sanctioned lifters, opening attempts, events with both regimes and destinations after the switch. |
| [`code/`](code), `run.R` | R analysis of the choices after the first untested meet: components of the gain with the bootstrap by lifter, sequence tests, the dynamic logit model, its simulations and spells. |
| [`selection/`](selection) | R steps that read the release: who opts out among lifters who start under testing, the entries disqualified for doping and the sensitivity analyses of the event studies, with their archived estimates in `selection/output/`. |
| [`R/`](R) | Figures drawn from the archived estimates. |
| [`output_stata/`](output_stata), [`output/`](output) | Archived estimates of the Stata and R steps, one CSV file per analysis. |
| [`data/source/`](data/source) | Parquet files built from the OpenPowerlifting release, read by the R steps. |
| [`persistence/`](persistence) | A related analysis of regime choice that the article does not report. |

## Stata analysis

The analysis runs in Stata 15 or later. Save the [OpenPowerlifting release of 28 November 2026](https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html) as `data/raw/openpowerlifting-latest.zip`, set the working directory to the repository folder and run

```stata
do stata/00_setup.do
do stata/00_master.do
```

`00_setup.do` installs the user-written packages (`ftools`, `reghdfe`, `did_multiplegt_dyn`, `eventstudyinteract`, `avar`, `estout`, `gtools` and `honestdid`). `00_master.do` runs every step in order. Each step writes its log to `logs_stata/` and its estimates to `output_stata/`, and `16_tables.do` writes the tables from those files to `paper/tables/`. To run one step, define the global `ROOT` as the repository folder and run `do stata/run_step.do 04_ladder`.

## R analysis

Install the packages in R (tested with R 4.6.1).

```r
install.packages(c("data.table", "fixest", "DBI", "duckdb", "Matrix", "MASS", "dplyr", "readr", "lmtest", "sandwich", "ggplot2", "patchwork"))
```

From the repository folder, run

```sh
Rscript run.R all
```

This builds the panel from the Parquet files, estimates the models and compares the results with the [archived estimates](output). The run includes simulations, 999 bootstrap samples and the related analysis in `persistence/`, so allow several gigabytes of disk space. The estimates go to `work/results/` and the comparison to `work/audit.csv` and `work/audit_stage1.csv`. Bootstrap samples and fitted prediction trees can differ from the archived results, and the [comparison script](code/07_compare.R) specifies the tolerances. The [event study code](code/did) includes the source and adaptations of DIDmultiplegtDYN 2.2.0.

## Lifters who start under testing

With the release saved as `data/raw/openpowerlifting-latest.zip`, run from the repository folder

```sh
Rscript selection/01_who_opts_out.R
Rscript selection/02_dd_entries.R
Rscript selection/compare.R
```

The steps need the package `data.table`. Each one reads the release, checks that it reproduces the counts of `output_stata/build_counts.csv` and writes its estimates to `selection/work/`. `01_who_opts_out.R` also checks the counts of the Raw panel in `output_stata/panel_counts.csv`. `compare.R` reports the largest difference from the archived estimates in `selection/output/`.

## Sensitivity analyses

With the release in the same place, run from the repository folder

```sh
Rscript selection/03_replicate.R
Rscript selection/04_sensitivity.R
Rscript selection/compare.R
```

`03_replicate.R` estimates in R the main event study, the event study by type of switch event and the within-event contrast, and writes each estimate next to the Stata value. `04_sensitivity.R` estimates the main results without the federations that can assign the regime by status, with a stricter definition of events with both regimes and among comparable switchers, and the share of the rise that the openers reflect. Its four parts can be run one at a time, for example `Rscript selection/04_sensitivity.R a`. The steps need the packages `data.table`, `fixest`, `dplyr`, `MASS`, `lmtest` and `sandwich`, and they use the [event study code](code/did) of the R analysis. Each event study needs about 6 GB of memory, and the two steps take about two hours on two cores. The point estimates of the event studies equal the Stata estimates, and their standard errors differ from the Stata ones by up to 5.2%. The static comparison of part a is the specification of Table 2, column 4, on the same 940,516 lifter-meets.

## Figures

The figures need the packages `ggplot2`, `dplyr`, `readr`, `tidyr`, `patchwork`, `scales`, `ragg` and `viridisLite`, and the map also needs `sf` and `rnaturalearth`. From the repository folder, run

```sh
Rscript R/figures.R
Rscript R/fig_map.R
PLD_ROOT=. PIC_ROOT=. Rscript R/figures_v3.R
Rscript R/fig_starters.R
```

`figures.R` and `fig_map.R` read `output_stata/` and write to `output_stata/figures/`. `figures_v3.R` reads `output/` and writes to `output_stata/figures_v3/`. `fig_starters.R` reads `selection/output/` and writes to `selection/figures/`. The map reads `2023_Gaz_place_national.zip` and `cb_2024_us_state_500k.zip`, both from the U.S. Census Bureau, in `data/raw/geo/`.

## Tables and figures of the article

| Article | Code |
| --- | --- |
| Table 1 | `stata/08_descriptives.do` |
| Table 2 and Appendix Table C.5 | `stata/04_ladder.do`, `stata/05_robustness.do` |
| Table 3, Figure 2 and Appendix Tables C.7 and C.8 | `selection/01_who_opts_out.R`, `R/fig_starters.R` |
| Table 4, Figure 3 and Appendix Table C.1 | `stata/06_event_study.do`, `stata/06b_sun_abraham.do` |
| Tables 5 and 6 and Appendix Tables C.16 to C.18 | `stata/19b_events.do`, `stata/19d_reconcile.do`, `stata/19e_checks.do` |
| Tables 7 and 8, Figures 6 and 7 and Appendix Tables C.30 to C.36 | `code/` in R, `R/figures_v3.R` |
| Figure 1 | `stata/17_figdata.do` |
| Figure 4, Appendix Tables C.2, C.6, C.13 and C.15 and Appendix Figures C.1 and C.3 | `stata/07_extensions.do` |
| Figure 5 and Appendix Table C.27 | `stata/19c_destinations.do` |
| Appendix Tables A.1 to A.3 and Appendix Figure A.1 | `stata/02_switchers.do` |
| Entries disqualified for doping in Appendix A.7 | `selection/02_dd_entries.R` |
| Appendix Figure A.2 | `stata/18_mapdata.do`, `R/fig_map.R` |
| Appendix Tables C.3 and C.9 | `stata/19a_eligibility.do`, `stata/19f_main_followup.do` |
| Appendix Table C.4 | `selection/04_sensitivity.R`, part a |
| Appendix Table C.10 | `stata/15_referee.do` |
| Appendix Tables C.11 and C.12 and Appendix Figure C.2 | `stata/09_es_robustness.do`, `stata/10_honestdid.do`, `stata/10b_sign_check.do` |
| Appendix Table C.14 | `stata/14_magnitude.do` |
| Appendix Tables C.19 to C.21 | `selection/04_sensitivity.R`, part c, with rows from parts a and b in Table C.21 |
| Appendix Table C.22 | `selection/04_sensitivity.R`, part b |
| Appendix Table C.23 and Appendix Figure C.4 | `stata/12_attempts.do` |
| Appendix Table C.24 | `selection/04_sensitivity.R`, part d |
| Appendix Tables C.25 and C.26 and Appendix Figure C.5 | `stata/11_sanctioned.do` |
| Appendix Tables C.28 and C.29 | `stata/13_sorting.do` |

## Data

The [OpenPowerlifting release of 28 November 2026](https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html) supplies the Raw competition records from January 2010 through 22 November 2026. The Stata steps and the R steps in `selection/` read the release itself. The three Parquet files in `data/source/` cover lifter histories, individual entries and meets, and anonymous identifiers link lifters across meets.

Testing status refers to the division entered. It cannot establish whether an individual was tested or used a prohibited substance.

Keep `work/`, `data/derived/` and `logs_stata/` private because they contain individual records. Set `PIC_WORK` to change the location of `work/`.
