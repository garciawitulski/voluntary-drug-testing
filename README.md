# Sorting and persistence under voluntary regulation

Christian García-Witulski · Pontificia Universidad Católica Argentina

[Main analysis](persistence/code) · [Additional analyses](code) · [Data](data/source) · [Table 1](persistence/paper/tables/t1_ladder.tex)

## Main analysis

Install the packages in R (tested with R 4.6.1).

```r
install.packages(c("data.table", "fixest", "DBI", "duckdb"))
```

From the repository root, run

```sh
Rscript run.R main
```

This builds the panel, estimates the models and checks the results against [38 reference files](persistence/output). The estimates go to `work/results/`, Table 1 to `work/persistence/tables/t1_ladder.tex` and the comparison to `work/audit.csv`. To repeat the comparison, run `Rscript run.R check`.

## Additional analyses and figures

Install these extra packages in R.

```r
install.packages(c("Matrix", "MASS", "dplyr", "readr", "lmtest", "sandwich", "ggplot2", "patchwork"))
```

Run both commands in order from the repository root.

```sh
Rscript run.R all
Rscript run.R figures
```

The full run includes the main analysis, simulations, performance models, predictions, event studies and 999 bootstrap samples. Allow several gigabytes of disk space. Figures go to `work/persistence/figures/` and `work/figures/`.

Bootstrap samples and fitted prediction trees can differ from the [archived results](output). See `work/audit_stage1.csv` for differences. The [comparison script](code/07_compare.R) specifies the tolerances. The [event study code](code/did) includes the source and adaptations of DIDmultiplegtDYN 2.2.0.

## Data

The [OpenPowerlifting release of 28 November 2026](https://openpowerlifting.gitlab.io/opl-csv/bulk-csv.html) supplies the Raw competition records from January 2010 through 22 November 2026. The three Parquet files cover lifter histories, individual entries and meets. Anonymous identifiers link lifters across meets.

Testing status refers to the division entered. It cannot establish whether an individual was tested or used a prohibited substance.

Keep `work/` private because it contains individual records. Set `PIC_WORK` to change its location.
