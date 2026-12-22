* 05_robustness.do - robustness of the main static specification (Table 2, column 4); Table 4
* Inputs: data/derived/panel_raw.dta, data/derived/opl_entries.dta
* Output: output_stata/robustness.csv
* Each row changes one element of the main specification:
*  (a) meet-federation fixed effects
*  (b) lifters whose Raw history since 2010 is in a single federation
*  (c) lifter-specific linear trends in years since the lifter's first panel meet
*  (d) excluding lifters who switch and later return to their initial regime
*  (e) log total
*  (f) excluding names with more than one sex or an implied birth year that varies by more than two years
*  (g) meets from 2015 onward
*  (h) age class filled with the birth-year class when missing
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

* ---- names with inconsistent sex or birth year (whole release, valid entries)
use Name Sex Age Date valid_total using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total
gen double by = year(Date) - Age if !missing(Age)
bysort Name Sex: gen byte _fs = _n == 1 & Sex != ""
bysort Name: egen int nsex = total(_fs)
bysort Name: egen double bymax = max(by)
bysort Name: egen double bymin = min(by)
by Name: keep if _n == 1
gen byte inconsistent_name = nsex > 1 | (bymax - bymin > 2 & !missing(bymax))
keep Name inconsistent_name
tempfile bad
save `bad'

* ---- birth-year class of the Raw entry at each meet
use Name meet_id Equipment BirthYearClass valid_total _row using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total & Equipment == "Raw" & BirthYearClass != ""
sort Name meet_id _row
by Name meet_id: keep if _n == 1
keep Name meet_id BirthYearClass
tempfile byc
save `byc'

* ---- panel
use "$ROOT/data/derived/panel_raw.dta", clear
bysort Name: egen double _d0 = min(Date)
gen double t = (Date - _d0) / 365.25
gen double log_total = ln(TotalKg)
bysort Name Federation: gen byte _nf = _n == 1
bysort Name: egen int nfed = total(_nf)
gen byte single_fed = nfed == 1
merge m:1 Name using `bad', keep(master match) nogenerate
replace inconsistent_name = 0 if missing(inconsistent_name)
merge 1:1 Name meet_id using `byc', keep(master match) nogenerate
gen str20 age_class_filled = age_class
replace age_class_filled = "BYC " + BirthYearClass if age_class == "" & BirthYearClass != ""
egen long lid = group(Name)
egen int fid = group(Federation)
foreach v in age_class age_class_filled exp_bin gap_bin Sex {
    egen int c_`v' = group(`v')
}
local ctrl i.c_age_class i.c_exp_bin i.c_gap_bin i.c_Sex
tempfile p
save `p'

tempname h
postfile `h' str60 check double(coef se pvalue n lifters lifters_T_and_U) using "$ROOT/output_stata/_rob.dta", replace
foreach r in main a b c d e f g h {
    use `p', clear
    if "`r'" != "h" keep if age_class != ""
    else keep if age_class_filled != ""
    local y TotalKg
    local fe lid year
    local cc `ctrl'
    if "`r'" == "main" local lab "Main (column 4)"
    if "`r'" == "a" {
        local lab "(a) Meet-federation FE"
        local fe lid year fid
    }
    if "`r'" == "b" {
        local lab "(b) Single-federation histories"
        keep if single_fed
    }
    if "`r'" == "c" {
        local lab "(c) Lifter-specific linear trends"
        local fe lid##c.t year
    }
    if "`r'" == "d" {
        local lab "(d) Excluding returners"
        keep if missing(n_changes) | n_changes < 2
    }
    if "`r'" == "e" {
        local lab "(e) log(total)"
        local y log_total
    }
    if "`r'" == "f" {
        local lab "(f) Consistent names only"
        keep if !inconsistent_name
    }
    if "`r'" == "g" {
        local lab "(g) 2015 onward"
        keep if year >= 2015
    }
    if "`r'" == "h" {
        local lab "(h) Age class filled with BirthYearClass"
        local cc i.c_age_class_filled i.c_exp_bin i.c_gap_bin i.c_Sex
    }
    * singletons are kept so that N is the same as in the ladder; with lifter-specific trends they are dropped
    * because they cannot identify a slope (the coefficient is unaffected), and N reports the whole sample
    local ks keepsingletons
    if "`r'" == "c" local ks
    reghdfe `y' untested `cc', absorb(`fe') vce(cluster lid) `ks'
    local b = _b[untested]
    local s = _se[untested]
    local pv = 2 * ttail(e(df_r), abs(`b' / `s'))
    local N = _N
    bysort lid: gen byte _f = _n == 1
    count if _f
    local L = r(N)
    bysort lid: egen byte _mn = min(untested)
    bysort lid: egen byte _mx = max(untested)
    count if _f & _mn != _mx
    local B = r(N)
    post `h' ("`lab'") (`b') (`s') (`pv') (`N') (`L') (`B')
}
postclose `h'
use "$ROOT/output_stata/_rob.dta", clear
erase "$ROOT/output_stata/_rob.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/robustness.csv", replace
