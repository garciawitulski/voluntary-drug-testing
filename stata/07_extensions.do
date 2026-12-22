* 07_extensions.do - heterogeneity, other outcomes, lifter-specific trends and static secondary outcomes
* Input : data/derived/panel_raw.dta
* Output: output_stata/extensions_dcdh.csv    event-study runs (main specification of Table 3, column 5)
*         output_stata/extensions_static.csv  main static specification (Table 2, column 4) for other outcomes
* Heterogeneity groups use characteristics fixed before the switch: sex; age at the lifter's first panel meet
* (<24, 24-39, 40+); tercile of Dots points at that meet within sex.
* Usage: do 07_extensions.do  (runs every analysis)
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/extensions_dcdh.csv"
capture erase "`F'"

use "$ROOT/data/derived/panel_raw.dta", clear
gen double log_total = ln(TotalKg)
pld_main
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
gen byte _swUT = switch_dir == "U->T"
gen byte _preUT = _swUT & event_time < 0
* characteristics at the first meet in the sample
sort gid k
by gid: gen double age0 = Age[1]
by gid: gen double dots0 = Dots[1]
gen str5 age_entry = cond(missing(age0), "", cond(age0 <= 23.99, "<24", cond(age0 <= 39.99, "24-39", "40+")))
gen byte _f = 0
by gid: replace _f = 1 if _n == 1
gen byte dots_t3 = .
foreach s in M F {
    xtile _t = dots0 if _f & Sex == "`s'", nquantiles(3)
    replace dots_t3 = _t if _f & Sex == "`s'"
    drop _t
}
bysort gid (dots_t3): replace dots_t3 = dots_t3[1]
gen str4 dots_entry_tercile = cond(dots_t3 == 1, "low", cond(dots_t3 == 2, "mid", cond(dots_t3 == 3, "high", "")))
drop _f
tempfile w
save `w'

* ---- heterogeneity (total, first switch T->U)
foreach v in M F {
    use `w' if Sex == "`v'", clear
    dcdh_run TotalKg gid k untested, analysis(het_sex_`v') file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
        controls(date_years) trends(fed_id)
}
foreach v in "<24" "24-39" "40+" {
    use `w' if age_entry == "`v'", clear
    dcdh_run TotalKg gid k untested, analysis(het_age_`v') file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
        controls(date_years) trends(fed_id)
}
foreach v in low mid high {
    use `w' if dots_entry_tercile == "`v'", clear
    dcdh_run TotalKg gid k untested, analysis(het_dots_`v') file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
        controls(date_years) trends(fed_id)
}

* ---- other outcomes
foreach y in Best3SquatKg Best3BenchKg Best3DeadliftKg Dots Goodlift BodyweightKg log_total {
    use `w', clear
    keep if !missing(`y')
    pld_keep_paths
    dcdh_run `y' gid k untested, analysis(out_`y') file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
        controls(date_years) trends(fed_id)
}
* failed attempts, entries with all nine attempts recorded
use `w', clear
gen double failed = n_failed if n_attempts == 9
keep if !missing(failed)
pld_keep_paths
capture noisily dcdh_run failed gid k untested, analysis(out_failed) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_id)
display as text "failed attempts rc=" _rc

* ---- lifter-specific linear trends
use `w', clear
dcdh_run TotalKg gid k untested, analysis(trend_TU) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_id) trends_lin
dcdh_run TotalKg gid k untested, analysis(trend_UT) file(`F') effects(4) placebo(3) switchers(out) sw(_swUT) pre(_preUT) ///
    controls(date_years) trends(fed_id) trends_lin

* ---- static specification (Table 2, column 4) for the secondary outcomes
use "$ROOT/data/derived/panel_raw.dta", clear
keep if age_class != ""
gen double log_total = ln(TotalKg)
gen double failed = n_failed if n_attempts == 9
bysort Name Federation: gen byte _nf = _n == 1
bysort Name: egen int nfed = total(_nf)
egen long lid = group(Name)
foreach v in age_class exp_bin gap_bin Sex {
    egen int c_`v' = group(`v')
}
tempname h
postfile `h' str20 sample str20 outcome double(coef se pvalue n lifters mean_y) using "$ROOT/output_stata/_st.dta", replace
foreach smp in full single_federation {
    foreach y in TotalKg log_total Best3SquatKg Best3BenchKg Best3DeadliftKg Dots Goodlift BodyweightKg failed {
        preserve
        if "`smp'" == "single_federation" keep if nfed == 1
        keep if !missing(`y')
        reghdfe `y' untested i.c_age_class i.c_exp_bin i.c_gap_bin i.c_Sex, absorb(lid year) vce(cluster lid) keepsingletons
        local b = _b[untested]
        local s = _se[untested]
        local pv = 2 * ttail(e(df_r), abs(`b' / `s'))
        local N = e(N)
        summarize `y', meanonly
        local m = r(mean)
        bysort lid: gen byte _f = _n == 1
        count if _f
        post `h' ("`smp'") ("`y'") (`b') (`s') (`pv') (`N') (r(N)) (`m')
        restore
    }
}
postclose `h'
use "$ROOT/output_stata/_st.dta", clear
erase "$ROOT/output_stata/_st.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/extensions_static.csv", replace
