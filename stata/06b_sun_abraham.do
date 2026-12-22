* 06b_sun_abraham.do - interaction-weighted (Sun and Abraham) event study on the main sample (Table 3, column 2)
* Input : data/derived/panel_raw.dta
* Output: output_stata/event_study_sa.csv  (replaces the file written by 06_event_study.do)
* Why this file: on the main sample built by pld_main, relative times run from -14 to +14 and the cells at -14 to -11
*  hold single cohort observations; 06_event_study.do then reported "variance matrix is nonsymmetric or highly
*  singular", missing standard errors at those periods and implausibly small ones elsewhere. Here relative times of
*  -5 or less and of +5 or more are each pooled into one indicator, as is common practice for distant event times,
*  so that the variance matrix is well defined. Periods -4 to +4 keep their own indicators; -1 is the reference.
*  The switch is coded as absorbing and always-tested lifters are the controls, as before.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
use Name Date k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
bysort Name: gen int _nk = _N
keep if _nk >= 2
drop _nk
pld_main
sort gid k
by gid: gen byte _r0 = untested[1]
keep if _r0 == 0
drop _r0
gen int kk = k + 1
gen int cohort = sw_k + 1 if switch_dir == "T->U"
gen byte never = switch_dir == "never"
gen int rel = kk - cohort
count
bysort gid: gen byte _f = _n == 1
count if _f
drop _f
tab rel if rel <= -4 | rel >= 4
local rels
gen byte rel_m5p = rel <= -5 & !missing(rel)
local rels rel_m5p
foreach r in -4 -3 -2 0 1 2 3 4 {
    local nm = cond(`r' < 0, "m" + string(-`r'), "p" + string(`r'))
    gen byte rel_`nm' = rel == `r'
    local rels `rels' rel_`nm'
}
gen byte rel_p5p = rel >= 5 & !missing(rel)
local rels `rels' rel_p5p
eventstudyinteract TotalKg `rels', cohort(cohort) control_cohort(never) absorb(i.gid i.kk) vce(cluster gid)
matrix B = e(b_iw)
matrix V = e(V_iw)
local names : colnames B
clear
local nr : word count `names'
set obs `nr'
gen int period = .
gen double estimate = .
gen double se = .
local i = 0
foreach nm of local names {
    local ++i
    local per = "`nm'"
    if "`nm'" == "rel_m5p" local per "-5"
    else if "`nm'" == "rel_p5p" local per "5"
    else local per = subinstr(subinstr("`nm'", "rel_m", "-", 1), "rel_p", "", 1)
    replace period = real("`per'") in `i'
    replace estimate = B[1, `i'] in `i'
    replace se = sqrt(V[`i', `i']) in `i'
}
gen double pvalue = 2 * normal(-abs(estimate / se))
gen str12 note = cond(period == -5, "-5 or less", cond(period == 5, "+5 or more", ""))
sort period
list, noobs clean
export delimited using "$ROOT/output_stata/event_study_sa.csv", replace
display as text "06b done"
