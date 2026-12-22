* 06_event_study.do - event studies of the first switch in testing regime (Table 3, Figure 1)
* Input : data/derived/panel_raw.dta
* Output: output_stata/event_study_dcdh.csv  effects, placebos and average total effect of each run
*         output_stata/event_study_sa.csv    interaction-weighted (Sun and Abraham) estimates
*         output_stata/event_study_meta.csv  sample sizes
* Main estimator: de Chaisemartin and D'Haultfoeuille for non-absorbing treatments; the effect of the first
* switch with any later path (returns stay in). Comparisons within federation; calendar time in years as a control.
* Time axis: the lifter's Raw meet number k. Standard errors clustered by lifter.
* All switches: all switchers, a fixed 10% random sample of never-switchers and k <= 20.
* Main sample: eligibility from the history up to each meet (pld_main). Sensitivity: the
*  earlier rule that keeps lifters whose whole Raw history since 2010 is in one federation (pld_within).
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/event_study_dcdh.csv"
capture erase "`F'"

use Name Date k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
bysort Name: gen int _nk = _N
keep if _nk >= 2
drop _nk
tempfile full
save `full'

* ---------------- main sample: history to date
use `full', clear
pld_main
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
gen byte _swUT = switch_dir == "U->T"
gen byte _preUT = _swUT & event_time < 0
tempfile main
save `main'
count
local m_rows = r(N)
bysort gid: gen byte _f = _n == 1
count if _f
local m_lifters = r(N)
count if _f & _swTU
local m_tu = r(N)
count if _f & _swUT
local m_ut = r(N)
count if _f & switch_dir == "never"
local m_never = r(N)
count if _f & _swTU & later_mig
local m_tu_mig = r(N)
bysort fed_id: gen byte _ff = _n == 1
count if _ff
local m_feds = r(N)
drop _f _ff
dcdh_run TotalKg gid k untested, analysis(main|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) savev($ROOT/output_stata/es_main_vcov.csv) sw(_swTU) pre(_preTU)
dcdh_run TotalKg gid k untested, analysis(main|U->T|raw) file(`F') effects(4) placebo(3) ///
    switchers(out) controls(date_years) trends(fed_id) sw(_swUT) pre(_preUT)

* ---------------- sensitivity: whole Raw history in one federation
use `full', clear
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
pld_within
count
local w_rows = r(N)
bysort gid: gen byte _f = _n == 1
count if _f
local w_lifters = r(N)
count if _f & switch_dir == "T->U"
local w_tu = r(N)
bysort fed_id: gen byte _ff = _n == 1
count if _ff
local w_feds = r(N)
drop _f _ff
dcdh_run TotalKg gid k untested, analysis(within_fed|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)

* ---------------- interaction-weighted estimator, switch coded as absorbing, always-tested controls
use `main', clear
sort gid k
by gid: gen byte _r0 = untested[1]
keep if _r0 == 0
drop _r0
gen int kk = k + 1
gen int cohort = sw_k + 1 if switch_dir == "T->U"
gen byte never = switch_dir == "never"
gen int rel = kk - cohort
count
local sa_rows = r(N)
bysort gid: gen byte _f = _n == 1
count if _f
local sa_lifters = r(N)
summarize rel
local rmin = r(min)
local rmax = r(max)
local rels
forvalues r = `rmin'/`rmax' {
    if `r' == -1 continue
    local nm = cond(`r' < 0, "m" + string(-`r'), "p" + string(`r'))
    quietly gen byte rel_`nm' = rel == `r'
    quietly count if rel_`nm'
    if r(N) == 0 drop rel_`nm'
    else local rels `rels' rel_`nm'
}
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
    local per = subinstr(subinstr("`nm'", "rel_m", "-", 1), "rel_p", "", 1)
    replace period = real("`per'") in `i'
    replace estimate = B[1, `i'] in `i'
    replace se = sqrt(V[`i', `i']) in `i'
}
gen double pvalue = 2 * normal(-abs(estimate / se))
sort period
export delimited using "$ROOT/output_stata/event_study_sa.csv", replace

* ---------------- all switches
use `full', clear
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
egen long gid = group(Name)
set seed 2026
bysort gid: gen byte _f = _n == 1
gen double _u = runiform() if _f & switch_dir == "never"
sort _u
count if !missing(_u)
local nn = round(0.10 * r(N))
gen byte _keep = _n <= `nn' & !missing(_u)
bysort gid: egen byte keep_never = max(_keep)
keep if switch_dir != "never" | keep_never
keep if k <= 20
pld_ids
count
local a_rows = r(N)
bysort gid: gen byte _f2 = _n == 1
count if _f2
local a_lifters = r(N)
drop _f _u _keep keep_never _f2
dcdh_run TotalKg gid k untested, analysis(all_switches|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) sw(_swTU) pre(_preTU)

* ---------------- sample sizes
clear
input str30 item double value
"main_rows" .
"main_lifters" .
"main_federations" .
"main_switchers_TU" .
"main_switchers_UT" .
"main_never" .
"main_switchers_TU_later_leave" .
"within_fed_rows" .
"within_fed_lifters" .
"within_fed_federations" .
"within_fed_switchers_TU" .
"sun_abraham_rows" .
"sun_abraham_lifters" .
"all_rows" .
"all_lifters" .
end
replace value = `m_rows' in 1
replace value = `m_lifters' in 2
replace value = `m_feds' in 3
replace value = `m_tu' in 4
replace value = `m_ut' in 5
replace value = `m_never' in 6
replace value = `m_tu_mig' in 7
replace value = `w_rows' in 8
replace value = `w_lifters' in 9
replace value = `w_feds' in 10
replace value = `w_tu' in 11
replace value = `sa_rows' in 12
replace value = `sa_lifters' in 13
replace value = `a_rows' in 14
replace value = `a_lifters' in 15
list, clean noobs
export delimited using "$ROOT/output_stata/event_study_meta.csv", replace
