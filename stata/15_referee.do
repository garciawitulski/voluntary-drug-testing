* 15_referee.do - timing of the switch, strata of entry strength and implied share of users (Tables S11 and S13)
* Inputs: data/derived/panel_raw.dta, output_stata/extensions_dcdh.csv, output_stata/sanctioned_dcdh.csv
* Output: output_stata/referee_checks_dcdh.csv  event-study runs
*         output_stata/user_share.csv          implied share of users among switchers
* Analyses (main specification of Table 3, column 5, unless stated):
*  split_F1      switchers with a single tested meet before the switch in the panel; without a meet -2 no placebo
*                can be estimated, so none is requested
*  split_F2plus  switchers with two or more tested meets before the switch
*  strata_kg/log comparisons within federation x quintile of Dots at the first panel meet (within sex), the same
*                stratification by entry strength as the sanctioned-lifter benchmark
*  dotshigh_log  log total in the top tercile of entry Dots
* Share of users: the switchers' effect in log points divided by the sanctioned lifters' response in log points,
*  with a delta-method standard error that treats the two estimates as independent.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/referee_checks_dcdh.csv"
capture erase "`F'"

use Name Sex Date k untested TotalKg Dots Federation switch_dir event_time using "$ROOT/data/derived/panel_raw.dta", clear
gen double log_total = ln(TotalKg)
pld_main
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
gen byte _swUT = switch_dir == "U->T"
gen byte _preUT = _swUT & event_time < 0
sort gid k
by gid: gen double dots0 = Dots[1]
by gid: gen byte _first = _n == 1
* quintiles of entry Dots within sex by rank, terciles by value
gen int dots_q5 = .
gen byte dots_t3 = .
foreach s in M F {
    sort _first Sex dots0 gid
    by _first Sex: gen double _ord = _n if _first & Sex == "`s'" & !missing(dots0)
    count if _first & Sex == "`s'" & !missing(dots0)
    replace dots_q5 = floor(5 * (_ord - 1) / r(N)) if !missing(_ord)
    drop _ord
    xtile _t = dots0 if _first & Sex == "`s'", nquantiles(3)
    replace dots_t3 = _t if !missing(_t)
    drop _t
}
bysort gid (dots_q5): replace dots_q5 = dots_q5[1]
bysort gid (dots_t3): replace dots_t3 = dots_t3[1]
gen str3 _q = string(dots_q5)
egen long fed_strata = group(Federation Sex _q)
gen byte _pre = switch_dir == "T->U" & event_time < 0
bysort gid: egen int n_pre = total(_pre)
drop _pre _first _q
sort gid k
tempfile w
save `w'

use `w', clear
keep if switch_dir != "T->U" | n_pre == 1
pld_ids
dcdh_run TotalKg gid k untested, analysis(split_F1) file(`F') effects(4) placebo(0) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_id)
use `w', clear
keep if switch_dir != "T->U" | n_pre >= 2
pld_ids
dcdh_run TotalKg gid k untested, analysis(split_F2plus) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) savev($ROOT/output_stata/es_f2_vcov.csv) ///
    controls(date_years) trends(fed_id)
use `w', clear
dcdh_run TotalKg gid k untested, analysis(strata_kg) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_strata)
dcdh_run log_total gid k untested, analysis(strata_log) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_strata)
use `w' if dots_t3 == 3, clear
dcdh_run log_total gid k untested, analysis(dotshigh_log) file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
    controls(date_years) trends(fed_id)

* ---- implied share of users
capture program drop getest
program define getest, rclass
    args file an blk
    preserve
    import delimited using "`file'", clear varnames(1) stringcols(1 2)
    summarize estimate if analysis == "`an'" & block == "`blk'", meanonly
    return scalar b = r(mean)
    summarize se if analysis == "`an'" & block == "`blk'", meanonly
    return scalar s = r(mean)
    restore
end
local EX "$ROOT/output_stata/extensions_dcdh.csv"
local SA "$ROOT/output_stata/sanctioned_dcdh.csv"
tempname h
postfile `h' str50 switchers str50 benchmark double(num num_se den den_se share se lb ub) using "$ROOT/output_stata/_share.dta", replace
local nlab1 "Main estimate, meet 0"
local nlab2 "Main estimate, meet +1"
local nlab3 "Stratified by entry strength, meet 0"
local nlab4 "Top tercile of entry strength, meet 0"
local dlab1 "Sanctioned, all equipment, stratified"
local dlab2 "Sanctioned, Raw, stratified"
local dlab3 "Sanctioned, all equipment, not stratified"
local dlab4 "Sanctioned, Raw, not stratified"
forvalues i = 1/4 {
    if `i' == 1 getest "`EX'" out_log_total Effect_1
    if `i' == 2 getest "`EX'" out_log_total Effect_2
    if `i' == 3 getest "`F'" strata_log Effect_1
    if `i' == 4 getest "`F'" dotshigh_log Effect_1
    local a = r(b)
    local sa = r(s)
    forvalues j = 1/4 {
        if `j' == 1 getest "`SA'" all_log_s Effect_1
        if `j' == 2 getest "`SA'" raw_log_s Effect_1
        if `j' == 3 getest "`SA'" all_log Effect_1
        if `j' == 4 getest "`SA'" raw_log Effect_1
        local b = r(b)
        local sb = r(s)
        local sh = `a' / `b'
        local se = abs(`sh') * sqrt((`sa' / `a')^2 + (`sb' / `b')^2)
        post `h' ("`nlab`i''") ("`dlab`j''") (`a') (`sa') (`b') (`sb') (`sh') (`se') (`sh' - 1.96 * `se') (`sh' + 1.96 * `se')
    }
}
postclose `h'
use "$ROOT/output_stata/_share.dta", clear
erase "$ROOT/output_stata/_share.dta"
list switchers benchmark share se lb ub, clean noobs
export delimited using "$ROOT/output_stata/user_share.csv", replace
