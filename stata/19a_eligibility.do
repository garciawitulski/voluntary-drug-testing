* 19a_eligibility.do - eligibility from the history up to the switch
* Input : data/derived/panel_raw.dta
* Output: output_stata/revision_dcdh.csv       event studies on the panel cut at the first change of federation
*         output_stata/revision_elig.csv       counts of first switches under each eligibility rule
*         output_stata/revision_followup.csv   follow-up of eligible switchers at meets +1 to +3
*         output_stata/revision_migration.csv  federation and regime of the first meet after a later change of federation
* Rule: a lifter enters if the first federation of the lifter's Raw panel (meets since 2010) runs both tested and
*  untested Raw divisions (2% to 98% of its panel lifter-meets untested, as in the main sample), and the lifter's panel
*  is cut at the first meet held in another federation. The same cut applies to switchers and to comparison lifters,
*  so a lifter contributes meets only while the history up to that meet is in one federation. A later change of
*  federation ends the lifter's follow-up, like any other loss of follow-up. The main sample instead requires the
*  whole Raw history since 2010 to be in one federation.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/revision_dcdh.csv"
capture erase "`F'"

use Name Date k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
bysort Federation: egen double _shu = mean(untested)
gen byte mixed = _shu > 0.02 & _shu < 0.98
drop _shu
sort Name k
by Name: gen str60 fed0 = Federation[1]
by Name: gen byte mixed0 = mixed[1]
gen int _mk = k if Federation != fed0
by Name: egen int mig_k = min(_mk)
drop _mk
bysort Name Federation: gen byte _nf = _n == 1
bysort Name: egen int nfed = total(_nf)
drop _nf
bysort Name: gen int n_panel = _N
sort Name k
gen byte _pre = switch_dir == "T->U" & event_time < 0
by Name: egen int n_pre = total(_pre)
drop _pre
gen byte sw0 = switch_dir == "T->U" & event_time == 0

* ---- counts of first switches from tested to untested competition (one row per switcher at meet 0)
gen byte e_hist = sw0 & mixed0 & n_pre >= 1 & (missing(mig_k) | mig_k > k)
gen byte e_hist_mig = e_hist & !missing(mig_k)
gen byte e_hist_stay = e_hist & missing(mig_k)
gen byte e_orig = sw0 & mixed0 & nfed == 1 & n_panel >= 2
gen byte e_orig_pre = e_orig & n_pre >= 1
preserve
collapse (sum) first_switches_panel = sw0 hist_rule = e_hist hist_rule_later_change = e_hist_mig ///
    hist_rule_no_change = e_hist_stay main_rule = e_orig main_rule_with_pre = e_orig_pre
list, noobs clean
export delimited using "$ROOT/output_stata/revision_elig.csv", replace
restore

* ---- follow-up of eligible switchers at meets +1 to +3 (full Raw panel, any federation)
preserve
bysort Name: egen byte elig = max(e_hist)
keep if elig
gen int e = k - sw_k
gen byte in_fed = missing(mig_k) | k < mig_k
forvalues j = 1/3 {
    bysort Name: egen byte obs`j' = max(e == `j')
    bysort Name: egen byte infed`j' = max(e == `j' & in_fed)
    bysort Name: egen byte unt`j' = max(e == `j' & untested == 1)
}
by Name: keep if _n == 1
gen byte migrant = !missing(mig_k)
gen long one = 1
collapse (sum) switchers = one migrants = migrant obs1 infed1 unt1 obs2 infed2 unt2 obs3 infed3 unt3
list, noobs clean
export delimited using "$ROOT/output_stata/revision_followup.csv", replace
restore

* ---- where later changes of federation lead
preserve
bysort Name: egen byte elig = max(e_hist_mig)
keep if elig & k == mig_k
gen byte tested_at_change = untested == 0
gen int meets_after_switch = k - sw_k
collapse (count) n = k (mean) share_tested = tested_at_change (median) med_meets_after = meets_after_switch, by(Federation)
gsort -n
export delimited using "$ROOT/output_stata/revision_migration.csv", replace
list in 1/15, noobs clean
restore

* ---- event studies on the panel cut at the first change of federation
keep if mixed0 & (missing(mig_k) | k < mig_k)
bysort Name: gen int _nk = _N
keep if _nk >= 2
drop _nk
pld_ids
bysort gid: egen byte _swTU = max(untested == 1 & first_t == 1)
gen byte _preTU = _swTU & event_time < 0
bysort gid: egen byte _later = max(!missing(mig_k))
count
display as text "cut panel: lifter-meets " r(N)
bysort gid: gen byte _f = _n == 1
count if _f
display as text "cut panel: lifters " r(N)
count if _f & _swTU
display as text "cut panel: switchers from tested to untested " r(N)
count if _f & _swTU & _later
display as text "cut panel: switchers who later change federation " r(N)
drop _f
tempfile cut
save `cut'

dcdh_run TotalKg gid k untested, analysis(cut|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)

* switchers who later change federation, and those who do not, each with all comparison lifters
use `cut', clear
drop if _swTU & !_later
pld_ids
dcdh_run TotalKg gid k untested, analysis(cut_later_change|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
use `cut', clear
drop if _swTU & _later
pld_ids
dcdh_run TotalKg gid k untested, analysis(cut_no_change|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
display as text "19a done"
