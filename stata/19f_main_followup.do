* 19f_main_followup.do - follow-up, later changes of federation and later-event splits for the main sample
* Input : data/derived/panel_raw.dta
* Output: output_stata/main_followup.csv    switchers of the main sample observed at meets +1 to +3 in any federation;
*                                           infedunt1-3 count those observed in the initial federation and untested there
*         output_stata/main_migration.csv   federation and regime of the first meet held in another federation
*         output_stata/main_split_dcdh.csv  event studies of the main sample keeping switchers who later change
*                                           federation, or those who do not, each with all comparison lifters
* The main sample is built by pld_main (eligibility from the history up to each meet). These splits condition on
*  events after the switch, so they describe the main sample and carry no causal reading of their difference.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/main_split_dcdh.csv"
capture erase "`F'"
use Name Date k untested TotalKg Federation using "$ROOT/data/derived/panel_raw.dta", clear
tempfile full
save `full'
pld_main
preserve
keep if switch_dir == "T->U" & event_time == 0
keep Name k later_mig mig_k
rename k k0
count
display as text "main sample: switchers from tested to untested " r(N)
tempfile sw
save `sw'
restore
* ---- follow-up in the full Raw panel, any federation
preserve
use `full', clear
merge m:1 Name using `sw', keep(match) nogenerate
gen int e = k - k0
gen byte in_fed = missing(mig_k) | k < mig_k
forvalues j = 1/3 {
    bysort Name: egen byte obs`j' = max(e == `j')
    bysort Name: egen byte infed`j' = max(e == `j' & in_fed)
    bysort Name: egen byte unt`j' = max(e == `j' & untested == 1)
    bysort Name: egen byte infedunt`j' = max(e == `j' & in_fed & untested == 1)
}
bysort Name: keep if _n == 1
gen long one = 1
collapse (sum) switchers = one migrants = later_mig obs1 infed1 unt1 obs2 infed2 unt2 obs3 infed3 unt3 infedunt1 infedunt2 infedunt3
list, noobs clean
export delimited using "$ROOT/output_stata/main_followup.csv", replace
restore
* ---- where later changes of federation lead
preserve
use `full', clear
merge m:1 Name using `sw', keep(match) nogenerate
keep if later_mig & k == mig_k
gen byte tested_at_change = untested == 0
gen int meets_after_switch = k - k0
collapse (count) n = k (mean) share_tested = tested_at_change (median) med_meets_after = meets_after_switch, by(Federation)
gsort -n
export delimited using "$ROOT/output_stata/main_migration.csv", replace
list in 1/10, noobs clean
restore
* ---- splits by later change of federation
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
tempfile m
save `m'
drop if _swTU & !later_mig
pld_ids
dcdh_run TotalKg gid k untested, analysis(main_later_change|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
use `m', clear
drop if _swTU & later_mig
pld_ids
dcdh_run TotalKg gid k untested, analysis(main_no_change|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
display as text "19f done"
