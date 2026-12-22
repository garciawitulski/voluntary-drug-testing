* 12_attempts.do - opening attempts and failed attempts around the first switch (Table 6, Figure 3)
* Inputs: data/derived/panel_raw.dta, data/derived/opl_entries.dta
* Output: output_stata/attempts_dcdh.csv
*         output_stata/opener_balance.csv   share of meets with the three openers recorded around the switch
* Main specification of Table 3, column 5. Outcomes
*  opener_total  sum of the first squat, bench press and deadlift attempts (absolute values: failed attempts are
*                recorded with a negative sign). Openers are declared before the meet and reflect the strength the
*                lifter expects from preparation.
*  opener_squat, opener_bench, opener_deadlift   each opener
*  success_gap   total minus the sum of openers: what the lifter adds during the meet
*  failed        failed attempts out of nine, entries with the nine attempts recorded
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/attempts_dcdh.csv"
capture erase "`F'"

* openers of the representative entry (highest total at the meet, as in 03_panel.do)
use Name meet_id Equipment valid_total TotalKg Squat1Kg Bench1Kg Deadlift1Kg _row using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total & Equipment == "Raw"
gsort Name meet_id -TotalKg _row
by Name meet_id: keep if _n == 1
gen byte openers_recorded = !missing(Squat1Kg, Bench1Kg, Deadlift1Kg)
keep Name meet_id Squat1Kg Bench1Kg Deadlift1Kg openers_recorded
tempfile op
save `op'

use Name Date meet_id k untested TotalKg Federation switch_dir event_time n_failed n_attempts using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
gen byte _swUT = switch_dir == "U->T"
gen byte _preUT = _swUT & event_time < 0
merge 1:1 Name meet_id using `op', keep(master match) nogenerate
foreach l in Squat Bench Deadlift {
    local s = lower("`l'")
    gen double opener_`s' = abs(`l'1Kg) if !missing(`l'1Kg) & `l'1Kg != 0
}
gen double opener_total = opener_squat + opener_bench + opener_deadlift
gen double success_gap = TotalKg - opener_total
gen double failed = n_failed if n_attempts == 9
tempfile w
save `w'

* availability of openers around the switch
preserve
keep if switch_dir == "T->U" & inrange(event_time, -2, 2)
collapse (mean) share_openers = openers_recorded (count) n = openers_recorded, by(event_time)
tostring event_time, replace
tempfile bal
save `bal'
restore
preserve
keep if switch_dir == "never" & untested == 0
collapse (mean) share_openers = openers_recorded (count) n = openers_recorded
gen str40 event_time = "never-switchers, tested meets"
append using `bal'
export delimited using "$ROOT/output_stata/opener_balance.csv", replace
restore

* Columns share one sample: lifter-meets with all three openers recorded (failed: all nine attempts recorded),
*  with the regime paths of the main sample kept by pld_keep_paths.
foreach y in opener_total opener_squat opener_bench opener_deadlift success_gap failed {
    use `w', clear
    if "`y'" == "failed" keep if !missing(failed)
    else keep if !missing(opener_total)
    pld_keep_paths
    pld_ids
    capture noisily dcdh_run `y' gid k untested, analysis(`y') file(`F') effects(4) placebo(3) switchers(in) sw(_swTU) pre(_preTU) ///
        controls(date_years) trends(fed_id)
    display as text "`y' rc=" _rc
}
