* 09_es_robustness.do - robustness of the main event study (Table 3, column 5); Table S9
* Inputs: data/derived/panel_raw.dta, data/derived/opl_entries.dta
* Output: output_stata/es_robustness_dcdh.csv
* Each analysis changes one element of the main specification:
*  main          replication of the main specification
*  no_returners  without lifters who switch and later return (n_changes < 2)
*  consistent    names with a single sex and a stable implied birth year (range <= 2)
*  from2015      meets from 2015 onward
*  no_time_ctrl  without the calendar-time control
*  no_uspa       without USPA (the federation with most switchers)
*  uspa_only     USPA only (no within-federation restriction is needed)
*  balanced      fixed composition: switchers observed at meets -2, -1, 0 and +1 (2 effects, 1 placebo)
*  balanced01    fixed composition: switchers observed at meets -1, 0 and +1 (2 effects, 1 placebo)
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/es_robustness_dcdh.csv"
capture erase "`F'"

* names with inconsistent sex or birth year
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

use Name Date k untested TotalKg Federation switch_dir event_time n_changes using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
gen byte _swUT = switch_dir == "U->T"
gen byte _preUT = _swUT & event_time < 0
merge m:1 Name using `bad', keep(master match) nogenerate
replace inconsistent_name = 0 if missing(inconsistent_name)
tempfile w
save `w'

foreach a in main no_returners consistent from2015 no_time_ctrl no_uspa uspa_only balanced balanced01 cluster_fed {
    use `w', clear
    local eff 4
    local pla 3
    local ctl controls(date_years)
    local tr trends(fed_id)
    if "`a'" == "no_returners" keep if missing(n_changes) | n_changes < 2
    if "`a'" == "consistent" keep if !inconsistent_name
    if "`a'" == "from2015" keep if year(Date) >= 2015
    if "`a'" == "no_time_ctrl" local ctl
    if "`a'" == "no_uspa" keep if Federation != "USPA"
    if "`a'" == "uspa_only" {
        keep if Federation == "USPA"
        local tr
    }
    if inlist("`a'", "balanced", "balanced01") {
        if "`a'" == "balanced" local need -2 -1 0 1
        else local need -1 0 1
        local nneed : word count `need'
        gen byte _in = 0
        foreach e of local need {
            replace _in = 1 if event_time == `e' & switch_dir == "T->U"
        }
        bysort Name event_time: gen byte _fe = _n == 1 & _in
        bysort Name: egen int _seen = total(_fe)
        keep if switch_dir != "T->U" | _seen == `nneed'
        drop _in _fe _seen
        local eff 2
        local pla 1
    }
    pld_ids
    local cl
    if "`a'" == "cluster_fed" local cl cluster(fed_id)
    dcdh_run TotalKg gid k untested, analysis(`a') file(`F') effects(`eff') placebo(`pla') switchers(in) `ctl' `tr' sw(_swTU) pre(_preTU) `cl'
}
