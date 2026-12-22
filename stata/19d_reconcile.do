* 19d_reconcile.do - reconciles the within-event contrast with the main event study
* Input : data/raw/openpowerlifting-latest.zip (meet town), data/derived/opl_entries.dta, data/derived/panel_raw.dta
* Output: data/derived/events.dta                     meet_id, event_id, place_id, both_meet, both_event
*         output_stata/revision_reconcile_dcdh.csv    main estimator for switchers at events with both regimes and
*                                                     for the other switchers, each with all comparison lifters
*         output_stata/revision_event_contrast_main.csv  within-event contrast restricted to the main sample
* Events and contrast definitions as in 19b_events.do.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/revision_reconcile_dcdh.csv"
capture erase "`F'"

* ---- meet town (columns 35 to 41 of the release)
local scratch "$ROOT/data/derived/_unzipped"
capture mkdir "`scratch'"
local here : pwd
cd "`scratch'"
unzipfile "$ROOT/data/raw/openpowerlifting-latest.zip", replace
local sub : dir "`scratch'" dirs "openpowerlifting-*"
local sub : word 1 of `sub'
local csv : dir "`scratch'/`sub'" files "openpowerlifting-*.csv"
local csv : word 1 of `csv'
cd "`here'"
import delimited using "`scratch'/`sub'/`csv'", varnames(1) case(preserve) encoding("utf-8") ///
    bindquote(strict) colrange(35:41) stringcols(_all) clear
keep Federation Date MeetTown MeetName
gen Date_d = date(Date, "YMD")
drop if missing(Date_d)
drop Date
rename Date_d Date
format Date %td
bysort Federation Date MeetName (MeetTown): keep if _n == _N
tempfile town
save `town'
local files : dir "`scratch'/`sub'" files "*"
foreach f of local files {
    capture erase "`scratch'/`sub'/`f'"
}
capture rmdir "`scratch'/`sub'"

use meet_id Federation Date MeetName MeetCountry MeetState Equipment tested valid_total using "$ROOT/data/derived/opl_entries.dta", clear
gen byte raw_t = valid_total & Equipment == "Raw" & tested
gen byte raw_u = valid_total & Equipment == "Raw" & !tested
collapse (sum) n_raw_t = raw_t n_raw_u = raw_u (first) Federation Date MeetName MeetCountry MeetState, by(meet_id)
merge 1:1 Federation Date MeetName using `town', keep(master match) nogenerate
gen byte has_town = MeetTown != ""
gen str244 place = Federation + "|" + MeetCountry + "|" + MeetState + "|" + MeetTown if has_town
replace place = "meet " + string(meet_id) if !has_town
sort place Date meet_id
by place: gen byte _new = _n == 1 | (Date - Date[_n - 1] > 1)
gen long event_id = sum(_new)
drop _new
egen long place_id = group(place)
bysort event_id: egen long ev_t = total(n_raw_t)
bysort event_id: egen long ev_u = total(n_raw_u)
gen byte both_meet = n_raw_t > 0 & n_raw_u > 0
gen byte both_event = ev_t > 0 & ev_u > 0
keep meet_id event_id place_id both_meet both_event
compress
save "$ROOT/data/derived/events.dta", replace

* ---- main (within-federation) sample with event flags
use Name Sex Date meet_id k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
merge m:1 meet_id using "$ROOT/data/derived/events.dta", keep(master match) nogenerate
sort Name k
by Name: gen double tot_prev = TotalKg[_n - 1]
by Name: gen double tot_prev2 = TotalKg[_n - 2]
by Name: gen byte unt_prev = untested[_n - 1]
by Name: gen byte unt_prev2 = untested[_n - 2]
by Name: gen double date_prev = Date[_n - 1]
by Name: gen int _cu = sum(untested)
gen int n_unt_before = _cu - untested
drop _cu
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
pld_main
replace _swTU = switch_dir == "T->U"
replace _preTU = _swTU & event_time < 0
gen byte _swev = _swTU & event_time == 0 & both_event == 1
bysort gid: egen byte sw_both = max(_swev)
drop _swev
tempfile w
save `w'
bysort gid: gen byte _f = _n == 1
count if _f & _swTU
display as text "main sample switchers: " r(N)
count if _f & _swTU & sw_both
display as text "main sample switchers whose first untested meet is at an event with both regimes: " r(N)
local n_both_ev = r(N)
count if _f & _swTU
local n_sw = r(N)
gen byte _bm = _swTU & event_time == 0 & both_meet == 1
bysort gid: egen byte _swbm = max(_bm)
count if _f & _swTU & _swbm
local n_both_meet = r(N)
count if _f & _swTU & sw_both & Federation == "USPA"
local n_both_uspa = r(N)
preserve
clear
input str40 item double value
"main_first_switches" .
"main_first_switches_at_meet_with_both" .
"main_first_switches_at_event_with_both" .
"main_first_switches_at_event_with_both_uspa" .
end
replace value = `n_sw' in 1
replace value = `n_both_meet' in 2
replace value = `n_both_ev' in 3
replace value = `n_both_uspa' in 4
export delimited using "$ROOT/output_stata/revision_events_meta_main.csv", replace
restore
drop _f _bm _swbm

* ---- main estimator by whether the switch event had both regimes
use `w', clear
drop if _swTU & !sw_both
pld_ids
dcdh_run TotalKg gid k untested, analysis(switch_at_both|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
use `w', clear
drop if _swTU & sw_both
pld_ids
dcdh_run TotalKg gid k untested, analysis(switch_elsewhere|T->U|raw) file(`F') effects(4) placebo(3) ///
    switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)

* ---- within-event contrast in the main sample
use `w', clear
gen byte switcher = _swTU & event_time == 0 & untested == 1 & n_unt_before == 0
gen byte stayer = untested == 0 & n_unt_before == 0
keep if (switcher | stayer) & both_event & !missing(tot_prev) & unt_prev == 0
gen int _gap = Date - date_prev
drop if _gap <= 3
drop _gap
bysort event_id: egen int ev_sw = total(switcher)
bysort event_id: egen int ev_st = total(stayer)
keep if ev_sw >= 1 & ev_st >= 1
gen double dtot = TotalKg - tot_prev
gen double dtot_pre = tot_prev - tot_prev2 if unt_prev2 == 0 & !missing(tot_prev2)
gen int gap_d = Date - date_prev
gen byte gapb = cond(gap_d < 90, 1, cond(gap_d < 180, 2, cond(gap_d < 365, 3, 4)))
gen byte expb = cond(k == 1, 1, cond(k == 2, 2, cond(k <= 4, 3, cond(k <= 9, 4, 5))))
gen double tp100 = tot_prev / 100
gen double tp100sq = tp100^2
egen int c_sex = group(Sex), missing
gen byte uspa = Federation == "USPA"
local ctl i.c_sex i.expb tp100 tp100sq i.gapb
tempname h
postfile `h' str10 outcome byte col double(b se p n n_sw n_st n_ev n_fed n_lifters n_sw_uspa mean_y_sw mean_y_st) ///
    using "$ROOT/output_stata/_evm.dta", replace
foreach y in dtot dtot_pre {
    capture drop _cs
    quietly reghdfe `y' switcher `ctl', absorb(event_id) vce(cluster gid event_id)
    gen byte _cs = e(sample)
    forvalues c = 1/4 {
        if `c' == 1 quietly reghdfe `y' switcher if _cs, noabsorb vce(cluster gid event_id)
        if `c' == 2 quietly reghdfe `y' switcher `ctl' if _cs, noabsorb vce(cluster gid event_id)
        if `c' == 3 quietly reghdfe `y' switcher `ctl' if _cs, absorb(place_id) vce(cluster gid event_id)
        if `c' == 4 quietly reghdfe `y' switcher `ctl' if _cs, absorb(event_id) vce(cluster gid event_id)
        local b = _b[switcher]
        local se = _se[switcher]
        local p = 2 * ttail(e(df_r), abs(`b' / `se'))
        local n = e(N)
        quietly count if _cs & switcher
        local nsw = r(N)
        quietly count if _cs & stayer
        local nst = r(N)
        quietly count if _cs & switcher & uspa
        local nswu = r(N)
        quietly summarize `y' if _cs & switcher, meanonly
        local mysw = r(mean)
        quietly summarize `y' if _cs & stayer, meanonly
        local myst = r(mean)
        capture drop _t1 _t2 _t3
        egen byte _t1 = tag(event_id) if _cs
        quietly count if _t1 == 1
        local nev = r(N)
        egen byte _t2 = tag(fed_id) if _cs
        quietly count if _t2 == 1
        local nfed = r(N)
        egen byte _t3 = tag(gid) if _cs
        quietly count if _t3 == 1
        local nlif = r(N)
        post `h' ("`y'") (`c') (`b') (`se') (`p') (`n') (`nsw') (`nst') (`nev') (`nfed') (`nlif') (`nswu') (`mysw') (`myst')
        display as text "main-sample contrast `y' col `c': b = " %6.2f `b' " se = " %5.2f `se' " switchers = " `nsw' " events = " `nev'
    }
}
postclose `h'
use "$ROOT/output_stata/_evm.dta", clear
export delimited using "$ROOT/output_stata/revision_event_contrast_main.csv", replace
erase "$ROOT/output_stata/_evm.dta"
display as text "19d done"
