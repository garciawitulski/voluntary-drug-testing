* 19e_checks.do - checks of the concentration of the effect at events with both regimes
* Input : data/derived/opl_entries.dta, data/derived/panel_raw.dta, data/derived/events.dta (19d_reconcile.do)
* Output: output_stata/revision_checks_contrast.csv  within-event contrast (Table A16, Panel A, column 4) by
*                                                    federation, type and size of event and days since the previous meet
*         output_stata/revision_checks_dcdh.csv      main estimator for switches at events with both regimes and
*                                                    elsewhere, by federation, and for switches at events with both
*                                                    regimes by type of event and by days since the last tested meet
*         output_stata/revision_checks_comp.csv      main-sample switchers at events with both regimes and elsewhere
* Championship events: an event whose meet names mention a national, state, regional, world, continental,
*  provincial or territorial title or a championship. Event size: valid Raw entries at the event's meets; large
*  events are those above the median size of the events in the contrast sample.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/revision_checks_dcdh.csv"
capture erase "`F'"

* ---- event size and championship flag
use meet_id MeetName Equipment valid_total using "$ROOT/data/derived/opl_entries.dta", clear
gen byte raw = valid_total & Equipment == "Raw"
collapse (sum) n_raw = raw (first) MeetName, by(meet_id)
merge 1:1 meet_id using "$ROOT/data/derived/events.dta", keep(match) nogenerate
gen str244 lname = lower(MeetName)
gen byte champ = regexm(lname, "national|champion|state|regional|world|continental|provincial|territorial")
bysort event_id: egen long ev_n = total(n_raw)
bysort event_id: egen byte ev_champ = max(champ)
keep meet_id ev_n ev_champ
tempfile evx
save `evx'

* ---- panel with event flags
use Name Sex Date meet_id k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
merge m:1 meet_id using "$ROOT/data/derived/events.dta", keep(master match) nogenerate
merge m:1 meet_id using `evx', keep(master match) nogenerate
sort Name k
by Name: gen double tot_prev = TotalKg[_n - 1]
by Name: gen byte unt_prev = untested[_n - 1]
by Name: gen str60 fed_prev = Federation[_n - 1]
by Name: gen double date_prev = Date[_n - 1]
by Name: gen int _cu = sum(untested)
gen int n_unt_before = _cu - untested
drop _cu
tempfile pan
save `pan'

* ---- within-event contrast (as in 19b_events.do)
gen byte switcher = switch_dir == "T->U" & event_time == 0 & untested == 1 & n_unt_before == 0
gen byte stayer = untested == 0 & n_unt_before == 0
keep if (switcher | stayer) & both_event & !missing(tot_prev) & unt_prev == 0 & fed_prev == Federation
gen int gap_d = Date - date_prev
drop if gap_d <= 3
bysort event_id: egen int ev_sw = total(switcher)
bysort event_id: egen int ev_st = total(stayer)
keep if ev_sw >= 1 & ev_st >= 1
gen double dtot = TotalKg - tot_prev
gen byte gapb = cond(gap_d < 90, 1, cond(gap_d < 180, 2, cond(gap_d < 365, 3, 4)))
gen byte expb = cond(k == 1, 1, cond(k == 2, 2, cond(k <= 4, 3, cond(k <= 9, 4, 5))))
gen double tp100 = .
replace tp100 = tot_prev / 100
gen double tp100sq = tp100^2
gen double gap_y = gap_d / 365.25
gen double gap_y2 = gap_y^2
gen int kk = min(k, 10)
egen int c_sex = group(Sex), missing
egen long gid = group(Name)
gen byte uspa = Federation == "USPA"
local ctl i.c_sex i.expb tp100 tp100sq i.gapb
quietly reghdfe dtot switcher `ctl', absorb(event_id) vce(cluster gid event_id)
gen byte _cs = e(sample)
egen byte _te = tag(event_id) if _cs
summarize ev_n if _te == 1, detail
local med = r(p50)
gen byte large = ev_n > `med'
display as text "median event size in the contrast sample: " `med'
count if _te == 1 & ev_champ == 1
display as text "championship events in the contrast sample: " r(N)

tempname h
postfile `h' str20 check double(b se p n_sw n_st n_ev) using "$ROOT/output_stata/_chk.dta", replace
local checks base uspa other champ nochamp large small gap90 gaplt365 gapcont
foreach c of local checks {
    local cond "_cs"
    local cc "`ctl'"
    if "`c'" == "uspa" local cond "_cs & uspa"
    if "`c'" == "other" local cond "_cs & !uspa"
    if "`c'" == "champ" local cond "_cs & ev_champ == 1"
    if "`c'" == "nochamp" local cond "_cs & ev_champ != 1"
    if "`c'" == "large" local cond "_cs & large"
    if "`c'" == "small" local cond "_cs & !large"
    if "`c'" == "gap90" local cond "_cs & gap_d >= 90 & gap_d < 365"
    if "`c'" == "gaplt365" local cond "_cs & gap_d < 365"
    if "`c'" == "gapcont" local cc "i.c_sex i.kk tp100 tp100sq i.gapb gap_y gap_y2"
    quietly reghdfe dtot switcher `cc' if `cond', absorb(event_id) vce(cluster gid event_id)
    local b = _b[switcher]
    local se = _se[switcher]
    local p = 2 * ttail(e(df_r), abs(`b' / `se'))
    capture drop _s _t1
    gen byte _s = e(sample)
    quietly count if _s & switcher
    local nsw = r(N)
    quietly count if _s & stayer
    local nst = r(N)
    egen byte _t1 = tag(event_id) if _s
    quietly count if _t1 == 1
    local nev = r(N)
    post `h' ("`c'") (`b') (`se') (`p') (`nsw') (`nst') (`nev')
    display as text "`c': b = " %6.2f `b' " se = " %5.2f `se' " switchers = " `nsw' " events = " `nev'
}
* differences between groups (switcher interacted with an event-level indicator, event fixed effects)
foreach g in uspa ev_champ large {
    quietly reghdfe dtot i.switcher##i.`g' `ctl' if _cs, absorb(event_id) vce(cluster gid event_id)
    local b = _b[1.switcher#1.`g']
    local se = _se[1.switcher#1.`g']
    local p = 2 * ttail(e(df_r), abs(`b' / `se'))
    post `h' ("diff_`g'") (`b') (`se') (`p') (.) (.) (.)
    display as text "difference by `g': b = " %6.2f `b' " se = " %5.2f `se'
}
postclose `h'
use "$ROOT/output_stata/_chk.dta", clear
export delimited using "$ROOT/output_stata/revision_checks_contrast.csv", replace
erase "$ROOT/output_stata/_chk.dta"

* ---- main estimator, within-federation sample
use `pan', clear
gen byte _swTU = switch_dir == "T->U"
gen byte _preTU = _swTU & event_time < 0
pld_main
replace _swTU = switch_dir == "T->U"
replace _preTU = _swTU & event_time < 0
gen byte _e = _swTU & event_time == 0 & both_event == 1
bysort gid: egen byte sw_both = max(_e)
replace _e = _swTU & event_time == 0 & both_event == 1 & ev_champ == 1
bysort gid: egen byte sw_champ = max(_e)
gen int _g = Date - date_prev if _swTU & event_time == 0
bysort gid: egen int sw_gap = max(_g)
gen byte sw_uspa = Federation == "USPA"
drop _e _g
tempfile w
save `w'

preserve
keep if _swTU & event_time == 0 & !missing(tot_prev)
gen double dtot = TotalKg - tot_prev
gen byte women = Sex == "F"
gen int gap_d = Date - date_prev
collapse (count) n = dtot (mean) women uspa = sw_uspa tot_prev k gap_d dtot champ = sw_champ, by(sw_both)
list, noobs clean
export delimited using "$ROOT/output_stata/revision_checks_comp.csv", replace
restore

foreach a in both_uspa both_other else_uspa else_other both_champ both_nochamp both_gaplt365 both_gapge365 {
    use `w', clear
    if "`a'" == "both_uspa" drop if _swTU & !(sw_both & sw_uspa)
    if "`a'" == "both_other" drop if _swTU & !(sw_both & !sw_uspa)
    if "`a'" == "else_uspa" drop if _swTU & !(!sw_both & sw_uspa)
    if "`a'" == "else_other" drop if _swTU & !(!sw_both & !sw_uspa)
    if "`a'" == "both_champ" drop if _swTU & !(sw_both & sw_champ)
    if "`a'" == "both_nochamp" drop if _swTU & !(sw_both & !sw_champ)
    if "`a'" == "both_gaplt365" drop if _swTU & !(sw_both & sw_gap < 365)
    if "`a'" == "both_gapge365" drop if _swTU & !(sw_both & sw_gap >= 365 & !missing(sw_gap))
    pld_ids
    capture noisily dcdh_run TotalKg gid k untested, analysis(`a'|T->U|raw) file(`F') effects(4) placebo(3) ///
        switchers(in) controls(date_years) trends(fed_id) sw(_swTU) pre(_preTU)
}
display as text "19e done"
