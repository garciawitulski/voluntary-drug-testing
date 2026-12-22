* 19b_events.do - meets and events at which both regimes were available
* Input : data/raw/openpowerlifting-latest.zip (meet town, which opl_entries.dta does not keep),
*         data/derived/opl_entries.dta, data/derived/panel_raw.dta
* Output: output_stata/revision_events_meta.csv     counts of first switches at meets and events with both regimes
*         output_stata/revision_event_pairs.csv     every event of two or more meets with both regimes, for checking
*         output_stata/revision_event_contrast.csv  four specifications of the within-event contrast
*         output_stata/revision_event_comp.csv      composition of the contrast sample and of the main sample
* An event groups the meets of one federation held in the same town (country, state and town) on consecutive days,
*  so a tested meet on Saturday and an untested meet on Sunday at the same venue form one event. A meet or an event
*  has both regimes when valid Raw entries of both kinds are recorded there. An event without entries of one kind may
*  still have offered that division.
* Contrast: at events with both regimes, lifters whose first untested meet is the event (switchers) against lifters who
*  compete tested there and have not competed untested before (stayers). Both groups' previous Raw meet is tested and in
*  the same federation. Outcome: change in total from the previous meet (kg; also 100 x log points), and, as a placebo,
*  the change from the meet before that to the previous meet. Ladder: (1) unadjusted; (2) sex, experience (career meet
*  1, 2, 3-4, 5-9, 10+), total at the previous meet and its square, days since the previous meet (<90, 90-179,
*  180-364, 365+); (3) plus federation-by-town fixed effects; (4) plus event fixed effects. Common sample: the
*  observations of column (4). Standard errors clustered by lifter.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

* ---- meet town from the release (columns 35 to 41: Federation ... MeetName)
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

* ---- meets: valid Raw entries by regime, all lifters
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
bysort event_id: gen int ev_meets = _N
gen byte both_meet = n_raw_t > 0 & n_raw_u > 0
gen byte both_event = ev_t > 0 & ev_u > 0
count if both_meet
display as text "meets with Raw entries of both kinds: " r(N)
count if both_event & !both_meet
display as text "meets of events with both kinds, without both kinds themselves: " r(N)
preserve
keep if ev_meets >= 2 & both_event
sort event_id Date meet_id
keep event_id Federation MeetCountry MeetState MeetTown Date MeetName n_raw_t n_raw_u
format Date %tdCCYY-NN-DD
export delimited using "$ROOT/output_stata/revision_event_pairs.csv", replace datafmt
count
display as text "meets in multi-meet events with both kinds: " r(N)
restore
keep meet_id event_id place_id both_meet both_event ev_meets
tempfile ev
save `ev'

* ---- first switches of the main sample at meets and events with both regimes
use Name Sex Date meet_id k untested TotalKg Federation switch_dir event_time first_t using "$ROOT/data/derived/panel_raw.dta", clear
merge m:1 meet_id using `ev', keep(master match) nogenerate
sort Name k
by Name: gen double tot_prev = TotalKg[_n - 1]
by Name: gen double tot_prev2 = TotalKg[_n - 2]
by Name: gen byte unt_prev = untested[_n - 1]
by Name: gen byte unt_prev2 = untested[_n - 2]
by Name: gen str60 fed_prev = Federation[_n - 1]
by Name: gen str60 fed_prev2 = Federation[_n - 2]
by Name: gen double date_prev = Date[_n - 1]
by Name: gen int _cu = sum(untested)
gen int n_unt_before = _cu - untested
drop _cu
tempfile pan
save `pan'

pld_within
gen byte sw0 = switch_dir == "T->U" & event_time == 0
count if sw0
local n_sw0 = r(N)
count if sw0 & both_meet
local n_sw0_meet = r(N)
count if sw0 & both_event
local n_sw0_event = r(N)
count if sw0 & both_event & Federation == "USPA"
local n_sw0_event_uspa = r(N)
* composition of the main sample's switchers at meet 0 (previous meet observed)
gen double dtot = TotalKg - tot_prev
gen int gap_d = Date - date_prev
gen byte women = Sex == "F"
gen byte uspa = Federation == "USPA"
preserve
keep if sw0 & !missing(tot_prev)
collapse (count) n = dtot (mean) women uspa tot_prev k gap_d dtot
gen str20 group = "main_switchers"
tempfile cm
save `cm'
restore

* ---- contrast sample
use `pan', clear
gen byte switcher = switch_dir == "T->U" & event_time == 0 & untested == 1 & n_unt_before == 0
gen byte stayer = untested == 0 & n_unt_before == 0
keep if (switcher | stayer) & both_event & !missing(tot_prev) & unt_prev == 0 & fed_prev == Federation
* the previous meet must precede the event: lifters who compete tested and untested on consecutive days of one event
*  (a previous meet 3 days or less before) are counted and set aside
gen int _gap = Date - date_prev
count if switcher & _gap <= 3
local n_sw_double = r(N)
display as text "switchers whose previous tested meet is in the same event (3 days or less before): " `n_sw_double'
drop if _gap <= 3
drop _gap
bysort event_id: egen int ev_sw = total(switcher)
bysort event_id: egen int ev_st = total(stayer)
keep if ev_sw >= 1 & ev_st >= 1
gen double dtot = TotalKg - tot_prev
gen double dlog = 100 * (ln(TotalKg) - ln(tot_prev))
gen double dtot_pre = tot_prev - tot_prev2 if unt_prev2 == 0 & fed_prev2 == Federation & !missing(tot_prev2)
gen int gap_d = Date - date_prev
gen byte gapb = cond(gap_d < 90, 1, cond(gap_d < 180, 2, cond(gap_d < 365, 3, 4)))
gen byte expb = cond(k == 1, 1, cond(k == 2, 2, cond(k <= 4, 3, cond(k <= 9, 4, 5))))
gen double tp100 = tot_prev / 100
gen double tp100sq = tp100^2
egen int c_sex = group(Sex), missing
egen long gid = group(Name)
gen byte women = Sex == "F"
gen byte uspa = Federation == "USPA"
egen long fed_id = group(Federation)

local ctl i.c_sex i.expb tp100 tp100sq i.gapb
tempname h
postfile `h' str10 outcome byte col double(b se p n n_sw n_st n_ev n_fed n_lifters mean_y_st) ///
    using "$ROOT/output_stata/_evc.dta", replace
gen double dtot365 = TotalKg - tot_prev if Date - date_prev < 365
foreach y in dtot dlog dtot_pre dtot365 {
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
        quietly summarize `y' if _cs & stayer, meanonly
        local my = r(mean)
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
        post `h' ("`y'") (`c') (`b') (`se') (`p') (`n') (`nsw') (`nst') (`nev') (`nfed') (`nlif') (`my')
        display as text "`y' col `c': b = " %6.2f `b' " se = " %5.2f `se' " n = " `n' " switchers = " `nsw' " events = " `nev'
    }
}
postclose `h'

* composition: contrast switchers and stayers (sample of the total-change specification)
capture drop _cs
quietly reghdfe dtot switcher `ctl', absorb(event_id) vce(cluster gid event_id)
gen byte _cs = e(sample)
quietly count if _cs & switcher & uspa
local n_c_uspa = r(N)
preserve
keep if _cs
gen str20 group = cond(switcher, "contrast_switchers", "contrast_stayers")
collapse (count) n = dtot (mean) women uspa tot_prev k gap_d dtot, by(group)
append using `cm'
list, noobs clean
export delimited using "$ROOT/output_stata/revision_event_comp.csv", replace
restore
* federations of the contrast switchers
preserve
keep if _cs & switcher
contract Federation, freq(n)
gsort -n
list in 1/10, noobs clean
restore

use "$ROOT/output_stata/_evc.dta", clear
export delimited using "$ROOT/output_stata/revision_event_contrast.csv", replace
erase "$ROOT/output_stata/_evc.dta"
clear
input str40 item double value
"main_first_switches" .
"main_first_switches_at_meet_with_both" .
"main_first_switches_at_event_with_both" .
"main_first_switches_at_event_with_both_uspa" .
"contrast_switchers_uspa" .
"switchers_same_event_double" .
end
replace value = `n_sw0' in 1
replace value = `n_sw0_meet' in 2
replace value = `n_sw0_event' in 3
replace value = `n_sw0_event_uspa' in 4
replace value = `n_c_uspa' in 5
replace value = `n_sw_double' in 6
list, noobs clean
export delimited using "$ROOT/output_stata/revision_events_meta.csv", replace
display as text "19b done"
