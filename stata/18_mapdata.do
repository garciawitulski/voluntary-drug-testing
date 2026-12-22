* 18_mapdata.do - meet locations and the list of federations of the within-federation sample, for the map figure
*   and for the classification of federations by how they test their tested divisions
* Input : data/raw/openpowerlifting-latest.zip (meet town, which opl_entries.dta does not keep),
*         data/derived/opl_entries.dta, data/derived/panel_raw.dta
* Output: output_stata/map_meets.csv          one row per meet of the within-federation sample: federation, parent
*                                             federation, date, country, state, town, lifter-meets by regime and
*                                             first untested meets of switchers from tested to untested competition
*         output_stata/within_federations.csv one row per federation of the within-federation sample
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

* ---- meet town from the release (columns 35 to 41 of the file: Federation ... MeetName)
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
* the unzipped copy is removed; the zip itself is never modified
local files : dir "`scratch'/`sub'" files "*"
foreach f of local files {
    capture erase "`scratch'/`sub'/`f'"
}
capture rmdir "`scratch'/`sub'"

* ---- one row per meet with its location
use meet_id Federation Date MeetName MeetCountry MeetState ParentFederation using "$ROOT/data/derived/opl_entries.dta", clear
bysort meet_id: keep if _n == 1
merge 1:1 Federation Date MeetName using `town', keep(master match)
count if _merge == 1
display as text "meets without a town record: " r(N)
drop _merge
tempfile meets
save `meets'

* ---- within-federation sample: lifter-meets by meet
use Name Date k untested Federation switch_dir event_time meet_id using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
gen byte first_u = switch_dir == "T->U" & event_time == 0
gen byte tested_lm = !untested
merge m:1 meet_id using `meets', keepusing(MeetCountry MeetState ParentFederation) keep(master match) nogenerate
count
display as text "within-federation lifter-meets: " r(N)
count if MeetCountry == "USA"
display as text "  of which at meets in the USA: " r(N)
count if first_u
display as text "first untested meets of switchers from tested to untested: " r(N)
count if first_u & MeetCountry == "USA"
display as text "  of which in the USA: " r(N)
tempfile w
save `w'
collapse (count) n_lm = untested (sum) n_untested = untested n_tested = tested_lm n_switch = first_u, by(meet_id)
merge 1:1 meet_id using `meets', keep(match) nogenerate
order meet_id Federation ParentFederation Date MeetCountry MeetState MeetTown MeetName
format Date %tdCCYY-NN-DD
export delimited using "$ROOT/output_stata/map_meets.csv", replace datafmt
count
display as text "meets of the within-federation sample: " r(N)

* ---- one row per federation
use `w', clear
bysort Name: gen byte _first = _n == 1
gen byte sw_tu = _first & switch_dir == "T->U"
gen byte sw_ut = _first & switch_dir == "U->T"
gen byte usa = MeetCountry == "USA"
gen int yr = year(Date)
replace ParentFederation = "(none)" if ParentFederation == ""
bysort Federation ParentFederation: gen long _np = _N
bysort Federation (_np): gen parent = ParentFederation[_N]
bysort Federation MeetCountry: gen long _nc = _N
bysort Federation (_nc): gen country = MeetCountry[_N]
collapse (count) lifter_meets = untested (sum) lifters = _first switchers_tu = sw_tu switchers_ut = sw_ut ///
    untested_lm = untested (mean) share_untested = untested share_usa = usa (min) first_year = yr ///
    (max) last_year = yr (first) parent country, by(Federation)
gsort -switchers_tu -lifter_meets
export delimited using "$ROOT/output_stata/within_federations.csv", replace
list Federation parent country lifters switchers_tu share_untested in 1/25, noobs clean
