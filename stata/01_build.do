* 01_build.do - reads the OpenPowerlifting bulk release and builds the entry-level file
* Input : data/raw/openpowerlifting-latest.zip (release of 28 November 2026; never downloaded again)
* Output: data/derived/opl_entries.dta  one row per full-power (SBD) entry, no-shows excluded,
*                                     disqualified, doping-disqualified and guest entries flagged, not dropped
*         output/build_counts.csv      row counts of each step
* Tested is an entry-level flag: "Yes" when the division counts as drug-tested.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

* ---- unzip the release into a scratch folder (the zip itself is never modified)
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
display as text "reading `sub'/`csv'"

* ---- import with explicit column types (42 columns in the documented order)
import delimited using "`scratch'/`sub'/`csv'", varnames(1) case(preserve) encoding("utf-8") ///
    bindquote(strict) stringcols(1/4 6/8 10 27 32/42) numericcols(5 9 11/26 28/31) clear
gen long _row = _n
local n_raw = _N
keep if Event == "SBD" & Place != "NS"
local n_sbd = _N
drop Event Squat4Kg Bench4Kg Deadlift4Kg Wilks Glossbrenner MeetTown State

* ---- dates and flags
gen Date_d = date(Date, "YMD")
format Date_d %td
count if missing(Date_d)
local n_bad_date = r(N)
drop if missing(Date_d)
drop Date
rename Date_d Date
gen byte tested = Tested == "Yes"
gen byte dq = inlist(Place, "DQ", "DD")
gen byte dd = Place == "DD"
gen byte guest = Place == "G"
gen byte valid_total = !missing(TotalKg) & TotalKg > 0 & !dq & !guest

* attempts: OpenPowerlifting records failed attempts with a negative sign
local att Squat1Kg Squat2Kg Squat3Kg Bench1Kg Bench2Kg Bench3Kg Deadlift1Kg Deadlift2Kg Deadlift3Kg
egen byte n_attempts = rownonmiss(`att')
gen byte n_failed = 0
foreach v of local att {
    replace n_failed = n_failed + (!missing(`v') & `v' < 0)
}
foreach lift in Squat Bench Deadlift {
    local l = lower("`lift'")
    gen byte n_failed_`l' = (!missing(`lift'1Kg) & `lift'1Kg < 0) + (!missing(`lift'2Kg) & `lift'2Kg < 0) ///
        + (!missing(`lift'3Kg) & `lift'3Kg < 0)
}

* meet identifier: federation x date x meet name, numbered in order of first appearance in the release
bysort Federation Date MeetName (_row): gen long _first = _row[1]
egen long meet_id = group(_first)
drop _first

compress
sort _row
save "$ROOT/data/derived/opl_entries.dta", replace

* ---- counts for the log
count if valid_total
local n_valid = r(N)
count if dq
local n_dq = r(N)
count if dd
local n_dd = r(N)
preserve
keep if valid_total
bysort Name: gen byte _f = _n == 1
count if _f
local lifters = r(N)
bysort meet_id: gen byte _m = _n == 1
count if _m
local meets = r(N)
summarize tested, meanonly
local sh_t = r(mean)
restore
clear
input str40 item double value
"rows_raw" .
"rows_sbd_without_noshow" .
"rows_bad_date" .
"rows_valid_total" .
"rows_dq" .
"rows_dd" .
"lifters_valid" .
"meets_valid" .
"share_tested_valid" .
end
replace value = `n_raw' in 1
replace value = `n_sbd' in 2
replace value = `n_bad_date' in 3
replace value = `n_valid' in 4
replace value = `n_dq' in 5
replace value = `n_dd' in 6
replace value = `lifters' in 7
replace value = `meets' in 8
replace value = `sh_t' in 9
list, clean noobs
export delimited using "$ROOT/output_stata/build_counts.csv", replace
