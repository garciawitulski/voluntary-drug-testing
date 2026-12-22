* 03_panel.do - lifter x meet panel of Raw entries for the static and event-study estimates
* Input : data/derived/opl_entries.dta
* Output: data/derived/panel_raw.dta   one row per lifter x Raw meet from 2010, status T or U
*         output_stata/panel_counts.csv
* Definitions
*  - Entries with a valid total (no disqualifications or guests).
*  - Experience (prior meets) and days since the previous meet use the lifter's whole history in any
*    equipment category and year.
*  - When a lifter has several Raw entries at a meet the entry with the highest total is kept; the meet's
*    status comes from all of the lifter's Raw entries there, and mixed meets are excluded.
*  - Event variables come from the lifter's whole Raw sequence (all years): k is the Raw meet number from 0
*    and event_time = k - sw_k (0 = first meet in the new regime).
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

use Name Sex Equipment Federation Date meet_id tested valid_total TotalKg Best3SquatKg Best3BenchKg ///
    Best3DeadliftKg Dots Goodlift BodyweightKg WeightClassKg Age AgeClass n_attempts n_failed ///
    n_failed_squat n_failed_bench n_failed_deadlift _row using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total
drop valid_total
tempfile e
save `e'

* ---- experience with the whole history
keep Name meet_id Date
bysort Name meet_id: keep if _n == 1
sort Name Date meet_id
by Name: gen int n_prior = _n - 1
by Name: gen int days_since_prev = Date - Date[_n - 1]
keep Name meet_id n_prior days_since_prev
tempfile exp
save `exp'

* ---- Raw sequence and first switch
use `e', clear
keep if Equipment == "Raw"
tempfile raw
save `raw'
pld_lifter_meets
pld_per_lifter
keep Name meet_id status k first_t sw_k sw_date n_changes absorbing same_fed n_meets
tempfile seq
save `seq'

* ---- representative entry: highest total at the meet
use `raw', clear
gsort Name meet_id -TotalKg _row
by Name meet_id: keep if _n == 1
drop tested Equipment
merge 1:1 Name meet_id using `seq', keep(match) nogenerate
merge 1:1 Name meet_id using `exp', keep(master match) nogenerate
count
local n_all = r(N)
keep if Date >= td(01jan2010)

gen byte untested = status == "U"
gen int year = year(Date)
gen int event_time = k - sw_k
gen str5 switch_dir = cond(!missing(sw_k) & first_t == 1, "T->U", cond(!missing(sw_k) & first_t == 0, "U->T", "never"))
gen str5 exp_bin = cond(n_prior == 0, "0", cond(n_prior == 1, "1", cond(n_prior == 2, "2", ///
    cond(n_prior <= 4, "3-4", cond(n_prior <= 9, "5-9", "10+")))))
gen str7 gap_bin = cond(missing(days_since_prev), "first", cond(days_since_prev <= 89, "<90", ///
    cond(days_since_prev <= 179, "90-179", cond(days_since_prev <= 364, "180-364", "365+"))))
rename AgeClass age_class
compress
sort Name k
save "$ROOT/data/derived/panel_raw.dta", replace

* ---- counts
count
local rows = r(N)
bysort Name: gen byte _f = _n == 1
count if _f
local lifters = r(N)
summarize untested, meanonly
local shu = r(mean)
bysort Name: egen byte _mn = min(untested)
bysort Name: egen byte _mx = max(untested)
count if _f & _mn != _mx
local both = r(N)
count if _f & switch_dir == "T->U"
local ltu = r(N)
count if _f & switch_dir == "U->T"
local lut = r(N)
count if age_class == ""
local agem = r(N) / `rows'
clear
input str40 item double value
"raw_lifter_meets_all_years_TU" .
"panel_rows" .
"panel_lifters" .
"share_untested_rows" .
"lifters_with_T_and_U_in_panel" .
"lifters_T_to_U" .
"lifters_U_to_T" .
"share_age_class_missing" .
end
replace value = `n_all' in 1
replace value = `rows' in 2
replace value = `lifters' in 3
replace value = `shu' in 4
replace value = `both' in 5
replace value = `ltu' in 6
replace value = `lut' in 7
replace value = `agem' in 8
list, clean noobs
export delimited using "$ROOT/output_stata/panel_counts.csv", replace
