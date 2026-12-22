* 13_sorting.do - sorting on realized gains: do lifters who gain little at their first untested meet return to testing?
* Inputs: data/derived/panel_raw.dta, data/derived/opl_entries.dta
* Output: output_stata/sorting_return.csv  linear probability models of returning to tested competition
*         output_stata/sorting_bins.csv    return rate by quintile of the realized gain
*         output_stata/sorting_meta.csv
* Sample: switchers T->U of the main event-study sample observed at meets -1 and 0.
* Realized gain at the first untested meet (g): change in total from meet -1 to meet 0, net of the change predicted
*  for a lifter of the same federation who stays tested at the same career stage. The prediction comes from a
*  regression, over consecutive tested meets of lifters who have not yet switched, of the change in total on
*  career-meet indicators (k = 1..9, 10+), federation and year indicators and the time between meets in years.
* Outcome: returns = 1 if meet +1 is tested. Models: returns on g (per 10 kg) with sex, age at the first panel meet
*  (<24, 24-39, 40+), total at meet -1 (per 100 kg), time to meet +1, federation and year fixed effects;
*  heteroskedasticity-robust standard errors (one observation per lifter). Robustness: placings at meet 0,
*  trimming 1% of each tail of g, the residual gain before the switch (meet -2 to -1) as a placebo, and outcomes
*  that do not condition on observing meet +1.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

use Name Sex Age Date meet_id k untested TotalKg Federation switch_dir event_time using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
sort gid k
by gid: gen double dY = TotalKg - TotalKg[_n - 1]
by gid: gen double gap_y = (Date - Date[_n - 1]) / 365.25
by gid: gen int k_prev = k[_n - 1]
by gid: gen byte unt_prev = untested[_n - 1]
gen int _ka = k if !missing(Age)
by gid: egen int _kmin = min(_ka)
gen double _a0 = Age if k == _kmin
by gid: egen double age0 = max(_a0)
drop _ka _kmin _a0
sort gid k
gen int year = year(Date)
gen int kbin = min(k, 10)
egen int fed = group(Federation)

* predicted change for comparison lifters
gen byte consec = k_prev == k - 1 & !missing(dY)
gen byte not_yet = switch_dir == "never" | (switch_dir == "T->U" & event_time < 0)
regress dY gap_y i.kbin i.fed i.year if consec & not_yet & untested == 0 & unt_prev == 0
local npairs = e(N)
local gapcoef = _b[gap_y]
predict double dY_hat, xb
* no prediction for career-meet, federation or year levels absent from the comparison pairs
gen byte _est = e(sample)
foreach v in kbin fed year {
    bysort `v': egen byte _ok_`v' = max(_est)
}
replace dY_hat = . if !(_ok_kbin & _ok_fed & _ok_year)
drop _est _ok_*
sort gid k
gen double res = dY - dY_hat if switch_dir == "T->U" & consec & unt_prev == 0

* class outcomes at meet 0: place among rivals in the same meet, division, weight class, sex and testing status
preserve
use Name Sex Equipment Division WeightClassKg tested valid_total TotalKg meet_id _row using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total & Equipment == "Raw"
gsort Name meet_id -TotalKg _row
by Name meet_id: gen byte rep = _n == 1
tempfile ent
save `ent'
restore
preserve
keep if switch_dir == "T->U" & event_time == 0
keep Name meet_id TotalKg
merge 1:m Name meet_id using `ent', keep(match) nogenerate keepusing(Division WeightClassKg Sex tested rep)
keep if rep
drop rep
rename (Name TotalKg) (focal focal_total)
tempfile foc
save `foc'
use `ent', clear
keep meet_id Division WeightClassKg Sex tested Name TotalKg
rename (Name TotalKg) (rival rival_total)
joinby meet_id Division WeightClassKg Sex tested using `foc'
keep if rival != focal
gen byte beat = rival_total > focal_total
collapse (count) n_rivals = rival_total (sum) n_beat = beat, by(focal)
rename focal Name
tempfile cls
save `cls'
restore

* switchers at meet 0
preserve
keep if switch_dir == "T->U" & event_time == -1 & !missing(res)
keep Name res
rename res g_pre
tempfile gpre
save `gpre'
restore
* next Raw meet in any federation (the main sample ends a lifter's panel at a change of federation)
preserve
use Name k untested Date Federation using "$ROOT/data/derived/panel_raw.dta", clear
rename (k untested Date Federation) (k1 unt1 date1 fed1)
tempfile fullnext
save `fullnext'
restore
preserve
keep if switch_dir == "T->U" & event_time == 0
keep Name k Federation
gen int k1 = k + 1
merge 1:1 Name k1 using `fullnext', keep(master match) nogenerate
gen byte other_fed1 = fed1 != Federation if !missing(fed1)
keep Name unt1 date1 other_fed1
tempfile nxt
save `nxt'
restore
keep if switch_dir == "T->U" & event_time == 0 & !missing(res)
merge 1:1 Name using `gpre', keep(master match) nogenerate
merge 1:1 Name using `nxt', keep(master match) nogenerate
merge 1:1 Name using `cls', keep(master match) nogenerate
replace n_rivals = 0 if missing(n_rivals)
replace n_beat = 0 if missing(n_beat)
gen int place = 1 + n_beat
gen byte won = place == 1
gen byte alone = n_rivals == 0
gen byte place_bin = min(place, 4)
gen double g10 = res / 10
gen double gpre10 = g_pre / 10
gen double tot100 = (TotalKg - dY) / 100
gen str5 age_bin = cond(missing(age0), "", cond(age0 <= 23.99, "<24", cond(age0 <= 39.99, "24-39", "40+")))
egen int c_age = group(age_bin), missing
egen int c_sex = group(Sex)
gen byte observed_p1 = !missing(unt1)
gen byte returns = unt1 == 0 if observed_p1
gen byte returns_all = unt1 == 0
gen byte stays_untested = unt1 == 1
gen byte exits = !observed_p1
gen double gap1_y = (date1 - Date) / 365.25
_pctile res if observed_p1, percentiles(1 99)
local lo = r(r1)
local hi = r(r2)
local base i.c_sex i.c_age tot100 gap1_y

tempname h
postfile `h' str30 spec str10 variable double(coef se p n mean_y) using "$ROOT/output_stata/_sort.dta", replace
local i = 0
foreach s in bivariate controls main place_controls trim_1pct placebo_pre_gain both_gains_g both_gains_pre ///
    uncond_stays_untested uncond_returns uncond_exits attrition {
    local y returns
    local x g10
    local v g10
    local cond observed_p1
    local fe absorb(fed year)
    local rhs `base'
    if "`s'" == "bivariate" {
        local rhs
        local fe noabsorb
    }
    if "`s'" == "controls" local fe noabsorb
    if "`s'" == "place_controls" local rhs won alone i.place_bin `base'
    if "`s'" == "trim_1pct" local cond observed_p1 & res >= `lo' & res <= `hi'
    if "`s'" == "placebo_pre_gain" {
        local x gpre10
        local v gpre10
        local cond observed_p1 & !missing(g_pre)
    }
    if inlist("`s'", "both_gains_g", "both_gains_pre") {
        local x g10 gpre10
        local cond observed_p1 & !missing(g_pre)
        if "`s'" == "both_gains_pre" local v gpre10
    }
    if substr("`s'", 1, 7) == "uncond_" | "`s'" == "attrition" {
        local cond 1
        local rhs i.c_sex i.c_age tot100
        if "`s'" == "uncond_stays_untested" local y stays_untested
        if "`s'" == "uncond_returns" local y returns_all
        if "`s'" == "uncond_exits" local y exits
        if "`s'" == "attrition" local y observed_p1
    }
    reghdfe `y' `x' `rhs' if `cond', `fe' vce(robust) keepsingletons
    local b = _b[`v']
    local se = _se[`v']
    local pv = 2 * ttail(e(df_r), abs(`b' / `se'))
    local N = e(N)
    summarize `y' if e(sample), meanonly
    post `h' ("`s'") ("`v'") (`b') (`se') (`pv') (`N') (r(mean))
}
postclose `h'

* return rate by quintile of the realized gain
preserve
keep if observed_p1
xtile g_q = res, nquantiles(5)
collapse (mean) g_mean = res return_rate = returns (count) n = returns, by(g_q)
gen double se = sqrt(return_rate * (1 - return_rate) / n)
export delimited using "$ROOT/output_stata/sorting_bins.csv", replace
restore

count
local nsw = r(N)
count if observed_p1
local nobs = r(N)
summarize res, detail
local mg = r(mean)
local sdg = r(sd)
local medg = r(p50)
summarize returns, meanonly
local rr = r(mean)
xtile _q5 = res if observed_p1, nquantiles(5)
summarize won if _q5 == 5, meanonly
local wtop = r(mean)
summarize won if _q5 < 5 & !missing(_q5), meanonly
local wrest = r(mean)

use "$ROOT/output_stata/_sort.dta", clear
erase "$ROOT/output_stata/_sort.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/sorting_return.csv", replace
clear
input str30 item double value
"comparison_pairs" .
"gap_coef_kg_per_year" .
"switchers_with_g" .
"switchers_observed_p1" .
"mean_g" .
"sd_g" .
"median_g" .
"return_rate" .
"trim_lo" .
"trim_hi" .
"share_won_top_quintile" .
"share_won_rest" .
end
local vals `npairs' `gapcoef' `nsw' `nobs' `mg' `sdg' `medg' `rr' `lo' `hi' `wtop' `wrest'
forvalues i = 1/12 {
    local x : word `i' of `vals'
    replace value = `x' in `i'
}
list, clean noobs
export delimited using "$ROOT/output_stata/sorting_meta.csv", replace
