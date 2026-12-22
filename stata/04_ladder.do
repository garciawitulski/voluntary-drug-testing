* 04_ladder.do - four-column ladder: competition total on competing untested (Table 2)
* Input : data/derived/panel_raw.dta
* Output: output_stata/ladder.csv
* Same sample in the four columns: Raw lifter-meets from 2010, status T or U, with the age class recorded.
*  (1) TotalKg on untested
*  (2) + age-class, experience and gap indicators and sex
*  (3) + lifter fixed effects
*  (4) + year fixed effects (additive)
* Standard errors clustered by lifter. Singletons are kept so that N is identical across columns; lifters
* with one meet do not contribute to identification in (3) and (4).
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

use Name year TotalKg untested age_class exp_bin gap_bin Sex using "$ROOT/data/derived/panel_raw.dta", clear
keep if age_class != "" & !missing(TotalKg) & Sex != ""
egen long lid = group(Name)
foreach v in age_class exp_bin gap_bin Sex {
    egen int c_`v' = group(`v')
}
local ctrl i.c_age_class i.c_exp_bin i.c_gap_bin i.c_Sex
summarize TotalKg, meanonly
local mean_y = r(mean)
bysort lid: egen byte _mn = min(untested)
bysort lid: egen byte _mx = max(untested)
bysort lid: gen byte _f = _n == 1
count if _f & _mn != _mx
local both = r(N)
count if _f
local G = r(N)

tempname h
postfile `h' str4 column double(coef se pvalue n clusters mean_y fe_lifter fe_year lifters_T_and_U) ///
    using "$ROOT/output_stata/_ladder.dta", replace
forvalues c = 1/4 {
    if `c' == 1 reghdfe TotalKg untested, noabsorb vce(cluster lid)
    if `c' == 2 reghdfe TotalKg untested `ctrl', noabsorb vce(cluster lid)
    if `c' == 3 reghdfe TotalKg untested `ctrl', absorb(lid) vce(cluster lid) keepsingletons
    if `c' == 4 reghdfe TotalKg untested `ctrl', absorb(lid year) vce(cluster lid) keepsingletons
    local b = _b[untested]
    local s = _se[untested]
    local p = 2 * ttail(e(df_r), abs(`b' / `s'))
    post `h' ("(`c')") (`b') (`s') (`p') (e(N)) (`G') (`mean_y') (`c' >= 3) (`c' == 4) (`both')
}
postclose `h'
use "$ROOT/output_stata/_ladder.dta", clear
erase "$ROOT/output_stata/_ladder.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/ladder.csv", replace
