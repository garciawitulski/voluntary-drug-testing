* 08_descriptives.do - summary statistics (Table 1)
* Input : data/derived/panel_raw.dta
* Output: output_stata/descriptives.csv
* Groups: lifters who switch T->U (meets before the switch), U->T (meets before the switch), always tested and
* always untested (all their meets), in the full Raw panel and in the main estimation sample (pld_main: eligibility
* from the history up to each meet, at least two meets per lifter).
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

use "$ROOT/data/derived/panel_raw.dta", clear
gen double female = Sex == "F"
bysort Name: gen int meets_in_panel = _N
gen byte nine = n_attempts == 9
bysort Federation: egen double _shu = mean(untested)
bysort Name Federation: gen byte _nf = _n == 1
bysort Name: egen int _nfed = total(_nf)
gen byte within_fed = _nfed == 1 & _shu > 0.02 & _shu < 0.98
tempfile p
save `p'

tempname h
postfile `h' str30 sample str40 group double(lifters lifter_meets share_female age bodyweight_kg total_kg dots ///
    meets_per_lifter_in_panel share_nine_attempts) using "$ROOT/output_stata/_desc.dta", replace
foreach smp in "Full Raw panel" "Main estimation sample" {
    forvalues g = 1/4 {
        use `p', clear
        if "`smp'" == "Main estimation sample" {
            pld_main
            bysort Name: replace meets_in_panel = _N
        }
        if `g' == 1 {
            keep if switch_dir == "T->U" & event_time < 0
            local lab "Tested to untested (before switch)"
        }
        if `g' == 2 {
            keep if switch_dir == "U->T" & event_time < 0
            local lab "Untested to tested (before switch)"
        }
        if `g' == 3 {
            keep if switch_dir == "never" & untested == 0
            local lab "Always tested"
        }
        if `g' == 4 {
            keep if switch_dir == "never" & untested == 1
            local lab "Always untested"
        }
        local lm = _N
        foreach v in female Age BodyweightKg TotalKg Dots nine {
            summarize `v', meanonly
            local m_`v' = r(mean)
        }
        bysort Name: gen byte _f = _n == 1
        count if _f
        local L = r(N)
        summarize meets_in_panel if _f, meanonly
        local mp = r(mean)
        post `h' ("`smp'") ("`lab'") (`L') (`lm') (`m_female') (`m_Age') (`m_BodyweightKg') (`m_TotalKg') ///
            (`m_Dots') (`mp') (`m_nine')
    }
}
postclose `h'
use "$ROOT/output_stata/_desc.dta", clear
erase "$ROOT/output_stata/_desc.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/descriptives.csv", replace
