* 14_magnitude.do - what the gain buys in competition terms (Section 6.7, Table S12)
* Inputs: data/derived/panel_raw.dta, data/derived/opl_entries.dta, output_stata/event_study_dcdh.csv,
*         output_stata/extensions_dcdh.csv
* Output: output_stata/magnitude.csv
* For each switcher of the main sample at the first and second meet after the switch (if untested), the actual
* result is compared with the result the lifter would have obtained with a total lower by the estimated effect:
*  - place in the class (same meet, division, weight class, sex and testing status): 1 + number of rivals with a
*    higher total; counts of worse places, lost wins and lost podiums;
*  - percentile of the total among tested Raw totals of the same federation, sex, weight class and year.
* Effect assumptions: the average effect and the effect by sex. The same effect is applied to every lifter of a
* group, so the results describe what the average effect buys.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

import delimited using "$ROOT/output_stata/event_study_dcdh.csv", clear varnames(1) stringcols(1 2)
forvalues j = 1/2 {
    summarize estimate if analysis == "main|T->U|raw" & block == "Effect_`j'", meanonly
    local avg`=`j'-1' = r(mean)
}
import delimited using "$ROOT/output_stata/extensions_dcdh.csv", clear varnames(1) stringcols(1 2)
foreach s in M F {
    forvalues j = 1/2 {
        summarize estimate if analysis == "het_sex_`s'" & block == "Effect_`j'", meanonly
        local sex`s'`=`j'-1' = r(mean)
    }
}
display "average: `avg0' `avg1'; men: `sexM0' `sexM1'; women: `sexF0' `sexF1'"

* entries: representative entry and rivals
use Name Sex Equipment Division WeightClassKg Federation Date tested valid_total TotalKg meet_id _row ///
    using "$ROOT/data/derived/opl_entries.dta", clear
keep if valid_total & Equipment == "Raw"
drop Equipment valid_total
gen int year = year(Date)
tempfile ent
save `ent'
gsort Name meet_id -TotalKg _row
by Name meet_id: keep if _n == 1
keep Name meet_id Division WeightClassKg tested
tempfile rep
save `rep'

* switchers at meets 0 and +1
use Name Sex Federation Date meet_id k untested TotalKg switch_dir event_time using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
keep if switch_dir == "T->U" & inlist(event_time, 0, 1) & untested == 1
merge 1:1 Name meet_id using `rep', keep(master match) nogenerate
keep if Division != ""
gen int year = year(Date)
keep Name meet_id event_time Sex Federation year Division WeightClassKg tested TotalKg
tempfile sw
save `sw'

tempname h
postfile `h' str10 assumption int meet double(lifters mean_delta share_alone_in_class share_rank_worse ///
    share_rank_worse_with_rivals share_win share_win_with_rivals share_lose_win_w_rivals ///
    share_lose_pod_w_rivals lifters_with_pct mean_pct mean_pct_cf mean_pct_change ///
    median_pct_change) using "$ROOT/output_stata/_mag.dta", replace
foreach a in average by_sex {
    forvalues et = 0/1 {
        use `sw' if event_time == `et', clear
        if "`a'" == "average" gen double delta = `avg`et''
        else gen double delta = cond(Sex == "M", `sexM`et'', cond(Sex == "F", `sexF`et'', .))
        keep if !missing(delta)
        gen double cf = TotalKg - delta
        tempfile s
        save `s'
        * rivals
        use `ent', clear
        keep meet_id Division WeightClassKg Sex tested Name TotalKg
        rename (Name TotalKg) (rival rival_total)
        joinby meet_id Division WeightClassKg Sex tested using `s'
        keep if rival != Name
        gen byte b_act = rival_total > TotalKg
        gen byte b_cf = rival_total > cf
        collapse (count) n_rivals = rival_total (sum) beat = b_act beat_cf = b_cf, by(Name meet_id)
        tempfile rv
        save `rv'
        * percentiles among tested Raw totals of the same federation, sex, weight class and year
        use `ent' if tested, clear
        keep Federation Sex WeightClassKg year TotalKg
        rename TotalKg ref_total
        bysort Federation Sex WeightClassKg year: gen long n_ref = _N
        keep if n_ref >= 20
        joinby Federation Sex WeightClassKg year using `s'
        gen byte le_act = ref_total <= TotalKg
        gen byte le_cf = ref_total <= cf
        collapse (mean) n_ref (sum) le_act le_cf, by(Name meet_id)
        gen double pct = 100 * le_act / n_ref
        gen double pct_cf = 100 * le_cf / n_ref
        keep Name meet_id pct pct_cf
        tempfile pc
        save `pc'
        use `s', clear
        merge 1:1 Name meet_id using `rv', keep(master match) nogenerate
        merge 1:1 Name meet_id using `pc', keep(master match) nogenerate
        replace n_rivals = 0 if missing(n_rivals)
        replace beat = 0 if missing(beat)
        replace beat_cf = 0 if missing(beat_cf)
        gen int rank = 1 + beat
        gen int rank_cf = 1 + beat_cf
        gen byte alone = n_rivals == 0
        gen byte win = rank == 1
        gen byte pod = rank <= 3
        gen byte worse = rank_cf > rank
        gen byte lose_win = rank_cf > 1
        gen byte lose_pod = rank_cf > 3
        gen double dpct = pct - pct_cf
        local L = _N
        foreach v in delta alone worse win {
            summarize `v', meanonly
            local m_`v' = r(mean)
        }
        summarize worse if !alone, meanonly
        local m_worse_r = r(mean)
        summarize win if !alone, meanonly
        local m_win_r = r(mean)
        summarize lose_win if win & !alone, meanonly
        local m_lw = r(mean)
        summarize lose_pod if pod & !alone, meanonly
        local m_lp = r(mean)
        count if !missing(pct)
        local npct = r(N)
        summarize pct, meanonly
        local mp = r(mean)
        summarize pct_cf, meanonly
        local mpcf = r(mean)
        summarize dpct, detail
        local md = r(mean)
        local medd = r(p50)
        post `h' ("`a'") (`et') (`L') (`m_delta') (`m_alone') (`m_worse') (`m_worse_r') (`m_win') (`m_win_r') ///
            (`m_lw') (`m_lp') (`npct') (`mp') (`mpcf') (`md') (`medd')
    }
}
postclose `h'
use "$ROOT/output_stata/_mag.dta", clear
erase "$ROOT/output_stata/_mag.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/magnitude.csv", replace
