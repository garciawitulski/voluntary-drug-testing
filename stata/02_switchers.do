* 02_switchers.do - counts lifters who switch between tested and untested competition
* Input : data/derived/opl_entries.dta
* Output: output_stata/switch_counts.csv            counts by sample, sex and direction (Table S1)
*         output_stata/switch_cohorts_by_year.csv   switchers by year of first switch (Table S8)
*         output_stata/switch_federation_pairs.csv  most common (federation before, after) pairs (Table S2)
* Unit: lifter x meet with a valid total. Status T (all entries tested), U (none) or M (mixed; dropped from the
* sequence and counted apart). First switch T->U: first meet T, a later meet U; the event is the first U meet.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

tempfile counts cohorts pairs
local first = 1
foreach sample in all_equipment raw {
    use Name Sex Equipment Federation Date meet_id tested valid_total _row using "$ROOT/data/derived/opl_entries.dta", clear
    keep if valid_total
    if "`sample'" == "raw" keep if Equipment == "Raw"
    pld_lifter_meets
    count if status == "M"
    local n_mixed = r(N)
    bysort Name status: gen byte _f = _n == 1 & status == "M"
    count if _f == 1
    local l_mixed = r(N)
    drop _f
    pld_per_lifter
    * one row per lifter
    bysort Name: keep if _n == 1
    gen int sw_year = year(sw_date)
    tempfile per
    save `per'

    * --- counts by sex and direction
    foreach sex in All M F {
        use `per', clear
        if "`sex'" != "All" keep if lifter_sex == "`sex'"
        count
        local lifters = r(N)
        count if n_meets >= 2
        local l2 = r(N)
        count if first_t & missing(sw_k) & n_meets >= 2
        local nevT = r(N)
        count if !first_t & missing(sw_k) & n_meets >= 2
        local nevU = r(N)
        foreach dir in TU UT {
            preserve
            if "`dir'" == "TU" keep if first_t == 1 & !missing(sw_k)
            else keep if first_t == 0 & !missing(sw_k)
            local direction = cond("`dir'" == "TU", "T->U", "U->T")
            count
            local sw = r(N)
            quietly count if n_pre >= 2
            local pre2 = r(N)
            quietly count if n_pre >= 2 & n_post >= 2
            local p22 = r(N)
            quietly count if n_pre >= 3 & n_post >= 3
            local p33 = r(N)
            quietly count if absorbing
            local abs = r(N)
            quietly count if absorbing & n_pre >= 2 & n_post >= 2
            local abs22 = r(N)
            quietly count if sw_year >= 2010
            local s2010 = r(N)
            quietly count if same_fed == 1
            local sf = r(N)
            quietly count if same_day == 1
            local sd = r(N)
            quietly summarize gap_days, detail
            local gmed = r(p50)
            quietly summarize sw_year
            local ymin = r(min)
            local ymax = r(max)
            clear
            set obs 1
            gen str20 sample = "`sample'"
            gen str3 sex = "`sex'"
            gen str25 direction = "`direction'"
            gen double lifters = `lifters'
            gen double lifters_2plus_meets = `l2'
            gen double never_switch_T_2plus = `nevT'
            gen double never_switch_U_2plus = `nevU'
            gen double switchers = `sw'
            gen double pre2 = `pre2'
            gen double pre2_post2 = `p22'
            gen double pre3_post3 = `p33'
            gen double absorbing = `abs'
            gen double absorbing_pre2_post2 = `abs22'
            gen double switch_2010plus = `s2010'
            gen double return_to_start = `sw' - `abs'
            gen double same_federation = `sf'
            gen double other_federation = `sw' - `sf'
            gen double same_day = `sd'
            gen double gap_days_median = `gmed'
            gen double switch_year_min = `ymin'
            gen double switch_year_max = `ymax'
            if `first' {
                save `counts'
                local first = 0
            }
            else {
                append using `counts'
                save `counts', replace
            }
            restore
        }
    }
    use `counts', clear
    local nn = _N + 1
    set obs `nn'
    replace sample = "`sample'" in `nn'
    replace sex = "All" in `nn'
    replace direction = "mixed lifter-meets" in `nn'
    replace switchers = `n_mixed' in `nn'
    replace lifters = `l_mixed' in `nn'
    save `counts', replace

    * --- cohorts by year of first switch
    use `per', clear
    keep if !missing(sw_k)
    gen str4 direction = cond(first_t == 1, "T->U", "U->T")
    contract direction sw_year, freq(switchers)
    rename sw_year year
    gen str20 sample = "`sample'"
    capture append using `cohorts'
    save `cohorts', replace

    * --- federation pairs at the first switch (15 most common per direction)
    use `per', clear
    keep if !missing(sw_k)
    gen str4 direction = cond(first_t == 1, "T->U", "U->T")
    contract direction pre_fed sw_fed, freq(switchers)
    gsort direction -switchers pre_fed sw_fed
    by direction: keep if _n <= 15
    rename (pre_fed sw_fed) (fed_before fed_after)
    gen str20 sample = "`sample'"
    capture append using `pairs'
    save `pairs', replace
}
use `counts', clear
order sample sex direction
export delimited using "$ROOT/output_stata/switch_counts.csv", replace
list sample sex direction lifters switchers same_federation if sex == "All", clean noobs
use `cohorts', clear
order sample direction year switchers
sort sample direction year
export delimited using "$ROOT/output_stata/switch_cohorts_by_year.csv", replace
use `pairs', clear
order sample direction fed_before fed_after switchers
export delimited using "$ROOT/output_stata/switch_federation_pairs.csv", replace
