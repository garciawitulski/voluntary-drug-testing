* 11_sanctioned.do - benchmark from lifters disqualified for doping (Table 8, Table S10, Figure 7)
* Input : data/derived/opl_entries.dta
* Output: output_stata/sanctioned_dcdh.csv   event-study runs by analysis
*         output_stata/sanctioned_path.csv   change in total from meet -1, sanctioned lifters observed at -3 to 0
*         output_stata/sanctioned_meta.csv   sample description
* Design
*  - Unit: lifter x equipment category (Raw, Wraps, Single-ply, Multi-ply) sequence of tested meets from 2005,
*    one row per meet (the entry with the highest total; a doping disqualification takes precedence).
*    k = meet number within the sequence (from 0).
*  - Treated: lifters with a doping disqualification (Place = DD). OpenPowerlifting records no total at the
*    sanctioned meet but keeps the best lifts, so the total there is the sum of the three best lifts when all
*    three are positive. The first sanction is used, later meets are dropped and at least one earlier tested meet is
*    required. Sanctions whose reconstructed total differs from the previous total by more than 50% are dropped.
*  - Comparison: sequences of never-sanctioned lifters whose modal federation is one of the sanctioned lifters'
*    federations; a fixed 30% random sample of them (seed 2026). Comparisons within modal federation x equipment,
*    calendar time in years as a control. Stratified version (suffix _s, the main one): comparisons also within
*    quintiles of Dots points at the first meet of the sequence, within equipment category.
*  - Estimator: 1 effect (the sanctioned meet) and 3 placebos, standard errors clustered by sequence.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
local F "$ROOT/output_stata/sanctioned_dcdh.csv"
capture erase "`F'"

capture program drop dq_build
program define dq_build
    args rawonly
    use Name Equipment Federation Date tested dd valid_total TotalKg Dots Best3SquatKg Best3BenchKg ///
        Best3DeadliftKg meet_id _row using "$ROOT/data/derived/opl_entries.dta", clear
    keep if Date >= td(01jan2005)
    if `rawonly' keep if Equipment == "Raw"
    else keep if inlist(Equipment, "Raw", "Wraps", "Single-ply", "Multi-ply")
    gen double total = TotalKg
    replace total = cond(Best3SquatKg > 0 & Best3BenchKg > 0 & Best3DeadliftKg > 0 & !missing(Best3SquatKg, ///
        Best3BenchKg, Best3DeadliftKg), Best3SquatKg + Best3BenchKg + Best3DeadliftKg, .) if dd
    keep if (valid_total & tested) | dd
    bysort Name: egen byte ever_dd = max(dd)
    gen str100 seq = Name + "|" + Equipment
    gsort seq meet_id -dd -total _row
    by seq meet_id: keep if _n == 1
    sort seq Date meet_id
    gen double _ddd = Date if dd
    by seq: egen double dd_date = min(_ddd)
    drop _ddd
    keep if missing(dd_date) | Date <= dd_date
    by seq: gen int k = _n - 1
    by seq: egen byte treated_seq = max(dd)
    gen byte D = dd & Date == dd_date
    * treated: valid reconstructed total, at least one earlier meet, plausible jump
    by seq: gen double jump = ln(total) - ln(total[_n - 1])
    gen byte _okdd = D & !missing(total) & k >= 1 & abs(jump) <= ln(1.5)
    gen byte _baddd = D & !missing(total) & k >= 1 & abs(jump) > ln(1.5) & !missing(jump)
    count if _baddd
    global dq_dropped = r(N)
    by seq: egen byte ok_dd = max(_okdd)
    * modal federation of the sequence
    bysort seq Federation: gen int _nfed = _N
    gsort seq -_nfed Date
    by seq: gen str60 fed_mode = Federation[1]
    drop _nfed
    sort seq Date meet_id
    levelsof fed_mode if ok_dd, local(ddfeds) clean
    gen byte _ddfed = 0
    foreach f of local ddfeds {
        quietly replace _ddfed = 1 if fed_mode == "`f'"
    }
    * comparison sequences: never sanctioned, modal federation among the sanctioned lifters', two or more meets
    bysort seq: gen int _nseq = _N
    bysort seq: gen byte _f = _n == 1
    set seed 2026
    gen double _u = runiform() if _f & !ever_dd & _ddfed & _nseq >= 2
    sort _u
    count if !missing(_u)
    local nk = int(0.30 * r(N))
    gen byte _kc = _n <= `nk' & !missing(_u)
    bysort seq: egen byte keep_ctrl = max(_kc)
    keep if ok_dd | keep_ctrl
    keep if k <= 30 & !missing(total)
    bysort seq: gen int _n2 = _N
    keep if _n2 >= 2
    gen double date_years = year(Date) + (doy(Date) - 1) / 365.25
    gen double log_total = ln(total)
    egen long gid = group(seq)
    egen long fe_id = group(fed_mode Equipment)
    * quintile of Dots at the first meet of the sequence, within equipment (ranks, ties broken by order)
    sort gid k
    by gid: gen double dots0 = Dots[1]
    by gid: gen byte _first = _n == 1
    gen int stratum = -1
    levelsof Equipment, local(eqs)
    foreach eq of local eqs {
        quietly {
            sort Equipment _first dots0 gid
            by Equipment _first: gen double _ord = _n if _first & Equipment == "`eq'" & !missing(dots0)
            count if _first & Equipment == "`eq'" & !missing(dots0)
            local nq = r(N)
            replace stratum = floor(5 * (_ord - 1) / `nq') if !missing(_ord)
            drop _ord
        }
    }
    bysort gid (stratum): replace stratum = stratum[_N]
    sort gid k
    egen long fe_s = group(fed_mode Equipment stratum)
    drop _*
end

tempname h
postfile `h' str20 analysis str40 item double value using "$ROOT/output_stata/_sm.dta", replace
foreach a in all_kg all_log raw_kg raw_log all_kg_s all_log_s raw_kg_s raw_log_s {
    local raw = substr("`a'", 1, 3) == "raw"
    local y = cond(strpos("`a'", "log"), "log_total", "total")
    local fe = cond(substr("`a'", -2, 2) == "_s", "fe_s", "fe_id")
    dq_build `raw'
    dcdh_run `y' gid k D, analysis(`a') file(`F') effects(1) placebo(3) switchers(in) controls(date_years) trends(`fe') ///
        sw(ok_dd)
    * sample description
    bysort gid: gen byte _f = _n == 1
    count if _f & ok_dd
    post `h' ("`a'") ("dd_sequences") (r(N))
    count if _f & !ok_dd
    post `h' ("`a'") ("control_sequences") (r(N))
    egen byte _ff = tag(fed_mode ok_dd)
    count if _ff == 1 & ok_dd == 1
    post `h' ("`a'") ("dd_federations") (r(N))
    bysort gid: egen int _kdd = min(cond(D, k, .))
    summarize total if ok_dd & k == _kdd - 1, meanonly
    post `h' ("`a'") ("dd_mean_total_last_pre") (r(mean))
    summarize total if D, meanonly
    post `h' ("`a'") ("dd_mean_total_at_dd") (r(mean))
    post `h' ("`a'") ("dd_dropped_implausible_jump") ($dq_dropped)
    count
    post `h' ("`a'") ("rows") (r(N))
    if "`a'" == "all_kg_s" {
        * change in total from meet -1 for sanctioned lifters observed at meets -3 to 0
        preserve
        keep if ok_dd
        gen int rel = k - _kdd
        keep if _kdd >= 3 & inrange(rel, -3, 0)
        bysort gid: egen double _t1 = max(cond(rel == -1, total, .))
        gen double chg = total - _t1
        gen double chg_pct = 100 * (ln(total) - ln(_t1))
        collapse (mean) chg chg_pct (sd) sd = chg sd_pct = chg_pct (count) n = chg, by(rel)
        export delimited using "$ROOT/output_stata/sanctioned_path.csv", replace
        restore
    }
}
postclose `h'
use "$ROOT/output_stata/_sm.dta", clear
erase "$ROOT/output_stata/_sm.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/sanctioned_meta.csv", replace
