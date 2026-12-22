* 19c_destinations.do - destinations after the first untested meet
* Input : data/derived/panel_raw.dta
* Output: output_stata/revision_dest_bins.csv  destinations by quintile of the realized gain
*         output_stata/revision_dest_lpm.csv   linear probability models of each destination on the realized gain
* Samples: cut = switchers of the main estimation sample (pld_main, eligibility from the history up to
*  each meet), as in 13_sorting.do; main = switchers of the whole-history sample (pld_within).
* Realized gain at the first untested meet (g): as in 13_sorting.do, the change in total from meet -1 to meet 0 net of
*  the change predicted for comparison lifters, estimated on each sample's own comparison pairs.
* Destinations: the lifter's next Raw meet in any federation is tested, untested, or not observed before the end of the
*  release (open window). Common window: the next meet within 365 days of the first untested meet, among switchers whose
*  first untested meet is at least 365 days before the last meet date in the release.
* Models: each destination on g (per 10 kg) with sex, age at the first panel meet (<24, 24-39, 40+), total at meet -1
*  (per 100 kg) and federation and year fixed effects; heteroskedasticity-robust standard errors. The return to
*  testing among switchers observed again is also modelled, as in Table 8.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

capture program drop rg_gain
program define rg_gain
    * on a panel with gid k Date TotalKg untested Federation switch_dir event_time Age: realized gain res at meet 0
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
    gen byte consec = k_prev == k - 1 & !missing(dY)
    gen byte not_yet = switch_dir == "never" | (switch_dir == "T->U" & event_time < 0)
    quietly regress dY gap_y i.kbin i.fed i.year if consec & not_yet & untested == 0 & unt_prev == 0
    predict double dY_hat, xb
    gen byte _est = e(sample)
    foreach v in kbin fed year {
        bysort `v': egen byte _ok_`v' = max(_est)
    }
    replace dY_hat = . if !(_ok_kbin & _ok_fed & _ok_year)
    drop _est _ok_*
    sort gid k
    gen double res = dY - dY_hat if switch_dir == "T->U" & event_time == 0 & consec & unt_prev == 0
end

* ---- next meet after the first untested meet, in the full Raw panel
use Name k Date untested Federation switch_dir event_time using "$ROOT/data/derived/panel_raw.dta", clear
summarize Date, meanonly
local maxd = r(max)
display as text "last meet date in the panel: " %td `maxd'
keep Name k Date untested Federation
rename (k Date untested Federation) (k1 date1 unt1 fed1)
tempfile nxt
save `nxt'

* ---- the two samples
use Name Sex Age Date meet_id k untested TotalKg Federation switch_dir sw_k first_t event_time using "$ROOT/data/derived/panel_raw.dta", clear
tempfile full
save `full'

tempname hb hl
postfile `hb' str5 sample str5 window byte q double(g_mean n share_t share_u share_none n_again return_rate) ///
    using "$ROOT/output_stata/_db.dta", replace
postfile `hl' str5 sample str5 window str12 outcome double(coef se p n mean_y) using "$ROOT/output_stata/_dl.dta", replace

foreach s in main cut {
    use `full', clear
    if "`s'" == "main" pld_within
    * the cut sample is the main estimation sample, built by pld_main (switch variables redefined on the
    *  meets kept)
    if "`s'" == "cut" pld_main
    rg_gain
    keep if switch_dir == "T->U" & event_time == 0 & !missing(res)
    * next meet: the lifter's next Raw meet in the full panel, in any federation and whatever its regime
    gen int k1 = k + 1
    merge m:1 Name k1 using `nxt', keep(master match) nogenerate
    gen double g10 = res / 10
    gen double tot100 = (TotalKg - dY) / 100
    gen str5 age_bin = cond(missing(age0), "", cond(age0 <= 23.99, "<24", cond(age0 <= 39.99, "24-39", "40+")))
    egen int c_age = group(age_bin), missing
    egen int c_sex = group(Sex), missing
    * open window
    gen byte d_t_open = unt1 == 0
    gen byte d_u_open = unt1 == 1
    gen byte d_n_open = missing(unt1)
    gen byte elig_open = 1
    * common 12-month window
    gen byte elig_12m = Date <= `maxd' - 365
    gen byte w12 = !missing(date1) & date1 - Date <= 365
    gen byte d_t_12m = w12 & unt1 == 0
    gen byte d_u_12m = w12 & unt1 == 1
    gen byte d_n_12m = !w12
    count
    display as text "`s': switchers with a realized gain " r(N)
    count if elig_12m
    display as text "`s': of which with 12 months of follow-up " r(N)
    foreach w in open 12m {
        capture drop gq
        xtile gq = res if elig_`w', nq(5)
        forvalues q = 1/5 {
            quietly summarize res if gq == `q', meanonly
            local gm = r(mean)
            local nn = r(N)
            foreach d in t u n {
                quietly summarize d_`d'_`w' if gq == `q', meanonly
                local sh_`d' = r(mean)
            }
            quietly count if gq == `q' & (d_t_`w' | d_u_`w')
            local na = r(N)
            quietly summarize d_t_`w' if gq == `q' & (d_t_`w' | d_u_`w'), meanonly
            local rr = r(mean)
            post `hb' ("`s'") ("`w'") (`q') (`gm') (`nn') (`sh_t') (`sh_u') (`sh_n') (`na') (`rr')
        }
        foreach d in t u n {
            quietly reghdfe d_`d'_`w' g10 i.c_sex i.c_age tot100 if elig_`w', absorb(fed year) vce(robust)
            local b = _b[g10]
            local se = _se[g10]
            local p = 2 * ttail(e(df_r), abs(`b' / `se'))
            quietly summarize d_`d'_`w' if e(sample), meanonly
            post `hl' ("`s'") ("`w'") ("`d'") (`b') (`se') (`p') (e(N)) (r(mean))
        }
        gen byte _ret = d_t_`w' if (d_t_`w' | d_u_`w') & elig_`w'
        quietly reghdfe _ret g10 i.c_sex i.c_age tot100, absorb(fed year) vce(robust)
        local b = _b[g10]
        local se = _se[g10]
        local p = 2 * ttail(e(df_r), abs(`b' / `se'))
        quietly summarize _ret if e(sample), meanonly
        post `hl' ("`s'") ("`w'") ("return_cond") (`b') (`se') (`p') (e(N)) (r(mean))
        drop _ret
    }
    * where the switchers of the cut sample go next: same federation or another
    if "`s'" == "cut" {
        gen byte other_fed = !missing(fed1) & fed1 != Federation
        count if !missing(unt1)
        display as text "cut: switchers observed at the next meet " r(N)
        count if other_fed
        display as text "cut: next meet in another federation " r(N)
        count if other_fed & unt1 == 0
        display as text "cut: next meet tested and in another federation " r(N)
    }
}
postclose `hb'
postclose `hl'
use "$ROOT/output_stata/_db.dta", clear
export delimited using "$ROOT/output_stata/revision_dest_bins.csv", replace
list, noobs clean
use "$ROOT/output_stata/_dl.dta", clear
export delimited using "$ROOT/output_stata/revision_dest_lpm.csv", replace
list, noobs clean
erase "$ROOT/output_stata/_db.dta"
erase "$ROOT/output_stata/_dl.dta"
display as text "19c done"
