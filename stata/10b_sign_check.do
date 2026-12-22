* 10b_sign_check.do - sign of did_multiplegt_dyn placebos on simulated data
* Output: output_stata/sign_check.csv
* Design: 4,000 lifters, 6 meets, a third switch into treatment at meet 4 (event time 0). Switchers' outcome rises
*  by 2 per meet relative to comparison lifters before the switch and the treatment has no effect. If Placebo_l is
*  the change from meet -1 back to meet -1-l (the event-study coefficient at -1-l), Placebo_1 is close to -2 and
*  Placebo_2 close to -4.
version 15
clear all
set more off
set seed 20261205
set obs 4000
gen long g = _n
gen byte sw = runiform() < 1/3
expand 6
bysort g: gen int t = _n
gen byte d = sw & t >= 4
gen double y = 100 + 3 * t + 2 * sw * min(t, 3) + rnormal(0, 1)
did_multiplegt_dyn y g t d, effects(2) placebo(2) graph_off
matrix b = e(b)
local names : colnames b
clear
local k : word count `names'
set obs `k'
gen str20 coef = ""
gen double estimate = .
forvalues i = 1/`k' {
    replace coef = "`: word `i' of `names''" in `i'
    replace estimate = b[1, `i'] in `i'
}
list, clean noobs
export delimited using "$ROOT/output_stata/sign_check.csv", replace
display as text "10b done"
