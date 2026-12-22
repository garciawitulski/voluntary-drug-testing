* 17_figdata.do - descriptive series for Figure 1 (raw trajectories around the switch)
* Input : data/derived/panel_raw.dta
* Output: output_stata/fig_trajectories.csv
* Switchers: within-federation lifters whose first switch is from tested to untested competition and who are
*  observed at meet -1; for each meet e from -4 to +4, the mean total and the mean change in total from meet -1.
* Comparison: always-tested lifters of the within-federation sample at the same career stage and in the same
*  federation. For each switcher's federation f and career meet k* at meet -1, the comparison series takes always-
*  tested lifters of federation f observed at career meet k*, and follows their totals at career meets k* + e + 1;
*  cells are weighted by the number of switchers with that (f, k*). This is the raw comparison behind the
*  event-study estimates, without the calendar-time control.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"

use Name Date k untested TotalKg Federation switch_dir event_time using "$ROOT/data/derived/panel_raw.dta", clear
pld_main
bysort gid: egen byte _ever_u = max(untested)
tempfile w
save `w'

* ---- switchers
keep if switch_dir == "T->U"
bysort gid: egen double t_m1 = max(cond(event_time == -1, TotalKg, .))
bysort gid: egen int kstar = max(cond(event_time == -1, k, .))
keep if !missing(t_m1) & inrange(event_time, -4, 4)
gen double chg = TotalKg - t_m1
preserve
bysort gid: keep if _n == 1
contract fed_id kstar, freq(w)
tempfile weights
save `weights'
restore
collapse (mean) level = TotalKg change = chg (sd) sd_level = TotalKg sd_change = chg (count) n = chg, by(event_time)
gen str12 group = "switchers"
tempfile s
save `s'

* ---- comparison: always-tested lifters, pairs of career meets (k*, k* + e + 1)
use `w', clear
keep if switch_dir == "never" & _ever_u == 0
keep gid fed_id k TotalKg
rename (k TotalKg) (kstar t_base)
tempfile base
save `base'
use `w', clear
keep if switch_dir == "never" & _ever_u == 0
keep gid k TotalKg
rename (k TotalKg) (kk t_k)
joinby gid using `base'
gen int event_time = kk - kstar - 1
keep if inrange(event_time, -4, 4)
gen double chg = t_k - t_base
collapse (mean) level = t_k change = chg (count) n = chg, by(fed_id kstar event_time)
merge m:1 fed_id kstar using `weights', keep(match) nogenerate
* weighted means across (federation, k*) cells
gen double wl = w * level
gen double wc = w * change
collapse (sum) wl wc w n, by(event_time)
gen double level = wl / w
gen double change = wc / w
keep event_time level change n
gen str12 group = "comparison"
append using `s'
order group event_time level change sd_level sd_change n
sort group event_time
list, clean noobs
export delimited using "$ROOT/output_stata/fig_trajectories.csv", replace
