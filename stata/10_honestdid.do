* 10_honestdid.do - sensitivity of the event study to violations of parallel trends (Rambachan and Roth 2023)
* Input : output_stata/es_main_vcov.csv  (06_event_study.do: main sample, all switchers)
*         output_stata/es_f2_vcov.csv    (15_referee.do: main sample, switchers with two or more earlier tested meets)
* Output: output_stata/honestdid_results.csv    robust intervals by sample, pre-periods, restriction, parameter and M
*         output_stata/honestdid_breakdown.csv  largest Mbar with the robust interval above zero
* Coefficients, in event-time order: placebos at meets -4, -3 and -2 (did_multiplegt_dyn Placebo_3, Placebo_2,
*  Placebo_1) and effects at meets 0 to +3 (Effect_1 to Effect_4), all relative to meet -1, the reference. A placebo
*  estimates the change from meet -1 back to meet -1-l among switchers net of comparison lifters, which is the
*  event-study coefficient at -1-l; 10b_sign_check.do confirms this sign on simulated data. The covariance is the
*  estimator's analytical joint covariance of placebos and effects (e(V)).
* Samples: "main" uses all switchers, whose placebos rest on the 19% with two or more earlier tested
*  meets; "f2" uses only those switchers, so that placebos and effects come from comparable switchers. Pre-periods:
*  the three placebos, and the placebo at meet -2 alone. Both are reported; neither is chosen by its interval.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
matrix lv_meet0 = (1 \ 0 \ 0 \ 0)
matrix lv_meet1 = (0 \ 1 \ 0 \ 0)
matrix lv_avg01 = (0.5 \ 0.5 \ 0 \ 0)
local order Placebo_3 Placebo_2 Placebo_1 Effect_1 Effect_2 Effect_3 Effect_4

capture program drop hd_lb
program define hd_lb, rclass
    args v tg m
    quietly honestdid, b(b`v') vcov(V`v') numpre(`v') mvec(`m') delta(rm) l_vec(lv_`tg') gridPoints(500)
    mata: st_matrix("CI", HonestEventStudy.CI)
    return scalar lb = CI[2, 2]
end

tempname h g
postfile `h' str10 sample str30 pre_periods str10 target str10 restriction double(M lb ub) using "$ROOT/output_stata/_hd.dta", replace
postfile `g' str10 sample str30 pre_periods str10 target double breakdown_Mbar using "$ROOT/output_stata/_bd.dta", replace
foreach src in main f2 {
    import delimited using "$ROOT/output_stata/es_`src'_vcov.csv", clear varnames(1) case(preserve)
    matrix b3 = J(1, 7, .)
    matrix V3 = J(7, 7, .)
    local i = 0
    foreach r of local order {
        local ++i
        quietly summarize b if coef == "`r'", meanonly
        matrix b3[1, `i'] = r(mean)
        local j = 0
        foreach c of local order {
            local ++j
            quietly summarize v_`c' if coef == "`r'", meanonly
            matrix V3[`i', `j'] = r(mean)
        }
    }
    matrix colnames b3 = `order'
    matrix rownames V3 = `order'
    matrix colnames V3 = `order'
    matrix list b3
    matrix b1 = b3[1, 3..7]
    matrix V1 = V3[3..7, 3..7]
    foreach v in 3 1 {
        local lab = cond(`v' == 3, "three placebos", "placebo at meet -2 only")
        foreach tg in meet0 meet1 avg01 {
            honestdid, b(b`v') vcov(V`v') numpre(`v') mvec(0 0.25 0.5 0.75 1 1.5 2) delta(rm) l_vec(lv_`tg') gridPoints(500)
            mata: st_matrix("CI", HonestEventStudy.CI)
            local nr = rowsof(CI)
            forvalues r = 1/`nr' {
                local rest = cond(`r' == 1, "Original", "RM")
                post `h' ("`src'") ("`lab'") ("`tg'") ("`rest'") (CI[`r', 1]) (CI[`r', 2]) (CI[`r', 3])
            }
            if `v' >= 2 {
                honestdid, b(b`v') vcov(V`v') numpre(`v') mvec(0 0.5 1 2 3) delta(sd) l_vec(lv_`tg')
                mata: st_matrix("CI", HonestEventStudy.CI)
                local nr = rowsof(CI)
                forvalues r = 2/`nr' {
                    post `h' ("`src'") ("`lab'") ("`tg'") ("SD") (CI[`r', 1]) (CI[`r', 2]) (CI[`r', 3])
                }
            }
            * breakdown value of Mbar by bisection on [0, 3], tolerance 0.02
            hd_lb `v' `tg' 0
            if r(lb) <= 0 {
                post `g' ("`src'") ("`lab'") ("`tg'") (.)
                continue
            }
            hd_lb `v' `tg' 3
            if r(lb) > 0 {
                post `g' ("`src'") ("`lab'") ("`tg'") (3)
                continue
            }
            local lo = 0
            local up = 3
            while `up' - `lo' > 0.02 {
                local mid = (`lo' + `up') / 2
                hd_lb `v' `tg' `mid'
                if r(lb) > 0 local lo = `mid'
                else local up = `mid'
            }
            post `g' ("`src'") ("`lab'") ("`tg'") (round(`lo', 0.001))
        }
    }
}
postclose `h'
postclose `g'
use "$ROOT/output_stata/_hd.dta", clear
erase "$ROOT/output_stata/_hd.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/honestdid_results.csv", replace
use "$ROOT/output_stata/_bd.dta", clear
erase "$ROOT/output_stata/_bd.dta"
list, clean noobs
export delimited using "$ROOT/output_stata/honestdid_breakdown.csv", replace
display as text "10 done"
