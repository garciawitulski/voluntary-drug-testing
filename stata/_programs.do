* _programs.do - programs shared by the replication do-files
* Loaded at the top of every do-file. $ROOT is set in 00_master.do.

* Stata 15 limits the number of regressors through matsize; the event-study estimator residualizes on
* interactions of career meet and federation, which need more than the default
capture set matsize 11000
capture mkdir "$ROOT/output_stata"
capture mkdir "$ROOT/logs_stata"

* ---------------------------------------------------------------------------
* pld_lifter_meets: collapses entries (Name meet_id Date Federation Sex tested _row) to lifter x meet
*   status = "T" if all of the lifter's entries at the meet are tested, "U" if none, "M" if mixed
capture program drop pld_lifter_meets
program define pld_lifter_meets
    gen byte _sexne = Sex != ""
    gsort Name meet_id -_sexne _row
    by Name meet_id: egen int n_t = total(tested)
    by Name meet_id: gen int n = _N
    by Name meet_id: gen str2 _sex1 = Sex[1]
    by Name meet_id: keep if _n == 1
    drop Sex _sexne
    rename _sex1 Sex
    gen str1 status = cond(n_t == n, "T", cond(n_t == 0, "U", "M"))
end

* ---------------------------------------------------------------------------
* pld_per_lifter: on lifter x meet rows with status T or U, numbers each lifter's meets (k, from 0) and
*   adds the first switch of testing regime: sw_k, sw_date, sw_fed, pre_date, pre_fed, n_changes,
*   absorbing, same_fed, same_day, gap_days, first_t, n_meets, lifter sex (first non-missing by date)
capture program drop pld_per_lifter
program define pld_per_lifter
    keep if status != "M"
    sort Name Date meet_id
    gen byte is_t = status == "T"
    by Name: gen int k = _n - 1
    by Name: gen byte first_t = is_t[1]
    by Name: gen byte chg = is_t != is_t[_n - 1] & k > 0
    by Name: egen int n_changes = total(chg)
    by Name: gen int n_meets = _N
    gen int _swk = k if is_t != first_t
    by Name: egen int sw_k = min(_swk)
    gen double _swd = Date if k == sw_k
    by Name: egen double sw_date = min(_swd)
    gen str60 _swf = Federation if k == sw_k
    gen double _prd = Date if k == sw_k - 1
    by Name: egen double pre_date = min(_prd)
    gen str60 _prf = Federation if k == sw_k - 1
    gsort Name -_swf
    by Name: gen str60 sw_fed = _swf[1]
    gsort Name -_prf
    by Name: gen str60 pre_fed = _prf[1]
    gen byte _sexne = Sex != ""
    gsort Name -_sexne Date meet_id
    by Name: gen str2 lifter_sex = Sex[1]
    sort Name Date meet_id
    format sw_date pre_date %td
    gen int n_pre = sw_k
    gen int n_post = n_meets - sw_k
    gen byte absorbing = n_changes == 1
    gen byte same_fed = sw_fed == pre_fed if !missing(sw_k)
    gen byte same_day = sw_date == pre_date if !missing(sw_k)
    gen int gap_days = sw_date - pre_date if !missing(sw_k)
    drop _swk _swd _swf _prd _prf _sexne chg
end

* ---------------------------------------------------------------------------
* pld_within: restricts the Raw panel in memory to the within-federation sample: lifters whose whole Raw
*   history since 2010 is in one federation that runs both tested and untested Raw divisions (between 2% and
*   98% of its panel lifter-meets untested), with at least two meets. Adds gid, fed_id and date_years.
capture program drop pld_within
program define pld_within
    bysort Federation: egen double _shu = mean(untested)
    gen byte _mixed = _shu > 0.02 & _shu < 0.98
    bysort Name Federation: gen byte _nf = _n == 1
    bysort Name: egen int _nfed = total(_nf)
    keep if _nfed == 1 & _mixed
    bysort Name: gen int _nk = _N
    keep if _nk >= 2
    drop _shu _mixed _nf _nfed _nk
    pld_ids
end

* pld_main: main estimation sample. Eligibility uses only the history up to each meet: a lifter
*  enters if the federation of the lifter's first panel meet runs both regimes (2% to 98% of its panel lifter-meets
*  untested, computed on the whole Raw panel), and the lifter's panel ends at the first meet held in another
*  federation; lifters keep at least two meets. switch_dir, event_time, sw_k and n_changes are redefined on the meets
*  kept, so a regime change that coincides with or follows a change of federation does not count as a switch here.
capture program drop pld_main
program define pld_main
    preserve
    quietly use Federation untested using "$ROOT/data/derived/panel_raw.dta", clear
    quietly collapse (mean) _shu = untested, by(Federation)
    tempfile _fs
    quietly save `_fs'
    restore
    capture drop _shu
    quietly merge m:1 Federation using `_fs', keep(master match) nogenerate
    quietly gen byte _mixed = _shu > 0.02 & _shu < 0.98
    sort Name k
    quietly by Name: gen str60 _fed0 = Federation[1]
    quietly by Name: gen byte _mixed0 = _mixed[1]
    quietly gen int _mk = k if Federation != _fed0
    capture drop mig_k
    quietly by Name: egen int mig_k = min(_mk)
    quietly keep if _mixed0 & (missing(mig_k) | k < mig_k)
    capture drop later_mig
    quietly gen byte later_mig = !missing(mig_k)
    drop _shu _mixed _fed0 _mixed0 _mk
    pld_ids
    sort gid k
    quietly by gid: gen byte _r0 = untested[1]
    quietly gen int _ck = k if untested != _r0
    quietly by gid: egen int _swk = min(_ck)
    capture confirm variable switch_dir
    if _rc quietly gen str5 switch_dir = ""
    quietly replace switch_dir = cond(missing(_swk), "never", cond(_r0 == 0, "T->U", "U->T"))
    capture confirm variable event_time
    if _rc quietly gen int event_time = .
    quietly replace event_time = k - _swk
    capture confirm variable sw_k
    if !_rc quietly replace sw_k = _swk
    capture confirm variable n_changes
    if !_rc {
        quietly by gid: gen byte _chg = untested != untested[_n - 1] if _n > 1
        quietly by gid: egen int _nch = total(_chg)
        quietly replace n_changes = _nch
        drop _chg _nch
    }
    drop _r0 _ck _swk
end

* pld_ids: re-applies the two-meet rule and builds numeric identifiers after a subsample is taken
capture program drop pld_ids
program define pld_ids
    syntax [, fevar(varname)]
    capture drop _nk
    bysort Name: gen int _nk = _N
    keep if _nk >= 2
    drop _nk
    capture drop gid
    capture drop fed_id
    egen long gid = group(Name)
    if "`fevar'" == "" local fevar Federation
    egen long fed_id = group(`fevar')
    capture drop date_years
    gen double date_years = year(Date) + (doy(Date) - 1) / 365.25
end

* ---------------------------------------------------------------------------
* dcdh_run: runs did_multiplegt_dyn and appends every effect, placebo and the average total effect to a
*   results file with one row per estimate.
*   Columns: analysis, block (Effect_#, Placebo_#, Av_tot_eff), estimate, se, lb, ub, n, switchers,
*            p_joint_effects, p_joint_placebo, rows, lifters, seconds
capture program drop dcdh_run
program define dcdh_run
    syntax varlist(min=4 max=4), ANalysis(string) File(string) EFFects(integer) PLacebo(integer) ///
        [SWitchers(string) CONTrols(varlist) TRends(varlist) NORMalized TRENDS_lin SAVEV(string) SW(varname) PRE(varname) CLuster(varname)]
    tokenize `varlist'
    local y `1'
    local g `2'
    local t `3'
    local d `4'
    local opts effects(`effects') placebo(`placebo') graph_off
    if "`switchers'" != "" local opts `opts' switchers(`switchers')
    if "`controls'" != "" local opts `opts' controls(`controls')
    if "`trends'" != "" local opts `opts' trends_nonparam(`trends')
    if "`normalized'" != "" local opts `opts' normalized
    if "`trends_lin'" != "" local opts `opts' trends_lin
    if "`cluster'" != "" local opts `opts' cluster(`cluster')
    quietly count if !missing(`y')
    local rows = r(N)
    tempvar first
    quietly bysort `g': gen byte `first' = _n == 1 if !missing(`y')
    quietly count if `first' == 1
    local lifters = r(N)
    local nsw = -1
    local pmean = -1
    if "`sw'" != "" {
        tempvar fs
        quietly bysort `g' `sw': gen byte `fs' = _n == 1 & `sw' == 1 & !missing(`y')
        quietly count if `fs' == 1
        local nsw = r(N)
    }
    if "`pre'" != "" {
        quietly summarize `y' if `pre' == 1, meanonly
        local pmean = r(mean)
        if missing(`pmean') local pmean = -1
    }
    timer clear 9
    timer on 9
    did_multiplegt_dyn `y' `g' `t' `d', `opts'
    timer off 9
    quietly timer list 9
    local secs = r(t9)
    dcdh_store, analysis(`analysis') file(`file') rows(`rows') lifters(`lifters') seconds(`secs') ///
        effects(`effects') placebo(`placebo') nsw(`nsw') pmean(`pmean')
    if "`savev'" != "" dcdh_savev, file(`savev')
end

* dcdh_store: reads the results that did_multiplegt_dyn leaves in e() and appends them to the results file
capture program drop dcdh_store
program define dcdh_store
    syntax, ANalysis(string) File(string) rows(real) lifters(real) seconds(real) EFFects(integer) PLacebo(integer) ///
        [nsw(real -1) pmean(real -1)]
    local pje = .
    local pjp = .
    capture local pje = e(p_jointeffects)
    capture local pjp = e(p_jointplacebo)
    preserve
    quietly {
        clear
        local nb = `effects' + `placebo' + 1
        set obs `nb'
        gen str80 analysis = "`analysis'"
        gen str20 block = ""
        foreach v in estimate se lb ub n switchers {
            gen double `v' = .
        }
        local i = 0
        forvalues j = 1/`effects' {
            local ++i
            replace block = "Effect_`j'" in `i'
            dcdh_fill `i' Effect_`j'
        }
        local ++i
        replace block = "Av_tot_eff" in `i'
        dcdh_fill `i' Av_tot_eff
        forvalues j = 1/`placebo' {
            local ++i
            replace block = "Placebo_`j'" in `i'
            dcdh_fill `i' Placebo_`j'
        }
        gen double p_joint_effects = `pje'
        gen double p_joint_placebo = `pjp'
        gen double rows = `rows'
        gen double lifters = `lifters'
        gen double seconds = `seconds'
        gen double switchers_sample = cond(`nsw' == -1, ., `nsw')
        gen double pre_mean = cond(`pmean' == -1, ., `pmean')
        capture confirm file "`file'"
        if !_rc {
            tempfile new
            save `new'
            import delimited using "`file'", clear varnames(1) stringcols(1 2) case(preserve) asdouble
            drop if analysis == "`analysis'"
            append using `new'
        }
        export delimited using "`file'", replace
    }
    restore
end

* dcdh_fill: fills row i with an estimate from the scalars that did_multiplegt_dyn leaves in e()
capture program drop dcdh_fill
program define dcdh_fill
    args i name
    if substr("`name'", 1, 7) == "Effect_" {
        local j = substr("`name'", 8, .)
        local est = e(Effect_`j')
        local se = e(se_effect_`j')
        local n = e(N_effect_`j')
        local sw = e(N_switchers_effect_`j')
    }
    else if substr("`name'", 1, 8) == "Placebo_" {
        local j = substr("`name'", 9, .)
        local est = e(Placebo_`j')
        local se = e(se_placebo_`j')
        local n = e(N_placebo_`j')
        local sw = e(N_switchers_placebo_`j')
    }
    else {
        local est = e(Av_tot_effect)
        local se = e(se_avg_total_effect)
        local n = e(N_avg_total_effect)
        local sw = e(N_switchers_effect_average)
    }
    foreach v in est se n sw {
        if "``v''" == "" local `v' = .
    }
    quietly replace estimate = `est' in `i'
    quietly replace se = `se' in `i'
    quietly replace lb = `est' - invnormal(0.975) * `se' in `i'
    quietly replace ub = `est' + invnormal(0.975) * `se' in `i'
    quietly replace n = `n' in `i'
    quietly replace switchers = `sw' in `i'
end

* dcdh_savev: writes e(b) and e(V) of the last did_multiplegt_dyn run to a csv (one row per coefficient)
capture program drop dcdh_savev
program define dcdh_savev
    syntax, File(string)
    tempname b V
    matrix `b' = e(b)
    matrix `V' = e(V)
    local names : colnames `b'
    local k : word count `names'
    preserve
    quietly {
        clear
        set obs `k'
        gen str20 coef = ""
        gen double b = .
        forvalues i = 1/`k' {
            local nm : word `i' of `names'
            replace coef = "`nm'" in `i'
            replace b = `b'[1, `i'] in `i'
            gen double v_`nm' = .
        }
        forvalues i = 1/`k' {
            forvalues j = 1/`k' {
                local nm : word `j' of `names'
                replace v_`nm' = `V'[`i', `j'] in `i'
            }
        }
        export delimited using "`file'", replace
    }
    restore
end

* ---------------------------------------------------------------------------
* append_rows: appends the dataset in memory to a csv, replacing earlier rows with the same key value
capture program drop append_rows
program define append_rows
    syntax, File(string) KEYvar(varname) KEYvalue(string)
    quietly {
        capture confirm file "`file'"
        if !_rc {
            tempfile new
            save `new'
            import delimited using "`file'", clear varnames(1) case(preserve) stringcols(_all)
            drop if `keyvar' == "`keyvalue'"
            tempfile old
            save `old'
            use `new', clear
            tostring _all, replace force usedisplayformat
            append using `old'
        }
        export delimited using "`file'", replace
    }
end

* pld_keep_paths: run after a subsample drops lifter-meets (meets without openers, without nine recorded attempts or
*  without body mass). The estimator defines each lifter's regime path on the lifter-meets it receives, so a dropped
*  meet can change that path. The program keeps the paths of the main sample: it drops lifters whose first meet in the
*  main sample was untested but whose first meet left in the subsample is tested (they would enter as first switches
*  from tested to untested competition), and it keeps switchers from tested to untested competition only if their
*  first untested meet (event_time 0) and at least one earlier tested meet remain in the subsample.
capture program drop pld_keep_paths
program define pld_keep_paths
    tempvar first_unt has0 haspre
    sort Name k
    quietly by Name: gen byte `first_unt' = untested[1]
    quietly drop if switch_dir == "U->T" & `first_unt' == 0
    quietly by Name: egen byte `has0' = max(event_time == 0)
    quietly by Name: egen byte `haspre' = max(event_time < 0)
    quietly drop if switch_dir == "T->U" & !(`has0' & `haspre')
end
