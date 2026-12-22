* 16_tables.do - writes every table of the paper and its supplement from the files in output_stata/
* Output: paper/tables/<name>.tex (LaTeX) and paper/tables/<name>.md (Markdown for the Word version)
* No table is edited by hand: both versions come from the same cells.
version 15
clear all
set more off
do "$ROOT/stata/_programs.do"
do "$ROOT/stata/_tables_programs.do"
local O "$ROOT/output_stata"
local ES "`O'/event_study_dcdh.csv"
local EX "`O'/extensions_dcdh.csv"

* ============================================================ Table 1. Descriptives
import delimited using "`O'/descriptives.csv", clear varnames(1) case(preserve)
tempfile desc
save `desc'
csvval "`O'/panel_counts.csv" item share_age_class_missing value
fnum `=100 * r(v)' 1
local agemiss "`r(s)'"
tb_init 9
foreach smp in "Full Raw panel" "Main estimation sample" {
    local title = cond("`smp'" == "Full Raw panel", "Panel A. Full Raw panel, 2010–2026", "Panel B. Main estimation sample")
    tb_mark panel "`title'"
    foreach g in "Tested to untested (before switch)" "Untested to tested (before switch)" "Always tested" "Always untested" {
        preserve
        use `desc', clear
        keep if sample == "`smp'" & group == "`g'"
        local v1 = lifters[1]
        local v2 = lifter_meets[1]
        local v3 = 100 * share_female[1]
        local v4 = age[1]
        local v5 = bodyweight_kg[1]
        local v6 = total_kg[1]
        local v7 = dots[1]
        local v8 = meets_per_lifter_in_panel[1]
        local v9 = 100 * share_nine_attempts[1]
        restore
        fint `v1'
        local a1 "`r(s)'"
        fint `v2'
        local a2 "`r(s)'"
        forvalues j = 3/9 {
            local dd = cond(`j' == 8, 2, 1)
            fnum `v`j'' `dd'
            local a`j' "`r(s)'"
        }
        local lab = cond("`g'" == "Tested to untested (before switch)", "Tested -> untested, before switch", ///
            cond("`g'" == "Untested to tested (before switch)", "Untested -> tested, before switch", "`g'"))
        tb_row "`lab'" "`a1'" "`a2'" "`a3'" "`a4'" "`a5'" "`a6'" "`a7'" "`a8'" "`a9'"
    }
}
tb_write t1_descriptives, caption("Table 1. Characteristics of lifters by testing history") align(lrrrrrrrrr) ///
    size(footnotesize) first(2.6cm) ///
    h1("|Lifters|Lifter-~n~meets|Female~n~(%)|Age|Body~n~mass (kg)|Total~n~(kg)|Dots|Meets per~n~lifter|Nine~n~attempts~n~(%)") ///
    notes("Means over lifter-meets. Switchers contribute only the meets before their first switch; never-switchers contribute all their meets. A lifter-meet is the lifter's Raw entry with the highest total at a meet; meets in which the lifter entered both tested and untested Raw divisions are excluded. Panel A describes every lifter of the Raw panel, including lifters observed once. Panel B describes the main estimation sample: a lifter enters if the federation of the lifter's first panel meet runs both tested and untested Raw divisions (between 2% and 98% of its panel lifter-meets untested), the lifter's panel ends at the first meet held in another federation, and the lifter keeps at least two meets; switching groups are defined on the meets kept. The four groups of Panel B add up to the lifters of the main sample, whereas its lifter-meets count only the switchers' meets before the switch. Age is averaged over entries that record it; the OpenPowerlifting age class is missing for `agemiss'% of panel lifter-meets. Meets per lifter counts the lifter's meets in the Raw panel (Panel A) or in the main sample (Panel B). Nine attempts is the share of entries with all nine attempts recorded.")

* ============================================================ Table 2. Ladder
import delimited using "`O'/ladder.csv", clear varnames(1) case(preserve)
forvalues c = 1/4 {
    coefcell `=coef[`c']' `=se[`c']' 2 `=pvalue[`c']'
    local c`c' "`r(c)'"
    local s`c' "`r(s)'"
    fint `=n[`c']'
    local n`c' "`r(s)'"
    fint `=clusters[`c']'
    local g`c' "`r(s)'"
    fnum `=mean_y[`c']' 1
    local m`c' "`r(s)'"
}
fint `=lifters_T_and_U[1]'
local both "`r(s)'"
tempfile ladder
save `ladder'
tb_init 4
tb_row "Untested meet" "`c1'" "`c2'" "`c3'" "`c4'"
tb_row "" "`s1'" "`s2'" "`s3'" "`s4'"
tb_mark rule
tb_row "Lifter FE" "No" "No" "Yes" "Yes"
tb_row "Year FE" "No" "No" "No" "Yes"
tb_mark rule
tb_row "Observations (lifter-meets)" "`n1'" "`n2'" "`n3'" "`n4'"
tb_row "Lifters (clusters)" "`g1'" "`g2'" "`g3'" "`g4'"
tb_row "Lifters with tested and untested meets" "`both'" "`both'" "`both'" "`both'"
tb_row "Mean of total (kg)" "`m1'" "`m2'" "`m3'" "`m4'"
tb_write t2_ladder, caption("Table 2. Untested competition and competition totals, static specifications") ///
    h1("|(1)|(2)|(3)|(4)") h2("|Unadjusted|@@3@@Adjusted for controls||") ///
    notes("Dependent variable is the competition total in kilograms. Unit of observation is the lifter-meet, Raw entries from 2010 to November 2026. Untested meet equals one when all of the lifter's Raw entries at the meet were in divisions not counted as drug-tested. Column (1) reports the unadjusted difference between regimes. Columns (2) to (4) control for age-class, experience and gap indicators, and column (2) also controls for sex, which the lifter fixed effects absorb in columns (3) and (4). Age-class indicators use the OpenPowerlifting age class; experience indicators count prior full-power meets in any equipment category (0, 1, 2, 3–4, 5–9, 10 or more); gap indicators count days since the previous meet (first meet, under 90, 90–179, 180–364, 365 or more). Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ============================================================ Table 3. Event study (main sample)
local RF "`O'/referee_checks_dcdh.csv"
csvval "`O'/event_study_meta.csv" item sun_abraham_lifters value
fint `r(v)'
local sl "`r(s)'"
csvval "`O'/event_study_meta.csv" item sun_abraham_rows value
fint `r(v)'
local sr "`r(s)'"
csvval "`O'/event_study_meta.csv" item all_lifters value
fint `r(v)'
local al "`r(s)'"
csvval "`O'/event_study_meta.csv" item all_rows value
fint `r(v)'
local ar "`r(s)'"
csvval "`O'/event_study_meta.csv" item main_switchers_TU value
fint `r(v)'
local msw "`r(s)'"
dcdh_cells "`ES'" "main|T->U|raw"
es_store 1
dcdh_cells "`RF'" "split_F2plus"
es_store 3
dcdh_cells "`ES'" "within_fed|T->U|raw"
es_store 4
dcdh_cells "`ES'" "all_switches|T->U|raw"
es_store 5
foreach k in 1 3 4 {
    fint ${LIF`k'}
    local l`k' "`r(s)'"
    fint ${ROWS`k'}
    local r`k' "`r(s)'"
}
import delimited using "`O'/event_study_sa.csv", clear varnames(1) case(preserve)
local i = 0
foreach per in 0 1 2 3 -2 -3 -4 {
    summarize estimate if period == `per', meanonly
    local e = r(mean)
    summarize se if period == `per', meanonly
    local sd = r(mean)
    coefcell `e' `sd' 2
    global C2_`=`i'+1' "`r(c)'"
    global C2_`=`i'+2' "`r(s)'"
    local i = `i' + 2
}
forvalues j = 15/18 {
    global C2_`j' ""
}
global C2_19 "`msw'"
tb_init 5
es_body_short 5
tb_mark rule
tb_row "Lifters" "`l1'" "`sl'" "`l3'" "`l4'" "`al'"
tb_row "Lifter-meets" "`r1'" "`sr'" "`r3'" "`r4'" "`ar'"
tb_write t3_event_study, caption("Table 3. Event-study estimates of the first switch from tested to untested competition") ///
    size(footnotesize) first(4.6cm) ///
    h1("|(1)|(2)|(3)|(4)|(5)") h2("Sample|Main|Main|Main, 2+ earlier~n~tested meets|Whole-history~n~rule|All~n~switches") ///
    h3("Estimator|dCDH|Sun–Abraham|dCDH|dCDH|dCDH") ///
    notes("Dependent variable is the competition total in kilograms. Event time is the career Raw meet number relative to the first untested meet (meet 0), and meet −1, the last tested meet, is the reference. Meet +1 is the next meet observed after meet 0, whatever its regime, so its estimate describes the trajectory that follows a first untested meet and not the effect of a second untested meet. dCDH is the estimator of de Chaisemartin and D'Haultfœuille for non-absorbing treatments, which compares switchers with lifters at the same career meet who have not yet switched, keeps later returns in the treatment path, includes calendar time as a control and, in columns (1), (3) and (4), compares lifters within the same federation. The main sample builds eligibility from the history up to each meet: a lifter enters if the federation of the lifter's first panel meet runs both tested and untested Raw divisions, and the lifter's panel ends at the first meet held in another federation. Column (2) is the Sun and Abraham estimator with the switch coded as absorbing, always-tested lifters as controls and no calendar-time control; its placebo rows are its coefficients at meets −2 to −4, and its switcher count is that of the main sample. Column (3) keeps the switchers with two or more tested meets before the switch, the only switchers who identify the placebos, together with all comparison lifters. Column (4) keeps lifters whose whole Raw history since 2010 is in one such federation, a rule that conditions on later careers. Column (5) uses all first switches, within and across federations, without restricting comparisons to the same federation, a fixed 10% random sample of never-switchers and career meets 1–21. Estimates at meets +2 and +3 are in Appendix Table A14. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ============================================================ Table A20. Robustness of the static estimate
import delimited using "`O'/robustness.csv", clear varnames(1) case(preserve)
tempfile rob
save `rob'
local N = _N
forvalues i = 1/`N' {
    use `rob', clear
    local ck = check[`i']
    local dd = cond(substr("`ck'", 1, 3) == "(e)", 4, 2)
    coefcell `=coef[`i']' `=se[`i']' `dd' `=pvalue[`i']'
    local cc "`r(c)'"
    local ss "`r(s)'"
    fint `=n[`i']'
    local nn "`r(s)'"
    fint `=lifters[`i']'
    local ll "`r(s)'"
    fint `=lifters_T_and_U[`i']'
    local bb "`r(s)'"
    local lab "`ck'"
    if "`ck'" == "Main (column 4)" local lab "Main specification (Table 2, column 4)"
    if substr("`ck'", 1, 3) == "(a)" local lab "(a) Adding meet-federation fixed effects"
    if substr("`ck'", 1, 3) == "(b)" local lab "(b) Lifters with a single-federation history"
    if substr("`ck'", 1, 3) == "(c)" local lab "(c) Adding lifter-specific linear trends"
    if substr("`ck'", 1, 3) == "(d)" local lab "(d) Excluding lifters who return to their initial regime"
    if substr("`ck'", 1, 3) == "(e)" local lab "(e) Log of total as outcome"
    if substr("`ck'", 1, 3) == "(f)" local lab "(f) Names with consistent sex and birth year"
    if substr("`ck'", 1, 3) == "(g)" local lab "(g) Meets from 2015 onward"
    if substr("`ck'", 1, 3) == "(h)" local lab "(h) Age class filled with birth-year class"
    local row`i' `""`lab'" "`cc'" "`nn'" "`ll'" "`bb'""'
    local se`i' `""" "`ss'" "" "" """'
}
tb_init 4
forvalues i = 1/`N' {
    tb_row `row`i''
    tb_row `se`i''
    if `i' == 1 tb_mark rule
}
tb_write s20_static_robustness, caption("Table A20. Robustness of the static estimate") align(lcrrr) first(6.4cm) ///
    h1("|Untested~n~meet|Lifter-~n~meets|Lifters|Lifters with~n~T and U meets") ///
    notes("Each row changes one element of the main static specification (lifter and year fixed effects, age-class, experience and gap indicators). Row (b) keeps lifters whose Raw history since 2010 is in one federation; it estimates the same specification on a different population, so its difference from the main row does not identify a component due to federations. Row (c) replaces the lifter fixed effects with lifter-specific intercepts and linear trends in calendar time. Row (d) drops lifters who switch and later compete again in their initial regime; it conditions on the path after the switch, so it describes lifters who do not return and has no causal reading. Row (e) is in log points. Row (f) drops names with more than one recorded sex or with an implied birth year (year minus age) that varies by more than two years. Row (h) fills missing age classes with the OpenPowerlifting birth-year class. Standard errors clustered by lifter in parentheses. $STAR_NOTE")


* ============================================================ Table 7. Attempts
local outs opener_total opener_squat opener_bench opener_deadlift success_gap
local k = 0
foreach o of local outs {
    local ++k
    dcdh_cells "`O'/attempts_dcdh.csv" "`o'"
    es_store `k'
    fint ${NSW`k'}
    global C`k'_20 "`r(s)'"
    fint ${LIF`k'}
    global C`k'_21 "`r(s)'"
    fnum ${PRE`k'} 1
    global C`k'_22 "`r(s)'"
}
tb_init 5
es_body 5
foreach i in 20 21 22 {
    local lab = cond(`i' == 20, "Switchers in the sample", cond(`i' == 21, "Lifters", "Pre-switch mean of the outcome"))
    tb_row "`lab'" "${C1_`i'}" "${C2_`i'}" "${C3_`i'}" "${C4_`i'}" "${C5_`i'}"
}
tb_write t7_attempts, caption("Table 7. Opening attempts and in-meet gains after a first switch to untested competition") ///
    size(footnotesize) first(4.4cm) h1("|(1)|(2)|(3)|(4)|(5)") ///
    h2("|Opening~n~attempts, sum|Squat~n~opener|Bench~n~opener|Deadlift~n~opener|Total minus~n~openers") ///
    notes("Dependent variables in kilograms. Opening attempts are the weights declared for the first attempt in each lift, which lifters choose before the meet; column (1) sums them and columns (2) to (4) report each lift. Column (5) is the total minus the sum of opening attempts, the weight a lifter adds during the meet. Each column re-estimates Table 3, column (1), on the same lifter-meets, those with all three opening attempts recorded, so columns (1) and (5) add up to the effect on the total in that subsample. Each lifter keeps the regime path of all of the lifter's meets in the main sample, so switchers enter if their first untested meet and an earlier tested meet have the opening attempts recorded, and lifters whose first meet in the main sample was untested are left out when their remaining meets start tested. Switchers at meet 0 are the switchers also observed at meet −1. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ============================================================ Table 4. Heterogeneity (main text)
local an het_sex_M het_sex_F het_age_<24 het_age_24-39 het_age_40+ het_dots_low het_dots_mid het_dots_high
local k = 0
foreach a of local an {
    local ++k
    dcdh_cells "`EX'" "`a'"
    es_store `k'
    fint ${NSW`k'}
    global C`k'_20 "`r(s)'"
    fint ${LIF`k'}
    global C`k'_21 "`r(s)'"
    fnum ${PRE`k'} 1
    global C`k'_22 "`r(s)'"
}
tb_init 8
es_body_short 8
foreach i in 20 21 22 {
    local lab = cond(`i' == 20, "Switchers in the sample", cond(`i' == 21, "Lifters", "Pre-switch mean of the total (kg)"))
    tb_row "`lab'" "${C1_`i'}" "${C2_`i'}" "${C3_`i'}" "${C4_`i'}" "${C5_`i'}" "${C6_`i'}" "${C7_`i'}" "${C8_`i'}"
}
tb_write t4_heterogeneity, caption("Table 4. Heterogeneity of the effect of a first switch to untested competition") ///
    size(scriptsize) first(3.8cm) h1("|(1)|(2)|(3)|(4)|(5)|(6)|(7)|(8)") ///
    h2("|@@2@@Sex||@@3@@Age at entry|||@@3@@Dots tercile at entry||") h3("|Men|Women|<24|24–39|40+|Low|Middle|High") ///
    notes("Dependent variable is the competition total in kilograms. Each column re-estimates Table 3, column (1), in a subgroup defined by a trait fixed for each lifter and measured before any switch: sex, age at the lifter's first meet in the panel, and tercile of Dots points at that meet within sex. Lifters whose age is not recorded at their first panel meet are left out of columns (3) to (5). Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ============================================================ Table 8. Sorting on realized gains (main text)
import delimited using "`O'/sorting_return.csv", clear varnames(1) case(preserve) stringcols(1 2)
tempfile so
save `so'
local k = 0
foreach sp in bivariate controls main attrition {
    local ++k
    use `so', clear
    keep if spec == "`sp'"
    coefcell `=100 * coef[1]' `=100 * se[1]' 2 `=p[1]'
    local c`k' "`r(c)'"
    local s`k' "`r(s)'"
    fint `=n[1]'
    local n`k' "`r(s)'"
    fnum `=100 * mean_y[1]' 1
    local m`k' "`r(s)'"
}
csvval "`O'/sorting_meta.csv" item comparison_pairs value
fint `r(v)'
local pairs "`r(s)'"
csvval "`O'/sorting_meta.csv" item mean_g value
fnum `r(v)' 2
local mg "`r(s)'"
csvval "`O'/sorting_meta.csv" item sd_g value
fnum `r(v)' 1
local sdg "`r(s)'"
tb_init 4
tb_row "Realized gain at meet 0 (pp per 10 kg)" "`c1'" "`c2'" "`c3'" "`c4'"
tb_row "" "`s1'" "`s2'" "`s3'" "`s4'"
tb_mark rule
tb_row "Federation FE" "No" "No" "Yes" "Yes"
tb_row "Year FE" "No" "No" "Yes" "Yes"
tb_mark rule
tb_row "Observations (switchers)" "`n1'" "`n2'" "`n3'" "`n4'"
tb_row "Mean of dependent variable (%)" "`m1'" "`m2'" "`m3'" "`m4'"
tb_write t8_sorting, caption("Table 8. Realized gains and the decision to return to tested competition") ///
    size(footnotesize) first(5.4cm) h1("|(1)|(2)|(3)|(4)") ///
    h2("|@@3@@Returns to tested~n~competition at meet +1|||Observed~n~at meet +1") ///
    notes("Linear probability models, one observation per switcher of the main sample from tested to untested competition; coefficients in percentage points per 10 kg of realized gain. The next meet is the switcher's next Raw meet in any federation. In columns (1) to (3) the dependent variable equals one when that meet is tested, among switchers observed again; in column (4) it equals one when the switcher is observed again. The realized gain is the change in the switcher's total from the last tested meet (−1) to the first untested meet (0) minus the change predicted for a lifter in the same federation who stays tested, from a regression of the change in total between consecutive tested meets of lifters who have not switched on career-meet, federation and year indicators and the years between meets (`pairs' pairs of meets). The realized gain has mean `mg' kg and standard deviation `sdg' kg. Column (1) has no controls. Columns (2) to (4) control for sex, entry age in three groups (<24, 24–39, 40+) and the total at meet −1, and columns (2) and (3) also for the years from meet 0 to meet +1, which is defined only for switchers observed again. Robust standard errors in parentheses. $STAR_NOTE")

* ============================================================ Table 9 and S10. Sanctioned lifters
capture program drop sanction_table
program define sanction_table
    syntax name(name=tname), CAPtion(string) AN(string) STRAT(string) NOTes(string)
    local O "$ROOT/output_stata"
    local k = 0
    foreach a of local an {
        local ++k
        local dd = cond(strpos("`a'", "log"), 4, 2)
        dcdh_cells "`O'/sanctioned_dcdh.csv" "`a'" 0 `dd'
        global S`k'_1 "`r(c1)'"
        global S`k'_2 "`r(c2)'"
        global S`k'_3 "`r(c9)'"
        global S`k'_4 "`r(c10)'"
        global S`k'_6 "`r(c19)'"
        preserve
        quietly import delimited using "`O'/sanctioned_dcdh.csv", clear varnames(1) stringcols(1 2) case(preserve)
        quietly summarize switchers if analysis == "`a'" & block == "Placebo_1", meanonly
        fint `r(mean)'
        global S`k'_5 "`r(s)'"
        quietly import delimited using "`O'/sanctioned_meta.csv", clear varnames(1) stringcols(1 2) case(preserve)
        foreach it in dd_federations control_sequences dd_mean_total_last_pre {
            quietly summarize value if analysis == "`a'" & item == "`it'", meanonly
            local v_`it' = r(mean)
        }
        restore
        fint `v_dd_federations'
        global S`k'_7 "`r(s)'"
        fint `v_control_sequences'
        global S`k'_8 "`r(s)'"
        fnum `v_dd_mean_total_last_pre' 1
        global S`k'_9 "`r(s)'"
    }
    local labs `""Sanctioned meet (0)" "" "Placebo, meet −2" "" "Sanctioned lifters in the placebo" "Sanctioned lifters at meet 0" "Federations" "Comparison sequences" "Mean total at meet −1 (kg)""'
    tb_init 4
    local i = 0
    foreach lab of local labs {
        local ++i
        if `i' == 5 tb_mark space
        tb_row "`lab'" "${S1_`i'}" "${S2_`i'}" "${S3_`i'}" "${S4_`i'}"
    }
    tb_write `tname', caption("`caption'") size(footnotesize) first(4.6cm) h1("|(1)|(2)|(3)|(4)") ///
        h2("|All equipment,~n~kg|All equipment,~n~log|Raw only,~n~kg|Raw only,~n~log") notes("`notes'")
end
local snote "Event-study estimates around the meet at which a lifter was disqualified for doping (OpenPowerlifting place code DD). The unit is a lifter's sequence of tested meets in one equipment category since 2005; time is the career meet within the sequence, and the reference is the last tested meet before the sanction (−1). OpenPowerlifting records no total for a sanctioned entry, so the outcome at the sanctioned meet is the sum of the three best lifts, which must all be valid; sanctions whose reconstructed total differs from the previous total by more than 50% are dropped as recording errors. Comparison sequences are a 30% random sample of lifters never sanctioned whose modal federation is one of the sanctioned lifters' federations; comparisons are made within modal federation × equipment @STRAT@with calendar time as a control. Few sanctioned lifters have histories long enough for placebos at meets −3 and −4, which the estimator does not report. Log totals in log points. Standard errors clustered by sequence in parentheses. $STAR_NOTE"
local n1 = subinstr("`snote'", "@STRAT@", "and within quintiles of Dots points at the first meet of the sequence, ", 1)
local n2 = subinstr("`snote'", "@STRAT@", "", 1)
sanction_table s10_sanctioned, caption("Table A10. Totals of lifters at the meet where they were sanctioned for doping") ///
    an(all_kg_s all_log_s raw_kg_s raw_log_s) strat(Yes) notes("`n1'")
sanction_table s11_sanctioned_unstrat, caption("Table A11. Sanctioned lifters, comparisons not stratified by entry strength") ///
    an(all_kg all_log raw_kg raw_log) strat(No) notes("`n2'")

* ============================================================ Supplement
* ---- S1 counts
import delimited using "`O'/switch_counts.csv", clear varnames(1) case(preserve) stringcols(1 2 3)
keep if sex == "All" & inlist(direction, "T->U", "U->T")
tempfile sc
save `sc'
local keys switchers pre2 pre2_post2 pre3_post3 absorbing return_to_start same_federation other_federation switch_2010plus gap_days_median
local labs `""Lifters whose first switch is in this direction" "With 2+ meets before the switch" "With 2+ meets before and 2+ after" "With 3+ meets before and 3+ after" "Never return to the initial regime" "Return to the initial regime" "Switch within the same federation" "Switch across federations" "First switch in 2010 or later" "Median days between the two meets""'
local i = 0
foreach key of local keys {
    local ++i
    local lab : word `i' of `labs'
    local cells ""
    foreach smp in raw all_equipment {
        foreach dr in "T->U" "U->T" {
            summarize `key' if sample == "`smp'" & direction == "`dr'", meanonly
            fint `r(mean)'
            local cells `"`cells' "`r(s)'""'
        }
    }
    local row`i' `""`lab'" `cells'"'
}
local vi = 0
foreach v in lifters never_switch_T_2plus never_switch_U_2plus {
    local ++vi
    foreach smp in raw all_equipment {
        local sa = cond("`smp'" == "raw", "r", "a")
        summarize `v' if sample == "`smp'", meanonly
        fint `r(mean)'
        local n`vi'`sa' "`r(s)'"
    }
}
tb_init 4
forvalues i = 1/10 {
    tb_row `row`i''
}
tb_mark rule
tb_row "Lifters in the data (valid totals)" "`n1r'" "" "`n1a'" ""
tb_row "Never switch, always tested, 2+ meets" "`n2r'" "" "`n2a'" ""
tb_row "Never switch, always untested, 2+ meets" "`n3r'" "" "`n3a'" ""
tb_write s1_counts, caption("Table A1. Lifters who switch between tested and untested competition") align(lrrrr) first(5.6cm) ///
    h1("|Raw,~n~T -> U|Raw,~n~U -> T|All equipment,~n~T -> U|All equipment,~n~U -> T") ///
    notes("Counts over the full OpenPowerlifting history (release of 28 November 2026), full-power meets with a valid total. Switches are defined on each lifter's sequence of meets in the equipment category of the column, ignoring meets in which the lifter entered both tested and untested divisions. The direction is that of the lifter's first change of regime, so each lifter appears in at most one direction. Before and after count meets relative to the first switch.")

* ---- S2 federation pairs
import delimited using "`O'/switch_federation_pairs.csv", clear varnames(1) case(preserve) stringcols(1 2 3 4)
keep if sample == "raw"
gsort direction -switchers fed_before fed_after
by direction: gen int r = _n
keep if r <= 8
tempfile pr
save `pr'
forvalues i = 1/8 {
    foreach dr in "T->U" "U->T" {
        use `pr', clear
        keep if direction == "`dr'" & r == `i'
        local d = cond("`dr'" == "T->U", "a", "b")
        local p`d' = fed_before[1] + " -> " + fed_after[1]
        fint `=switchers[1]'
        local n`d' "`r(s)'"
    }
    local row`i' `""`pa'" "`na'" "`pb'" "`nb'""'
}
tb_init 3
forvalues i = 1/8 {
    tb_row `row`i''
}
tb_write s2_pairs, caption("Table A2. Most frequent federation pairs at the first Raw switch") align(lrlr) ///
    h1("T -> U, federations|Switchers|U -> T, federations|Switchers") ///
    notes("Most frequent federation pairs at the first Raw switch (federation of the last meet before the switch and of the first meet after it), full history. Pairs with the same federation on both sides are switches between the tested and untested divisions of one federation.")

* ---- S3 Sun and Abraham
import delimited using "`O'/event_study_sa.csv", clear varnames(1) case(preserve)
tempfile sa
save `sa'
local N = _N
forvalues i = 1/`N' {
    use `sa', clear
    local per = period[`i']
    local pl = cond(`per' < 0, "`per'", "+`per'")
    local pl = subinstr("`pl'", "-", "−", 1)
    if `per' == -5 local pl "−5 or earlier"
    if `per' == 5 local pl "+5 or later"
    coefcell `=estimate[`i']' `=se[`i']' 2 `=pvalue[`i']'
    local row`i' `""`pl'" "`r(c)'" "`r(s)'""'
}
tb_init 2
forvalues i = 1/`N' {
    tb_row `row`i''
}
tb_write s4_sa, caption("Table A4. Sun and Abraham event-study coefficients, main sample") align(lcc) ///
    h1("Meets relative to the first untested meet|Estimate|SE") ///
    notes("Interaction-weighted estimates of Sun and Abraham in the main sample, with the first switch from tested to untested competition coded as absorbing, always-tested lifters as controls, lifter and career-meet fixed effects, and the meet immediately before the switch (−1) as reference. Period 0 is the first untested meet. Periods of −5 or earlier and of +5 or later are each pooled into one indicator, because single-cohort cells at the most distant periods made the variance matrix singular when every period had its own indicator. `sl' lifters (`msw' switchers) and `sr' lifter-meets. Standard errors clustered by lifter. $STAR_NOTE")

* ---- S4 other outcomes (event study)
local an out_log_total out_Best3SquatKg out_Best3BenchKg out_Best3DeadliftKg out_Dots out_Goodlift out_BodyweightKg out_failed
local k = 0
foreach a of local an {
    local ++k
    local dd = cond("`a'" == "out_log_total", 4, cond("`a'" == "out_failed", 3, 2))
    dcdh_cells "`EX'" "`a'" 0 `dd'
    es_store `k'
    fint ${NSW`k'}
    global C`k'_20 "`r(s)'"
    fint ${LIF`k'}
    global C`k'_21 "`r(s)'"
    fnum ${PRE`k'} `=cond("`a'" == "out_log_total", 4, 1)'
    global C`k'_22 "`r(s)'"
}
tb_init 8
es_body 8
foreach i in 20 21 22 {
    local lab = cond(`i' == 20, "Switchers in the sample", cond(`i' == 21, "Lifters", "Pre-switch mean of the outcome"))
    tb_row "`lab'" "${C1_`i'}" "${C2_`i'}" "${C3_`i'}" "${C4_`i'}" "${C5_`i'}" "${C6_`i'}" "${C7_`i'}" "${C8_`i'}"
}
tb_write s5_outcomes, caption("Table A5. Event-study estimates for other outcomes, first switches to untested competition") ///
    size(footnotesize) landscape h1("|(1)|(2)|(3)|(4)|(5)|(6)|(7)|(8)") ///
    h2("|Log total|Squat (kg)|Bench (kg)|Deadlift (kg)|Dots|Goodlift|Body mass (kg)|Failed attempts") ///
    notes("Each column re-estimates Table 3, column (1), with another outcome. Log total is in log points. Failed attempts count the missed attempts out of nine, on lifter-meets with all nine attempts recorded. Columns estimated on fewer lifter-meets keep the regime paths of the main sample, as in Table 7. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ---- S5 trends and reverse switch
dcdh_cells "`ES'" "main|T->U|raw"
es_store 1
dcdh_cells "`EX'" "trend_TU"
es_store 2
dcdh_cells "`ES'" "main|U->T|raw" 1
es_store 3
dcdh_cells "`EX'" "trend_UT" 1
es_store 4
tb_init 4
es_body 4
tb_mark rule
tb_row "Lifter-specific linear trends" "No" "Yes" "No" "Yes"
tb_write s6_trends, caption("Table A6. Linear trends, and the reverse switch as a descriptive pattern") size(footnotesize) first(4.4cm) ///
    h1("|(1)|(2)|(3)|(4)") h2("Direction of first switch|T -> U|T -> U|U -> T|U -> T") ///
    notes("Dependent variable is the competition total in kilograms; main sample. Column (1) repeats Table 3, column (1). Column (3) applies the same estimator to first switches from untested to tested competition; its placebos reject parallel trends, so the column describes the selection of declining lifters into testing and has no causal reading. Columns (2) and (4) add lifter-specific linear trends in career meets, which identifies the effects only from switchers with at least two meets before the switch. Entries for U -> T columns are multiplied by −1 so that they read as changes in the total; negative values after the switch mean lower totals in tested competition. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ---- S6 static estimates for all outcomes
import delimited using "`O'/extensions_static.csv", clear varnames(1) case(preserve)
tempfile st
save `st'
use `st', clear
local outs TotalKg log_total Best3SquatKg Best3BenchKg Best3DeadliftKg Dots Goodlift BodyweightKg failed
local labs `""Total (kg)" "Log total" "Squat (kg)" "Bench press (kg)" "Deadlift (kg)" "Dots points" "Goodlift points" "Body mass (kg)" "Failed attempts (of nine)""'
local i = 0
foreach y of local outs {
    local ++i
    local lab : word `i' of `labs'
    local dd = cond("`y'" == "log_total", 4, cond("`y'" == "failed", 3, 2))
    local md = cond("`y'" == "log_total", 4, 2)
    local ra `""`lab'""'
    local rb `""""'
    foreach smp in full single_federation {
        summarize coef if sample == "`smp'" & outcome == "`y'", meanonly
        local b = r(mean)
        summarize se if sample == "`smp'" & outcome == "`y'", meanonly
        local s = r(mean)
        summarize pvalue if sample == "`smp'" & outcome == "`y'", meanonly
        coefcell `b' `s' `dd' `r(mean)'
        local cc "`r(c)'"
        local ss "`r(s)'"
        summarize n if sample == "`smp'" & outcome == "`y'", meanonly
        fint `r(mean)'
        local nn "`r(s)'"
        summarize mean_y if sample == "`smp'" & outcome == "`y'", meanonly
        fnum `r(mean)' `md'
        local ra `"`ra' "`cc'" "`nn'" "`r(s)'""'
        local rb `"`rb' "`ss'" "" """'
    }
    local ra`i' `"`ra'"'
    local rb`i' `"`rb'"'
}
tb_init 6
forvalues i = 1/9 {
    tb_row `ra`i''
    tb_row `rb`i''
}
tb_write s7_static, caption("Table A7. Static estimates for all outcomes") align(lcrrcrr) size(footnotesize) ///
    h1("|@@3@@All lifters|||@@3@@Single-federation histories||") ///
    h2("|Untested~n~meet|Lifter-~n~meets|Mean|Untested~n~meet|Lifter-~n~meets|Mean") ///
    notes("Static estimates with the main specification (lifter and year fixed effects, age-class, experience and gap indicators). Failed attempts use entries with all nine attempts recorded. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ---- S7 cohorts
import delimited using "`O'/switch_cohorts_by_year.csv", clear varnames(1) case(preserve) stringcols(1 2)
keep if sample == "raw" & year >= 2010
gen str2 d = cond(direction == "T->U", "tu", "ut")
keep year d switchers
reshape wide switchers, i(year) j(d) string
sort year
local N = _N
forvalues i = 1/`N' {
    fint `=switcherstu[`i']'
    local a "`r(s)'"
    fint `=switchersut[`i']'
    local row`i' `""`=year[`i']'" "`a'" "`r(s)'""'
}
tb_init 2
forvalues i = 1/`N' {
    tb_row `row`i''
}
tb_write s3_cohorts, caption("Table A3. First Raw switches by year") align(lrr) h1("Year of first switch|T -> U|U -> T") ///
    notes("First Raw switches by calendar year, full history. The 2026 figures cover meets up to 22 November 2026.")

* ---- S8 event-study robustness
local an main consistent from2015 no_time_ctrl no_returners no_uspa uspa_only balanced01 balanced cluster_fed
local k = 0
foreach a of local an {
    local ++k
    dcdh_cells "`O'/es_robustness_dcdh.csv" "`a'"
    es_store `k'
    fint ${NSW`k'}
    global C`k'_20 "`r(s)'"
    fint ${LIF`k'}
    global C`k'_21 "`r(s)'"
    fnum ${PRE`k'} 1
    global C`k'_22 "`r(s)'"
}
import delimited using "`O'/es_robustness_dcdh.csv", clear varnames(1) stringcols(1 2) case(preserve)
summarize switchers_sample if analysis == "main", meanonly
fint `r(mean)'
local nsw_main "`r(s)'"
summarize switchers_sample if analysis == "uspa_only", meanonly
fint `r(mean)'
local nsw_uspa "`r(s)'"
tb_init 10
es_body 10
foreach i in 20 21 22 {
    local lab = cond(`i' == 20, "Switchers in the sample", cond(`i' == 21, "Lifters", "Pre-switch mean of the total (kg)"))
    tb_row "`lab'" "${C1_`i'}" "${C2_`i'}" "${C3_`i'}" "${C4_`i'}" "${C5_`i'}" "${C6_`i'}" "${C7_`i'}" "${C8_`i'}" "${C9_`i'}" "${C10_`i'}"
}
tb_write s8_es_robustness, caption("Table A8. Robustness of the event-study estimates") size(scriptsize) landscape ///
    h1("|(1)|(2)|(3)|(4)|(5)|(6)|(7)|(8)|(9)|(10)") ///
    h2("|Main|Consistent~n~names|From~n~2015|No time~n~control|No~n~returners|Excluding~n~USPA|USPA~n~only|Observed~n~−1 to +1|Observed~n~−2 to +1|Clustered by~n~federation") ///
    notes("Dependent variable is the competition total in kilograms. Column (1) repeats Table 3, column (1): first switches from tested to untested competition in the main sample, with comparisons within federation and a calendar-time control. Each other column changes one element. (2) drops names with more than one recorded sex or an implied birth year that varies by more than two years. (3) keeps meets from 2015 onward. (4) drops the calendar-time control. (5) drops lifters who switch and later compete again in their initial regime, which conditions on the path after the switch, so this column describes lifters who stay untested and has no causal reading. (6) drops USPA, which contributes `nsw_uspa' of the `nsw_main' switchers, and (7) keeps USPA only. Columns (8) and (9) fix the composition of switchers by keeping only those observed at meets −1, 0 and +1, or at meets −2 to +1, so that the same switchers enter both effects, and report two effects and one placebo, which uses the switchers observed at meet −2. Column (10) clusters standard errors by federation, within which every lifter of the main sample competes, so that it allows for shocks common to lifters of the same meets; the other columns cluster by lifter. Standard errors in parentheses. $STAR_NOTE")

* ---- S9 sensitivity to violations of parallel trends
import delimited using "`O'/honestdid_results.csv", clear varnames(1) stringcols(1 2 3 4)
tempfile hd
save `hd'
local nr = 0
local pn = 0
foreach smp in main f2 {
foreach pre in "three placebos" "placebo at meet -2 only" {
    local ++nr
    local ++pn
    local pl = word("A B C D", `pn')
    local who = cond("`smp'" == "main", "all switchers of the main sample", "switchers with two or more earlier tested meets")
    local title = cond("`pre'" == "three placebos", "Panel `pl'. Pre-period coefficients at meets −4, −3 and −2; `who'", "Panel `pl'. Pre-period coefficient at meet −2 only; `who'")
    local kind`nr' panel
    local row`nr' "`title'"
    use `hd', clear
    keep if sample == "`smp'" & pre_periods == "`pre'"
    levelsof m if restriction == "RM" & m > 0, local(rms)
    levelsof m if restriction == "SD" & m > 0, local(sds)
    local specs "Original|."
    foreach m of local rms {
        local specs "`specs' RM|`m'"
    }
    foreach m of local sds {
        local specs "`specs' SD|`m'"
    }
    foreach sp of local specs {
        local rs = substr("`sp'", 1, strpos("`sp'", "|") - 1)
        local m = substr("`sp'", strpos("`sp'", "|") + 1, .)
        if "`rs'" == "Original" local lab "Parallel trends (original 95% interval)"
        if "`rs'" == "RM" local lab "Relative magnitudes, Mbar = `=strofreal(`m')'"
        if "`rs'" == "SD" local lab "Smoothness, M = `=strofreal(`m')' kg"
        local cells `""`lab'""'
        foreach t in meet0 meet1 avg01 {
            if "`rs'" == "Original" local cond target == "`t'" & restriction == "Original"
            else local cond target == "`t'" & restriction == "`rs'" & abs(m - `m') < 1e-6
            quietly summarize lb if `cond', meanonly
            local lo = r(mean)
            quietly summarize ub if `cond', meanonly
            local hi = r(mean)
            local c ""
            if !missing(`lo') {
                fnum `lo' 2
                local a "`r(s)'"
                fnum `hi' 2
                local c "[`a', `r(s)']"
            }
            local cells `"`cells' "`c'""'
        }
        local ++nr
        local kind`nr' row
        local row`nr' `"`cells'"'
    }
    preserve
    import delimited using "`O'/honestdid_breakdown.csv", clear varnames(1) case(preserve) stringcols(1 2 3)
    local cells `""Breakdown Mbar (largest with interval above zero)""'
    foreach t in meet0 meet1 avg01 {
        quietly summarize breakdown_Mbar if sample == "`smp'" & pre_periods == "`pre'" & target == "`t'", meanonly
        if missing(r(mean)) local c "<0.02"
        else {
            fnum `r(mean)' 2
            local c "`r(s)'"
        }
        local cells `"`cells' "`c'""'
    }
    restore
    local ++nr
    local kind`nr' row
    local row`nr' `"`cells'"'
}
}
tb_init 3
forvalues i = 1/`nr' {
    if "`kind`i''" == "panel" tb_mark panel "`row`i''"
    else tb_row `row`i''
}
tb_write s9_honestdid, caption("Table A9. Sensitivity of the event-study estimates to violations of parallel trends") ///
    align(lccc) size(footnotesize) first(6.2cm) h1("|Meet 0|Meet +1|Average of~n~0 and +1") ///
    notes("95% confidence intervals for the event-study estimates of a first switch from tested to untested competition on the total (kg), robust to violations of parallel trends (Rambachan and Roth 2023), using the conditional least-favourable hybrid method for relative magnitudes and fixed-length confidence intervals for smoothness. An interval includes zero when its lower bound is negative. Panels A and B use the coefficients of Table 3, column (1), whose effects come from all switchers and whose placebos come only from the switchers with two or more earlier tested meets. Panels C and D use the coefficients of Table 3, column (3), in which effects and placebos come from the same switchers. Coefficients enter in event-time order, placebos at meets −4, −3 and −2 and effects at meets 0 to +3, all relative to meet −1; a placebo is the change from meet −1 back to an earlier meet, net of comparison lifters, which a simulation confirms (Section A2.4). The covariance is the estimator's analytical joint covariance of placebos and effects. Relative magnitudes bound the change in the violation of parallel trends between consecutive meets after the switch by Mbar times the largest such change before the switch. Smoothness bounds the second difference of the violation by M kg per meet. The breakdown value is the largest Mbar at which the interval excludes zero, found by bisection to within 0.02.")

* ---- S11 magnitude
import delimited using "`O'/magnitude.csv", clear varnames(1) case(preserve) stringcols(1)
tempfile mg
save `mg'
local keys mean_delta share_alone_in_class share_win share_rank_worse share_rank_worse_with_rivals share_lose_win_w_rivals share_lose_pod_w_rivals mean_pct mean_pct_cf mean_pct_change lifters
local labs `""Gain subtracted (kg, mean)" "Switchers alone in their class (%)" "Switchers who win their class (%)" "Place would be worse without the gain (%)" "  among switchers with rivals (%)" "Class winners with rivals who would lose the win (%)" "Podium finishers with rivals who would lose the podium (%)" "Percentile among comparable tested lifters, actual" "Percentile among comparable tested lifters, without the gain" "Change in percentile (points, mean)" "Switchers""'
local i = 0
foreach key of local keys {
    local ++i
    local lab : word `i' of `labs'
    local sc = cond(substr("`key'", 1, 6) == "share_", 100, 1)
    local dd = cond(inlist("`key'", "mean_delta", "mean_pct_change"), 2, 1)
    local cells `""`lab'""'
    foreach a in average by_sex {
        forvalues e = 0/0 {
            summarize `key' if assumption == "`a'" & meet == `e', meanonly
            if "`key'" == "lifters" fint `r(mean)'
            else fnum `=`sc' * r(mean)' `dd'
            local cells `"`cells' "`r(s)'""'
        }
    }
    local row`i' `"`cells'"'
}
tb_init 2
forvalues i = 1/11 {
    if `i' == 11 tb_mark rule
    tb_row `row`i''
}
tb_write s21_magnitude, caption("Table A21. Illustrative simulation of the first untested meet without the average gain") align(lcc) size(footnotesize) ///
    first(8.0cm) h1("|Average effect|Effect by sex") ///
    notes("Switchers of the main sample at their first untested meet (meet 0). Each switcher's total is compared with the total minus the estimated effect at meet 0, the average effect (Table 3, column 1) or the effect for the switcher's sex (Table 4). Subtracting an average from every switcher assumes a homogeneous effect, so the simulation illustrates orders of magnitude and does not identify which switcher would have lost a place. The estimate at meet +1 is not applied in this way, because it mixes switchers who stay untested with switchers who return. A class is the set of entries at the same meet in the same division, weight class, sex and testing status; the place is one plus the number of rivals with a higher total. Percentiles locate the total in the distribution of tested Raw totals in the same federation, sex, weight class and year, among cells with at least 20 entries. The exercise applies the same effect to every switcher in a group.")

* ---- S12 timing of the switch and initial strength
local an split_F1 split_F2plus strata_kg strata_log dotshigh_log
local k = 0
foreach a of local an {
    local ++k
    local dd = cond(strpos("`a'", "log"), 4, 2)
    dcdh_cells "`O'/referee_checks_dcdh.csv" "`a'" 0 `dd'
    es_store `k'
    fint ${NSW`k'}
    global C`k'_20 "`r(s)'"
    fint ${LIF`k'}
    global C`k'_21 "`r(s)'"
    fnum ${PRE`k'} `dd'
    if `dd' == 2 fnum ${PRE`k'} 1
    global C`k'_22 "`r(s)'"
}
tb_init 5
es_body 5
foreach i in 20 21 22 {
    local lab = cond(`i' == 20, "Switchers in the sample", cond(`i' == 21, "Lifters", "Pre-switch mean of the outcome"))
    tb_row "`lab'" "${C1_`i'}" "${C2_`i'}" "${C3_`i'}" "${C4_`i'}" "${C5_`i'}"
}
tb_write s12_es_checks, caption("Table A12. Event-study estimates by timing of the switch and by initial strength") ///
    size(footnotesize) first(4.0cm) landscape h1("|(1)|(2)|(3)|(4)|(5)") ///
    h2("|One tested~n~meet before|Two or more~n~tested meets|Strength~n~strata, kg|Strength~n~strata, log|Top entry-~n~strength tercile, log") ///
    notes("Each column re-estimates Table 3, column (1). Columns (1) and (2) split switchers from tested to untested competition by the number of tested meets they have in the panel before the switch; switchers with a single earlier meet have no pre-period, so no placebo can be estimated for them, and the placebos of the main estimate come entirely from column (2). Columns (3) and (4) make comparisons within federation, sex and quintile of Dots points at the lifter's first panel meet, the stratification by initial strength used for sanctioned lifters in Table A10. Column (5) restricts the sample to the top tercile of Dots points at entry within sex (Table 4, column 8) with the log total as outcome. Log totals in log points. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ---- S13 return decision
import delimited using "`O'/sorting_return.csv", clear varnames(1) case(preserve) stringcols(1 2)
tempfile so2
save `so2'
local keys main place_controls trim_1pct placebo_pre_gain both_gains_g uncond_stays_untested uncond_returns uncond_exits
local labs `""Return at the next meet, Table 8 column (3)" "Adding place, class win and no-rival indicators at meet 0" "Trimming 1% of realized gains in each tail" "Placebo: residual gain from meet −2 to −1" "Realized gain, with the pre-switch residual gain as control" "All switchers: next meet untested" "All switchers: next meet tested" "All switchers: not observed again""'
local nr = 1
local kind1 panel
local row1 "Coefficients on the realized gain at the first untested meet, in percentage points per 10 kg"
local i = 0
foreach key of local keys {
    local ++i
    local lab : word `i' of `labs'
    use `so2', clear
    keep if spec == "`key'"
    coefcell `=100 * coef[1]' `=100 * se[1]' 2 `=p[1]'
    local cc "`r(c)'"
    local ss "`r(s)'"
    fint `=n[1]'
    local nn "`r(s)'"
    fnum `=100 * mean_y[1]' 1
    local ++nr
    local kind`nr' row
    local row`nr' `""`lab'" "`cc'" "`ss'" "`nn'" "`r(s)'""'
}
tb_init 4
forvalues i = 1/`nr' {
    if "`kind`i''" == "panel" tb_mark panel "`row`i''"
    else tb_row `row`i''
}
tb_write s13_return_share, caption("Table A13. Robustness of the return decision") ///
    align(lcccc) size(scriptsize) first(9.0cm) h1("|Estimate|SE|N|Mean (%)") ///
    notes("Linear probability models as in Table 8, with federation and year fixed effects and the controls of column (3); the last three rows use all switchers of the main sample and drop the time to the next meet, which is undefined for those not observed again. Robust standard errors. $STAR_NOTE")
* ============================================================ Tables A14 to A18
local RV "`O'/revision_dcdh.csv"
local RC "`O'/revision_reconcile_dcdh.csv"

* ---- S14 all horizons, by eligibility rule and later changes of federation
dcdh_cells "`ES'" "main|T->U|raw"
es_store 1
dcdh_cells "`O'/main_split_dcdh.csv" "main_later_change|T->U|raw"
es_store 2
dcdh_cells "`O'/main_split_dcdh.csv" "main_no_change|T->U|raw"
es_store 3
dcdh_cells "`ES'" "within_fed|T->U|raw"
es_store 4
forvalues k = 1/4 {
    fint ${LIF`k'}
    local lif`k' "`r(s)'"
    fint ${ROWS`k'}
    local rw`k' "`r(s)'"
}
tb_init 4
es_body 4
tb_mark rule
tb_row "Lifters" "`lif1'" "`lif2'" "`lif3'" "`lif4'"
tb_row "Lifter-meets" "`rw1'" "`rw2'" "`rw3'" "`rw4'"
tb_write s14_eligibility, caption("Table A14. Event-study estimates at all horizons, by eligibility rule and later changes of federation") ///
    size(footnotesize) first(4.4cm) ///
    h1("|(1)|(2)|(3)|(4)") h2("Eligibility|History to date|History to date|History to date|Whole history") ///
    h3("Switchers kept|All (main)|Later leave~n~federation|Stay in~n~federation|All") ///
    notes("Dependent variable is the competition total in kilograms; estimator, controls and conventions as in Table 3, column (1), which column (1) reproduces with the estimates at all horizons. Meets +1 to +3 are the next meets observed after the first untested meet, whatever their regime, and under the main rule a later change of federation ends a lifter's follow-up, which can add selection at those horizons. Columns (2) and (3) keep, among the switchers of the main sample, those who later compete in another federation and those who do not, each with all comparison lifters of the main sample; they split the main sample by later events and describe it, without a causal reading of the difference. Column (4) keeps lifters whose whole Raw history since 2010 is in one federation that runs both regimes, a rule that conditions on later careers. Standard errors clustered by lifter in parentheses. $STAR_NOTE")

* ---- S15 follow-up of switchers eligible under the history rule
import delimited using "`O'/main_followup.csv", clear varnames(1) case(preserve)
local sw = switchers[1]
local mig = migrants[1]
forvalues j = 1/3 {
    local o`j' = obs`j'[1]
    local f`j' = infed`j'[1]
    local u`j' = unt`j'[1]
}
fint `sw'
local sws "`r(s)'"
fint `mig'
local migs "`r(s)'"
import delimited using "`O'/main_migration.csv", clear varnames(1) case(preserve) stringcols(1)
quietly summarize n
local mtot = r(sum)
gen double _t = n * share_tested
quietly summarize _t
fnum `=100 * r(sum) / `mtot'' 1
local mshare "`r(s)'"
gsort -n
local d1 = Federation[1]
fint `=n[1]'
local n1 "`r(s)'"
fnum `=100 * share_tested[1]' 0
local s1 "`r(s)'"
local d2 = Federation[2]
fint `=n[2]'
local n2 "`r(s)'"
local d3 = Federation[3]
fint `=n[3]'
local n3 "`r(s)'"
tb_init 3
foreach r in o f u {
    if "`r'" == "o" local lab "Observed, any federation"
    if "`r'" == "f" local lab "Observed in the initial federation"
    if "`r'" == "u" local lab "Untested, any federation"
    local a ""
    forvalues j = 1/3 {
        fint ``r'`j''
        local v "`r(s)'"
        fnum `=100 * ``r'`j'' / `sw'' 1
        local a `"`a' "`v' (`r(s)')""'
    }
    tb_row "`lab'" `a'
}
tb_write s15_followup, caption("Table A15. Follow-up of the switchers of the main sample in any federation") ///
    align(lccc) size(footnotesize) first(5.6cm) h1("|Meet +1|Meet +2|Meet +3") ///
    notes("Switchers from tested to untested competition in the main sample (`sws' lifters, of whom `migs' later compete in another federation). Entries are numbers of switchers, with the percentage of all these switchers in parentheses. Observation in any federation uses the full Raw panel. The event study of the main sample (Table 3, column 1) uses only meets in the initial federation, so a later change of federation ends a lifter's follow-up there, like any other absence from the data. Of the `migs' switchers who later change federation, `mshare'% compete tested at their first meet in the new federation; the most frequent destinations are `d1' (`n1' lifters, `s1'% tested), `d2' (`n2') and `d3' (`n3').")

* ---- t4_events
import delimited using "`O'/revision_event_contrast.csv", clear varnames(1) case(preserve) stringcols(1)
gen str8 smp = "all"
tempfile evc
save `evc'
import delimited using "`O'/revision_event_contrast_main.csv", clear varnames(1) case(preserve) stringcols(1)
gen str8 smp = "main"
append using `evc'
tempfile ev
save `ev'
tb_init 4
foreach pn in A B C D {
    if "`pn'" == "A" {
        local s all
        local y dtot
        local t "Panel A. Change in total from the previous meet (kg)"
    }
    if "`pn'" == "B" {
        local s all
        local y dtot365
        local t "Panel B. Change in total, lifters whose previous meet was less than 365 days earlier (kg)"
    }
    if "`pn'" == "C" {
        local s all
        local y dtot_pre
        local t "Panel C. Placebo: change in total between the two meets before the event (kg)"
    }
    if "`pn'" == "D" {
        local s main
        local y dtot
        local t "Panel D. Change in total from the previous meet (kg), lifters of the main sample"
    }
    preserve
    use `ev', clear
    keep if smp == "`s'" & outcome == "`y'"
    sort col
    local a ""
    local b ""
    forvalues c = 1/4 {
        coefcell `=b[`c']' `=se[`c']' 2 `=p[`c']'
        local a `"`a' "`r(c)'""'
        local b `"`b' "`r(s)'""'
    }
    foreach v in n_sw n_st n_ev n_fed {
        fint `=`v'[1]'
        local k_`v' "`r(s)'"
    }
    restore
    tb_mark panel "`t'"
    tb_row "Switcher at the event" `a'
    tb_row "" `b'
    tb_row "Switchers" "`k_n_sw'" "`k_n_sw'" "`k_n_sw'" "`k_n_sw'"
    tb_row "Comparison lifters" "`k_n_st'" "`k_n_st'" "`k_n_st'" "`k_n_st'"
    tb_row "Events" "`k_n_ev'" "`k_n_ev'" "`k_n_ev'" "`k_n_ev'"
    tb_row "Federations" "`k_n_fed'" "`k_n_fed'" "`k_n_fed'" "`k_n_fed'"
}
tb_mark rule
tb_row "Federation-by-town FE" "No" "No" "Yes" "Yes"
tb_row "Event FE" "No" "No" "No" "Yes"
tb_write t5_events, caption("Table 5. Switchers and lifters who stay tested at the same event") ///
    size(footnotesize) first(6.2cm) h1("|(1)|(2)|(3)|(4)") h2("|Unadjusted|@@3@@Adjusted for controls||") ///
    notes("One observation per lifter and event. An event groups the meets of one federation held in the same town on consecutive days; the sample keeps events with valid Raw entries of both regimes and at least one switcher and one comparison lifter. Switchers compete untested at the event for the first time; comparison lifters compete tested there and have never competed untested. For both groups the previous Raw meet is tested, held in the same federation and more than three days before the event. Column (1) is unadjusted; column (2) adds sex, earlier Raw meets in the data (1, 2, 3–4, 5–9, 10+), the total at the previous meet and its square, and days since the previous meet (<90, 90–179, 180–364, 365+); columns (3) and (4) add the fixed effects shown, and event fixed effects nest federation-by-town fixed effects. Each panel uses the observations of its column (4). Panels A to C use all lifters and Panel D the lifters of the main sample. Panels A and B describe different populations: Panel B keeps lifters whose previous meet was less than 365 days before the event, and it is not a bound on Panel A. An event with entries of both regimes shows that both divisions were taken up, not that every lifter faced the same judges, venue or rivals. Standard errors clustered two ways, by lifter and by event, in parentheses. $STAR_NOTE")


* ---- s16_event_contrast
import delimited using "`O'/revision_event_contrast.csv", clear varnames(1) case(preserve) stringcols(1)
gen str8 smp = "all"
tempfile evc
save `evc'
import delimited using "`O'/revision_event_contrast_main.csv", clear varnames(1) case(preserve) stringcols(1)
gen str8 smp = "main"
append using `evc'
tempfile ev
save `ev'
tb_init 4
foreach pn in A B {
    if "`pn'" == "A" {
        local s all
        local y dlog
        local t "Panel A. Change in log total from the previous meet (× 100)"
    }
    if "`pn'" == "B" {
        local s main
        local y dtot_pre
        local t "Panel B. Placebo: change in total between the two meets before the event (kg), lifters of the main sample"
    }
    preserve
    use `ev', clear
    keep if smp == "`s'" & outcome == "`y'"
    sort col
    local a ""
    local b ""
    forvalues c = 1/4 {
        coefcell `=b[`c']' `=se[`c']' 2 `=p[`c']'
        local a `"`a' "`r(c)'""'
        local b `"`b' "`r(s)'""'
    }
    foreach v in n_sw n_st n_ev n_fed {
        fint `=`v'[1]'
        local k_`v' "`r(s)'"
    }
    restore
    tb_mark panel "`t'"
    tb_row "Switcher at the event" `a'
    tb_row "" `b'
    tb_row "Switchers" "`k_n_sw'" "`k_n_sw'" "`k_n_sw'" "`k_n_sw'"
    tb_row "Comparison lifters" "`k_n_st'" "`k_n_st'" "`k_n_st'" "`k_n_st'"
    tb_row "Events" "`k_n_ev'" "`k_n_ev'" "`k_n_ev'" "`k_n_ev'"
    tb_row "Federations" "`k_n_fed'" "`k_n_fed'" "`k_n_fed'" "`k_n_fed'"
}
tb_mark rule
tb_row "Federation-by-town FE" "No" "No" "Yes" "Yes"
tb_row "Event FE" "No" "No" "No" "Yes"
tb_write s16_event_contrast, caption("Table A16. Within-event contrast in log points, and placebo in the main sample") ///
    size(footnotesize) first(6.2cm) h1("|(1)|(2)|(3)|(4)") h2("|Unadjusted|@@3@@Adjusted for controls||") ///
    notes("One observation per lifter and event. An event groups the meets of one federation held in the same town on consecutive days; the sample keeps events with valid Raw entries of both regimes and at least one switcher and one comparison lifter. Switchers compete untested at the event for the first time; comparison lifters compete tested there and have never competed untested. For both groups the previous Raw meet is tested, held in the same federation and more than three days before the event. Column (1) is unadjusted; column (2) adds sex, earlier Raw meets in the data (1, 2, 3–4, 5–9, 10+), the total at the previous meet and its square, and days since the previous meet (<90, 90–179, 180–364, 365+); columns (3) and (4) add the fixed effects shown, and event fixed effects nest federation-by-town fixed effects. Each panel uses the observations of its column (4). Panel A uses all lifters and Panel B the lifters of the main sample. Standard errors clustered two ways, by lifter and by event, in parentheses. $STAR_NOTE")

* ---- S17 composition of the within-event contrast
import delimited using "`O'/revision_checks_comp.csv", clear varnames(1) case(preserve)
gen str20 group = cond(sw_both == 1, "main_both", "main_else")
keep group n women uspa tot_prev k gap_d dtot
tempfile cmp2
save `cmp2'
import delimited using "`O'/revision_event_comp.csv", clear varnames(1) case(preserve) stringcols(1)
drop if group == "main_switchers"
append using `cmp2'
preserve
keep if inlist(group, "main_both", "main_else")
collapse (mean) women uspa tot_prev k gap_d dtot (rawsum) n [aw = n]
gen str20 group = "main_switchers"
tempfile cm3
save `cm3'
restore
append using `cm3'
tempfile cmp
save `cmp'
local gs main_switchers main_both main_else contrast_switchers contrast_stayers
foreach v in n women uspa tot_prev k gap_d dtot {
    local r_`v' ""
    foreach g of local gs {
        use `cmp', clear
        keep if group == "`g'"
        if "`v'" == "n" fint `=n[1]'
        else if inlist("`v'", "women", "uspa") fnum `=100 * `v'[1]' 1
        else if "`v'" == "k" fnum `=`v'[1]' 2
        else fnum `=`v'[1]' 1
        local r_`v' `"`r_`v'' "`r(s)'""'
    }
}
tb_init 5
tb_row "Lifters" `r_n'
tb_row "Women (%)" `r_women'
tb_row "USPA (%)" `r_uspa'
tb_row "Total at the previous meet (kg)" `r_tot_prev'
tb_row "Earlier Raw meets" `r_k'
tb_row "Days since the previous meet" `r_gap_d'
tb_row "Change in total from the previous meet (kg)" `r_dtot'
tb_write s17_event_comp, caption("Table A17. Composition of the within-event contrast and of the main sample") ///
    align(lccccc) size(footnotesize) first(4.0cm) ///
    h1("|@@3@@Main sample|||@@2@@Within-event contrast|") h2("|All switchers|Event with~n~both regimes|Other~n~events|Switchers|Comparison~n~lifters") ///
    notes("Means. Main sample: switchers from tested to untested competition in the main sample at their first untested meet, with the previous meet observed, all and split by whether the first untested meet belongs to an event with valid Raw entries of both regimes. Within-event contrast: the observations of Table 5, Panel A, column (4). Earlier Raw meets counts the lifter's Raw meets in the data before the meet.")

* ---- S18 destinations after the first untested meet
import delimited using "`O'/revision_dest_bins.csv", clear varnames(1) case(preserve) stringcols(1 2)
tempfile db
save `db'
import delimited using "`O'/revision_dest_lpm.csv", clear varnames(1) case(preserve) stringcols(1 2 3)
tempfile dl
save `dl'
tb_init 7
foreach pn in A B C D {
    if "`pn'" == "A" {
        local s cut
        local w open
        local t "Panel A. Main sample, next meet before the end of the data"
    }
    if "`pn'" == "B" {
        local s cut
        local w 12m
        local t "Panel B. Main sample, next meet within 12 months"
    }
    if "`pn'" == "C" {
        local s main
        local w open
        local t "Panel C. Whole-history rule, next meet before the end of the data"
    }
    if "`pn'" == "D" {
        local s main
        local w 12m
        local t "Panel D. Whole-history rule, next meet within 12 months"
    }
    tb_mark panel "`t'"
    forvalues q = 1/5 {
        preserve
        use `db', clear
        keep if sample == "`s'" & window == "`w'" & q == `q'
        fnum `=g_mean[1]' 1
        local c1 "`r(s)'"
        fint `=n[1]'
        local c2 "`r(s)'"
        fnum `=100 * share_t[1]' 1
        local c3 "`r(s)'"
        fnum `=100 * share_u[1]' 1
        local c4 "`r(s)'"
        fnum `=100 * share_none[1]' 1
        local c5 "`r(s)'"
        fnum `=100 * return_rate[1]' 1
        local c6 "`r(s)'"
        fint `=n_again[1]'
        local c7 "`r(s)'"
        restore
        local ql "Quintile `q'"
        if `q' == 1 local ql "Quintile 1 (lowest gains)"
        if `q' == 5 local ql "Quintile 5 (highest gains)"
        tb_row "`ql'" "`c1'" "`c2'" "`c3'" "`c4'" "`c5'" "`c6'" "`c7'"
    }
    local a ""
    local b ""
    preserve
    foreach o in t u n return_cond {
        use `dl', clear
        keep if sample == "`s'" & window == "`w'" & outcome == "`o'"
        coefcell `=100 * coef[1]' `=100 * se[1]' 2 `=p[1]'
        local a `"`a' "`r(c)'""'
        local b `"`b' "`r(s)'""'
        if "`o'" == "t" fint `=n[1]'
        if "`o'" == "t" local nall "`r(s)'"
        if "`o'" == "return_cond" fint `=n[1]'
        if "`o'" == "return_cond" local nret "`r(s)'"
    }
    restore
    tb_row "Slope per 10 kg of realized gain (pp)" "" "`nall'" `a' "`nret'"
    tb_row "" "" "" `b' ""
}
tb_write s18_destinations, caption("Table A18. Destinations after the first untested meet, by realized gain") ///
    landscape size(footnotesize) first(5.4cm) ///
    h1("|Mean realized~n~gain (kg)|Switchers|Next meet~n~tested (%)|Next meet~n~untested (%)|Not observed~n~again (%)|Return among~n~observed (%)|Observed~n~again") ///
    notes("One observation per switcher from tested to untested competition. The realized gain is the change in total from the last tested meet to the first untested meet minus the change predicted for comparison lifters who stay tested, as in Table 8, estimated on each sample's own comparison pairs; quintiles are formed among the switchers of each sample and window. The next meet is the lifter's next Raw meet in any federation. Panels A and C follow switchers to the end of the data; Panels B and D keep switchers whose first untested meet is at least 12 months before the last meet in the data and count a next meet only if it falls within 12 months. Slope rows are linear probability models of each destination on the realized gain, in percentage points per 10 kg, with sex, age group at the first meet, total at the previous meet and federation and year fixed effects; the switchers column gives their sample size, and the last column gives the sample size of the model of return among switchers observed again. Robust standard errors in parentheses. $STAR_NOTE")
* ---- S19 checks of the within-event contrast
import delimited using "`O'/revision_checks_contrast.csv", clear varnames(1) case(preserve) stringcols(1)
tempfile chk
save `chk'
local keys base uspa other diff_uspa champ nochamp diff_ev_champ large small diff_large gap90 gaplt365 gapcont
local labs `""Main specification (Table 5, Panel A, column 4)" "(a) USPA events" "(b) Events of other federations" "Difference, (a) minus (b)" "(c) Championship events" "(d) Other events" "Difference, (c) minus (d)" "(e) Events above the median size" "(f) Events at or below the median size" "Difference, (e) minus (f)" "(g) Previous meet 90 to 364 days before" "(h) Previous meet less than 365 days before" "(i) Finer controls for experience and days since the previous meet""'
local nr = 0
local i = 0
foreach key of local keys {
    local ++i
    local lab : word `i' of `labs'
    use `chk', clear
    keep if check == "`key'"
    coefcell `=b[1]' `=se[1]' 2 `=p[1]'
    local cc "`r(c)'"
    local ss "`r(s)'"
    local a1 ""
    local a2 ""
    local a3 ""
    if !missing(n_sw[1]) {
        fint `=n_sw[1]'
        local a1 "`r(s)'"
        fint `=n_st[1]'
        local a2 "`r(s)'"
        fint `=n_ev[1]'
        local a3 "`r(s)'"
    }
    local ++nr
    local row`nr' `""`lab'" "`cc'" "`a1'" "`a2'" "`a3'""'
    local ++nr
    local row`nr' `""" "`ss'" "" "" """'
}
tb_init 4
forvalues j = 1/`nr' {
    tb_row `row`j''
}
tb_write s19_event_checks, caption("Table A19. Checks of the within-event contrast") align(lcrrr) size(footnotesize) first(7.4cm) ///
    h1("|Switcher at~n~the event|Switchers|Comparison~n~lifters|Events") ///
    notes("Each row re-estimates Table 5, Panel A, column (4), with event fixed effects and the controls of column (2), on a subsample or with other controls. Championship events are events whose meet names mention a national, state, regional, world, continental, provincial or territorial title or a championship. Event size counts the valid Raw entries at the event's meets, and the median is taken over the events of the main specification. Differences come from a pooled regression that interacts the switcher indicator with the event-level group, with event fixed effects. Row (i) replaces the experience groups with indicators for 1 to 10 or more earlier Raw meets and adds the years since the previous meet and their square to the groups of days since the previous meet. Standard errors clustered two ways, by lifter and by event, in parentheses. $STAR_NOTE")

* ---- S20 event-study checks of switches at events with both regimes and elsewhere
capture program drop es_rowpair
program define es_rowpair
    args label file analysis
    preserve
    quietly import delimited using "`file'", clear varnames(1) stringcols(1 2) case(preserve)
    quietly keep if analysis == "`analysis'"
    local i = 0
    foreach b in Effect_1 Effect_2 Placebo_1 {
        local ++i
        local c`i' ""
        local s`i' ""
        quietly count if block == "`b'"
        if r(N) > 0 {
            quietly summarize estimate if block == "`b'", meanonly
            local e = r(mean)
            quietly summarize se if block == "`b'", meanonly
            local sd = r(mean)
            coefcell `e' `sd' 2
            local c`i' "`r(c)'"
            local s`i' "`r(s)'"
        }
    }
    quietly summarize switchers if block == "Effect_1", meanonly
    fint `r(mean)'
    local n "`r(s)'"
    restore
    tb_row "`label'" "`c1'" "`c2'" "`c3'" "`n'"
    tb_row "" "`s1'" "`s2'" "`s3'" ""
end
local RK "`O'/revision_checks_dcdh.csv"
local RC "`O'/revision_reconcile_dcdh.csv"
tb_init 4
tb_mark panel "Panel A. First untested meet at an event with entries of both regimes"
es_rowpair "All switchers" "`RC'" "switch_at_both|T->U|raw"
es_rowpair "(a) USPA" "`RK'" "both_uspa|T->U|raw"
es_rowpair "(b) Other federations" "`RK'" "both_other|T->U|raw"
es_rowpair "(c) Championship events" "`RK'" "both_champ|T->U|raw"
es_rowpair "(d) Other events" "`RK'" "both_nochamp|T->U|raw"
es_rowpair "(e) Last tested meet less than 365 days before" "`RK'" "both_gaplt365|T->U|raw"
es_rowpair "(f) Last tested meet 365 days or more before" "`RK'" "both_gapge365|T->U|raw"
tb_mark panel "Panel B. First untested meet at other events"
es_rowpair "All switchers" "`RC'" "switch_elsewhere|T->U|raw"
es_rowpair "(g) USPA" "`RK'" "else_uspa|T->U|raw"
es_rowpair "(h) Other federations" "`RK'" "else_other|T->U|raw"
tb_write t6_event_types, caption("Table 6. Event-study estimates by the regimes recorded at the switch event") ///
    align(lcccc) size(footnotesize) first(7.1cm) ///
    h1("|Meet 0, first~n~untested meet|Meet +1, next~n~observed meet|Placebo,~n~meet −2|Switchers~n~at meet 0") ///
    notes("Dependent variable is the competition total in kilograms; estimator, controls and conventions as in Table 3, column (1). Each row keeps, among the switchers of the main sample, those named in the row, together with all comparison lifters of that sample. An event groups the meets of one federation held in the same town on consecutive days; Panel A keeps switchers whose first untested meet belongs to an event with valid Raw entries of both regimes. Championship events are defined as in Table A19. Rows (e) and (f) split switchers by the days between the last tested meet and the first untested meet. Standard errors clustered by lifter in parentheses. $STAR_NOTE")
display as text "all tables written"
