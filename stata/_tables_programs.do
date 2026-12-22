* _tables_programs.do - programs that write the paper's tables in LaTeX (tabular* fragments and table floats with
* caption, label and notes, booktabs) and in pandoc
* Markdown (pipe table and note, for the Word version) from the same cells.
* Cell markup: "~n~" breaks a line inside a cell; a header cell "@@3@@Text" spans three columns.
* Coefficient cells carry significance stars (* p<0.10, ** p<0.05, *** p<0.01); standard errors go in parentheses
* in the row below.

global STAR_NOTE "* p<0.10, ** p<0.05, *** p<0.01."

* ---------------------------------------------------------------- number formats
* fnum x d: number with thousands separator, d decimals and a typographic minus sign
capture program drop fnum
program define fnum, rclass
    args x d
    if "`x'" == "" {
        return local s ""
        exit
    }
    if "`d'" == "" local d 2
    if missing(`x') {
        return local s ""
        exit
    }
    local s = strtrim(string(`x', "%24.`d'fc"))
    if substr("`s'", 1, 1) == "-" local s = "−" + substr("`s'", 2, .)
    if "`s'" == "−0" | "`s'" == "−0.0" | "`s'" == "−0.00" | "`s'" == "−0.000" | "`s'" == "−0.0000" local s = substr("`s'", 4, .)
    return local s "`s'"
end

* fint x: integer with thousands separator
capture program drop fint
program define fint, rclass
    args x
    if "`x'" == "" {
        return local s ""
        exit
    }
    if missing(`x') {
        return local s ""
        exit
    }
    return local s = strtrim(string(round(`x'), "%24.0fc"))
end

* fp p: p-value
capture program drop fpv
program define fpv, rclass
    args p
    if "`p'" == "" {
        return local s ""
        exit
    }
    if missing(`p') return local s ""
    else if `p' < 0.001 return local s "<0.001"
    else return local s = string(`p', "%5.3f")
end

* coefcell est se d [p]: coefficient with stars and standard error in parentheses; p from the normal if omitted
capture program drop coefcell
program define coefcell, rclass
    args est se d p
    if "`d'" == "" local d 2
    if missing(`est') {
        return local c ""
        return local s ""
        exit
    }
    if "`p'" == "" | "`p'" == "." local p = 2 * normal(-abs(`est' / `se'))
    local st ""
    if `p' < 0.10 local st "*"
    if `p' < 0.05 local st "**"
    if `p' < 0.01 local st "***"
    fnum `est' `d'
    local c "`r(s)'`st'"
    fnum `se' `d'
    return local c "`c'"
    return local s "(`r(s)')"
end

* ---------------------------------------------------------------- table body in memory
* tb_init K: empty body with K + 1 cell columns (c0 = row label)
capture program drop tb_init
program define tb_init
    args K
    clear
    gen str8 type = ""
    forvalues j = 0/`K' {
        gen str244 c`j' = ""
    }
    global TB_K `K'
end

* tb_row "c0" "c1" ...: appends a row of cells
capture program drop tb_row
program define tb_row
    local n = _N + 1
    quietly set obs `n'
    quietly replace type = "row" in `n'
    local j = 0
    while `"`1'"' != "" | `j' <= $TB_K {
        if `j' > $TB_K continue, break
        quietly replace c`j' = `"`1'"' in `n'
        macro shift
        local ++j
    }
end

* tb_mark type [text]: panel title, rule or space
capture program drop tb_mark
program define tb_mark
    args type text
    local n = _N + 1
    quietly set obs `n'
    quietly replace type = "`type'" in `n'
    quietly replace c0 = `"`text'"' in `n'
end

* ---------------------------------------------------------------- text conversion
* tx_tex / tx_md: convert a cell to LaTeX or to Markdown
capture program drop tx_tex
program define tx_tex, rclass
    args s
    local D = char(36)
    local B = char(92)
    local BB = char(92) + char(92)
    if strpos(`"`s'"', "~n~") {
        local out ""
        local rest `"`s'"'
        while strpos(`"`rest'"', "~n~") {
            local p = strpos(`"`rest'"', "~n~")
            local part = substr(`"`rest'"', 1, `p' - 1)
            tx_tex `"`part'"'
            local out `"`out'`r(s)'`BB' "'
            local rest = substr(`"`rest'"', `p' + 3, .)
        }
        tx_tex `"`rest'"'
        return local s `"`B'makecell[c]{`out'`r(s)'}"'
        exit
    }
    local s = usubinstr(`"`s'"', "`B'", "`B'textbackslash{}", .)
    local s = usubinstr(`"`s'"', "&", "`B'&", .)
    local s = usubinstr(`"`s'"', "%", "`B'%", .)
    local s = usubinstr(`"`s'"', "_", "`B'_", .)
    local s = usubinstr(`"`s'"', "#", "`B'#", .)
    local s = usubinstr(`"`s'"', "->", "@ARROW@", .)
    local s = usubinstr(`"`s'"', "<", "`D'<`D'", .)
    local s = usubinstr(`"`s'"', ">", "`D'>`D'", .)
    local s = usubinstr(`"`s'"', "@ARROW@", "`D'`B'rightarrow`D'", .)
    local s = usubinstr(`"`s'"', "×", "`D'`B'times`D'", .)
    local s = usubinstr(`"`s'"', "−", "`D'-`D'", .)
    local s = usubinstr(`"`s'"', "≥", "`D'`B'geq`D'", .)
    local s = usubinstr(`"`s'"', "***", "@S3@", .)
    local s = usubinstr(`"`s'"', "**", "@S2@", .)
    local s = usubinstr(`"`s'"', "*", "@S1@", .)
    local s = usubinstr(`"`s'"', "@S3@", "`D'^{***}`D'", .)
    local s = usubinstr(`"`s'"', "@S2@", "`D'^{**}`D'", .)
    local s = usubinstr(`"`s'"', "@S1@", "`D'^{*}`D'", .)
    return local s `"`s'"'
end

capture program drop tx_md
program define tx_md, rclass
    args s
    local B = char(92)
    local s = usubinstr(`"`s'"', "-~n~", "-", .)
    local s = usubinstr(`"`s'"', "~n~", " ", .)
    local s = usubinstr(`"`s'"', "->", "→", .)
    local s = usubinstr(`"`s'"', "|", "`B'|", .)
    local s = usubinstr(`"`s'"', "*", "`B'*", .)
    local s = usubinstr(`"`s'"', "<", "`B'<", .)
    return local s `"`s'"'
end

* ---------------------------------------------------------------- writer
* tb_write name, caption() notes() [align() size() first() landscape h1() h2() h3() h4()]
*   header rows h1-h4: cells separated by "|"
capture program drop tb_write
program define tb_write
    syntax name(name=tname), CAPtion(string) NOTes(string) [ALIGN(string) SIZE(string) FIRST(string) ///
        LANDscape H1(string) H2(string) H3(string) H4(string)]
    local K = $TB_K
    local ncol = `K' + 1
    if "`align'" == "" {
        local align "l"
        forvalues j = 1/`K' {
            local align "`align'c"
        }
    }
    if "`size'" == "" local size small
    local B = char(92)
    local BB = char(92) + char(92)
    local SZ = char(92) + "`size'"
    local dir "$ROOT/paper/tables"
    capture mkdir "`dir'"
    tempname fh ff fm
    file open `fh' using "`dir'/`tname'.tex", write replace text
    file open `ff' using "`dir'/`tname'_float.tex", write replace text
    file open `fm' using "`dir'/`tname'.md", write replace text
    * ---- float: caption without its number (LaTeX numbers the tables), label, fragment and notes
    local capt = ustrregexra(`"`caption'"', "^Table [A-Z]?[0-9]+[.] ", "")
    tx_tex `"`capt'"'
    local ctex `"`r(s)'"'
    tx_tex `"`notes'"'
    local ntex `"`r(s)'"'
    * wide tables float on a page of their own, rotated (sidewaystable); widths follow the line width there
    local env "table"
    local pos "[!htbp]"
    local TW = char(92) + "textwidth"
    if "`landscape'" != "" {
        local env "sidewaystable"
        local pos ""
        local TW = char(92) + "linewidth"
    }
    file write `ff' "`B'begin{`env'}`pos'" _n "`B'centering" _n
    file write `ff' `"`B'caption{`ctex'}"' _n "`B'label{tab:`tname'}" _n "`SZ'" _n
    file write `ff' "`B'input{tables/`tname'.tex}" _n "`B'vspace{2pt}" _n "`B'begin{minipage}{`TW'}" _n
    file write `ff' `"`B'footnotesize `B'emph{Notes.} `ntex'"' _n "`B'end{minipage}" _n "`B'end{`env'}" _n
    file close `ff'
    * ---- fragment: tabular* spread to the text width, booktabs rules
    local al "`align'"
    if "`first'" != "" local al = ">{`B'raggedright`B'arraybackslash}p{`first'}" + substr("`align'", 2, .)
    file write `fh' "`B'begin{tabular*}{`TW'}{@{`B'extracolsep{`B'fill}}`al'@{}}" _n "`B'toprule" _n
    * ---- Markdown header
    tx_md `"`caption'"'
    file write `fm' `"Table: `r(s)'"' _n _n
    local mdal ""
    forvalues j = 1/`ncol' {
        local a = substr("`align'", `j', 1)
        local mdal = "`mdal'|" + cond("`a'" == "l", ":---", cond("`a'" == "r", "---:", ":---:"))
    }
    local mdal "`mdal'|"
    local first_hdr = 1
    foreach h in h1 h2 h3 h4 {
        if `"``h''"' == "" continue
        local line ""
        local mline ""
        local cmr ""
        local cells `"``h''"'
        local j = 0
        local skip = 0
        while `j' < `ncol' {
            local p = strpos(`"`cells'"', "|")
            if `p' == 0 {
                local cell `"`cells'"'
                local cells ""
            }
            else {
                local cell = substr(`"`cells'"', 1, `p' - 1)
                local cells = substr(`"`cells'"', `p' + 1, .)
            }
            local ++j
            * markdown cell (span markers removed)
            local mcell = ustrregexra(`"`cell'"', "^@@[0-9]+@@", "")
            tx_md `"`mcell'"'
            local mline `"`mline'| `r(s)' "'
            if `skip' > 0 {
                local --skip
                continue
            }
            if ustrregexm(`"`cell'"', "^@@([0-9]+)@@(.*)$") {
                local n = ustrregexs(1)
                local txt = ustrregexs(2)
                local jend = `j' + `n' - 1
                if strtrim(`"`txt'"') != "" local cmr `"`cmr'`B'cmidrule(lr){`j'-`jend'}"'
                tx_tex `"`txt'"'
                local tc `"`B'multicolumn{`n'}{c}{`r(s)'}"'
                local skip = `n' - 1
            }
            else {
                tx_tex `"`cell'"'
                local tc `"`r(s)'"'
            }
            if `j' == 1 local line `"`tc'"'
            else local line `"`line' & `tc'"'
        }
        file write `fh' `"`line' `BB'"' _n
        if `"`cmr'"' != "" file write `fh' `"`cmr'"' _n
        file write `fm' `"`mline'|"' _n
        if `first_hdr' {
            file write `fm' "`mdal'" _n
            local first_hdr = 0
        }
    }
    file write `fh' "`B'midrule" _n
    * ---- body
    local N = _N
    forvalues i = 1/`N' {
        local ty = type[`i']
        if "`ty'" == "panel" {
            local t0 = c0[`i']
            tx_tex `"`t0'"'
            file write `fh' `"`B'multicolumn{`ncol'}{@{}l}{`B'textit{`r(s)'}} `BB'"' _n
            tx_md `"`t0'"'
            local pad ""
            forvalues j = 1/`K' {
                local pad "`pad' |"
            }
            file write `fm' `"| *`r(s)'* |`pad'"' _n
            continue
        }
        if "`ty'" == "rule" {
            file write `fh' "`B'midrule" _n
            continue
        }
        if "`ty'" == "space" {
            file write `fh' "`B'addlinespace[3pt]" _n
            continue
        }
        local line ""
        local mline ""
        forvalues j = 0/`K' {
            local cell = c`j'[`i']
            tx_tex `"`cell'"'
            if `j' == 0 local line `"`r(s)'"'
            else local line `"`line' & `r(s)'"'
            tx_md `"`cell'"'
            local mline `"`mline'| `r(s)' "'
        }
        file write `fh' `"`line' `BB'"' _n
        file write `fm' `"`mline'|"' _n
    }
    file write `fh' "`B'bottomrule" _n "`B'end{tabular*}" _n
    tx_md `"`notes'"'
    file write `fm' _n `"::: {custom-style="Table Note"}"' _n `"`r(s)'"' _n ":::" _n
    file close `fh'
    file close `fm'
    display as text "wrote `tname'"
end

* ---------------------------------------------------------------- event-study columns
* dcdh_cells file analysis [flip] [d]: returns r(c1) ... r(c19), the cells of the standard event-study column:
*   effects 1-4 (coefficient and SE rows), placebos 1-3, average total effect, joint p-values and switchers at
*   meet 0. flip = 1 multiplies estimates by -1 (switchers into tested competition).
*   Also r(nsw) switchers in the sample, r(lifters), r(rows), r(premean).
capture program drop dcdh_cells
program define dcdh_cells, rclass
    args file analysis flip d
    if "`flip'" == "" local flip 0
    if "`d'" == "" local d 2
    local sg = cond(`flip', -1, 1)
    preserve
    quietly import delimited using "`file'", clear varnames(1) stringcols(1 2) case(preserve)
    quietly keep if analysis == "`analysis'"
    if _N == 0 {
        display as error "no rows for `analysis' in `file'"
        restore
        exit 498
    }
    local i = 0
    foreach b in Effect_1 Effect_2 Effect_3 Effect_4 Placebo_1 Placebo_2 Placebo_3 Av_tot_eff {
        quietly count if block == "`b'"
        if r(N) == 0 {
            return local c`=`i'+1' ""
            return local c`=`i'+2' ""
        }
        else {
            quietly summarize estimate if block == "`b'", meanonly
            local e = `sg' * r(mean)
            quietly summarize se if block == "`b'", meanonly
            local s = r(mean)
            coefcell `e' `s' `d'
            return local c`=`i'+1' "`r(c)'"
            return local c`=`i'+2' "`r(s)'"
        }
        local i = `i' + 2
    }
    quietly summarize p_joint_effects, meanonly
    fpv `r(mean)'
    return local c17 "`r(s)'"
    quietly summarize p_joint_placebo, meanonly
    fpv `r(mean)'
    return local c18 "`r(s)'"
    quietly summarize switchers if block == "Effect_1", meanonly
    fint `r(mean)'
    return local c19 "`r(s)'"
    quietly summarize switchers_sample, meanonly
    return local nsw = r(mean)
    quietly summarize lifters, meanonly
    return local lifters = r(mean)
    quietly summarize rows, meanonly
    return local rows = r(mean)
    quietly summarize pre_mean, meanonly
    return local premean = r(mean)
    restore
end

* standard row labels of an event-study column
global ES_LABELS `""Meet 0, first in the new regime" "" "Meet +1, next observed meet" "" "Meet +2" "" "Meet +3" "" "Placebo, meet −2" "" "Placebo, meet −3" "" "Placebo, meet −4" "" "Average total effect" "" "Effects, joint p-value" "Placebos, joint p-value" "Switchers at meet 0""'

* es_body ncols: writes the 19 standard rows from locals col1_1..colK_19 set by the caller (globals C<k>_<i>)
capture program drop es_body
program define es_body
    args ncols
    local i = 0
    foreach lab of global ES_LABELS {
        local ++i
        if inlist(`i', 15, 16) continue
        if `i' == 17 tb_mark space
        local args `""`lab'""'
        forvalues k = 1/`ncols' {
            local args `"`args' "${C`k'_`i'}""'
        }
        tb_row `args'
    }
end

* es_body_short ncols: the rows of es_body for meets 0 and +1, the placebos, the joint tests and the switchers
capture program drop es_body_short
program define es_body_short
    args ncols
    local i = 0
    foreach lab of global ES_LABELS {
        local ++i
        if inrange(`i', 5, 8) | inlist(`i', 15, 16) continue
        if `i' == 17 tb_mark space
        local args `""`lab'""'
        forvalues k = 1/`ncols' {
            local args `"`args' "${C`k'_`i'}""'
        }
        tb_row `args'
    }
end

* es_store k: copies r(c1)..r(c19) of dcdh_cells into globals C<k>_1..C<k>_19 and extras
capture program drop es_store
program define es_store
    args k
    forvalues i = 1/19 {
        global C`k'_`i' `"`r(c`i')'"'
    }
    global NSW`k' `r(nsw)'
    global LIF`k' `r(lifters)'
    global ROWS`k' `r(rows)'
    global PRE`k' `r(premean)'
end

* csvval file keyvar keyval var: returns r(v), the value of var in the row where keyvar == keyval
capture program drop csvval
program define csvval, rclass
    args file keyvar keyval var
    preserve
    quietly import delimited using "`file'", clear varnames(1) case(preserve) stringcols(1)
    quietly summarize `var' if `keyvar' == "`keyval'", meanonly
    return scalar v = r(mean)
    restore
end
