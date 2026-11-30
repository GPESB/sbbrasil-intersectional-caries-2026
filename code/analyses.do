********************************************************************
* SB BRASIL 2003 x 2010 x 2023 — ANALYSES
* Intersectional inequalities in untreated caries (15-19 years)
*
* Database: sbbrasil_harmonizado_2003_2010_2023.dta
*
* Strategy:
*  - Descriptives (Table 1 and Appendix Table 3): estimates WITHIN each year,
*    accounting for the design of each survey (2010/2023 with weights; 2003
*    strata and clusters only).
*  - Main models (Tables 2 and 3, Figure 1): multilevel models with a
*    random intercept for municipality-year (mun_ano), data from the three
*    surveys stacked, unweighted (2003 has no weights and the 2010/2023
*    weights cannot be decomposed by level).
*  - Sensitivity: svy models by year (with weights in 2010/2023),
*    without probable duplicates and with total caries (codes 1+2).
*  - SII/RII (Table 4): income ridit in MW, calculated within each year.
*  - Fluoridation NOT included (decision of the harmonisation plan).
********************************************************************

clear all
set more off
version 14

* Working folder: the database, the log and the figures are stored here.
* (cd applies to the whole session, even when running only parts of the do-file)
cd "file path"
use "sbbrasil_harmonizado_2003_2010_2023.dta", clear

capture log close
log using "log_analises.smcl", replace


********************************************************************
* 0. PREPARATION
********************************************************************

*------------------------------------------------------------------*
* 0.1 Weight for estimates WITHIN each year
*
* 2003: weight = 1 (unweighted sample).
* 2010/2023: sampling weight normalised to sum to the year's n.
* Normalisation does not change any within-year estimate; it only
* prevents 2010/2023 from "weighing" millions and 2003 from weighing
* 16 thousand in between-year tests. Strata and PSUs are unique by year, so the
* variance for each year uses only its own PSUs.
*
* WARNING: use peso_desc only for estimates by year (over(ano) or
* if ano==...). Do not use it for estimates that pool years.
*------------------------------------------------------------------*
bysort ano: egen double soma_peso = total(peso)
bysort ano: gen double n_ano = _N
gen double peso_desc = cond(ano == 2003, 1, peso * n_ano / soma_peso)
drop soma_peso n_ano
label variable peso_desc "Weight for descriptives by year (2003=1; 2010/2023 normalised)"

svyset upa [pweight = peso_desc], strata(estrato) singleunit(centered)

*------------------------------------------------------------------*
* 0.2 Municipal context in tenths of percentile
* (RR/OR per 10-percentile-point increase in the municipality's position)
*------------------------------------------------------------------*
gen double rdpc_dec = rdpc_percentil * 10
label variable rdpc_dec "Municipality's position in per capita income (tenths of percentile, 0-10)"

*------------------------------------------------------------------*
* 0.3 Income ridit (for SII/RII)
*
* Relative position in the income distribution of EACH year, using the
* 4 harmonised categories (the only ones comparable with 2010):
* ridit = cumulative (weighted) proportion of the HIGHER-income categories
* + half the proportion of the category itself.
* 0 = top of income; 1 = bottom of income.
* Thus, RII > 1 and SII > 0 = more disease among the poorest.
*------------------------------------------------------------------*
gen double ridit = .
foreach a in 2003 2010 2023 {
    quietly summarize peso_desc if ano == `a' & !missing(renda_sm_cat), meanonly
    local total = r(sum)
    local acum = 0
    forvalues k = 4(-1)1 {
        quietly summarize peso_desc if ano == `a' & renda_sm_cat == `k', meanonly
        local p = r(sum) / `total'
        quietly replace ridit = `acum' + `p'/2 if ano == `a' & renda_sm_cat == `k'
        local acum = `acum' + `p'
    }
}
label variable ridit "Income ridit (0 = highest income; 1 = lowest income)"
table renda_sm_cat ano, contents(mean ridit)


********************************************************************
* 1. TABLE 1 — CHARACTERISTICS BY YEAR
* n (unweighted) and weighted % with 95% CI
********************************************************************

* Absolute n
foreach v in sexo racacor renda_sm_cat necessidade_complexa {
    tab `v' ano, missing
}

* Weighted % by year (with Rao-Scott test between years)
svy: tab sexo ano, col percent ci
svy: tab racacor ano, col percent ci
svy: tab renda_sm_cat ano, col percent ci
svy: tab necessidade_complexa ano, col percent ci

* Means (95% CI) by year
svy: mean idade, over(ano)
svy: mean dentes_cariados, over(ano)
* Test of difference between years for means
svy: regress dentes_cariados i.ano
testparm i.ano
svy: regress idade i.ano
testparm i.ano

* Weighted standard deviation (for the mean (SD) format)
foreach a in 2003 2010 2023 {
    display as text _n "Year `a'"
    summarize dentes_cariados [aweight = peso_desc] if ano == `a'
    summarize idade [aweight = peso_desc] if ano == `a'
}


********************************************************************
* 2. SUPPLEMENTARY TABLE 3 — INTERSECTIONAL GROUPS BY YEAR (complete cases)
********************************************************************

* n by group and year
tab grupo_interseccional ano if amostra_intersec == 1

* Mean (95% CI) decayed teeth
svy, subpop(amostra_intersec): mean dentes_cariados, ///
    over(ano grupo_interseccional)

* Prevalence (95% CI) of complex need
svy, subpop(amostra_intersec): proportion necessidade_complexa, ///
    over(ano grupo_interseccional)

* The same for the Jeopardy Index (descriptive data for Figure 1)
svy, subpop(amostra_intersec): mean dentes_cariados, over(ano jeopardy)
svy, subpop(amostra_intersec): proportion necessidade_complexa, ///
    over(ano jeopardy)


********************************************************************
* 3. TABLE 2 — DECAYED TEETH: MULTILEVEL NEGATIVE BINOMIAL
* Level 1: adolescent; level 2: municipality-year (mun_ano)
* Same sample (amostra_modelo) in the crude and adjusted models
********************************************************************

* Null model — between-municipality variance
menbreg dentes_cariados if amostra_modelo == 1 || mun_ano:
estimates store nb0

* Crude
menbreg dentes_cariados ib1.grupo_interseccional ///
    if amostra_modelo == 1 || mun_ano:, irr
estimates store nb_bruto

* Adjusted: age + year + municipal context
menbreg dentes_cariados ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
estimates store nb_ajust

* Group x year interaction: did inequalities change between 2003 and 2023?
menbreg dentes_cariados ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
estimates store nb_inter
testparm i.grupo_interseccional#i.ano
lrtest nb_inter nb_ajust

* RR of group vs reference WITHIN each year (from the interaction model)
forvalues g = 2/8 {
    display as text _n "Group `g' vs reference: 2003, 2010, 2023"
    lincom `g'.grupo_interseccional, irr
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2010.ano, irr
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2023.ano, irr
}

* Adjusted means by group and year (supplementary graph)
* WARNING: margins after multilevel models is SLOW in Stata 14 (it computes
* numerical derivatives for each observation). Here, only the means (nose);
* the 95% CIs of the RR are already in the lincom commands above.
margins grupo_interseccional#ano, predict(mu fixedonly) nose
marginsplot, noci xdimension(grupo_interseccional) ///
    title("Decayed teeth: adjusted mean by group and year") ///
    ytitle("Adjusted mean") xlabel(, angle(45))
graph export "fig_grupos_ano.png", replace width(2000)


********************************************************************
* 4. TABLE 3 — COMPLEX NEED: MULTILEVEL LOGISTIC
********************************************************************

melogit necessidade_complexa if amostra_modelo == 1 || mun_ano:
estimates store lg0
estat icc

melogit necessidade_complexa ib1.grupo_interseccional ///
    if amostra_modelo == 1 || mun_ano:, or
estimates store lg_bruto

melogit necessidade_complexa ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
estimates store lg_ajust

melogit necessidade_complexa ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
estimates store lg_inter
testparm i.grupo_interseccional#i.ano
lrtest lg_inter lg_ajust

melogit necessidade_complexa ib1.grupo_interseccional##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or

forvalues g = 2/8 {
    display as result _n "===== Group `g' vs reference: 2003, 2010, 2023 ====="
    lincom `g'.grupo_interseccional, or
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2010.ano, or
    lincom `g'.grupo_interseccional + `g'.grupo_interseccional#2023.ano, or
}

*--- 2. Jeopardy x year (decayed teeth): RR for 1, 2 and 3 vulnerabilities vs 0, by year
menbreg dentes_cariados i.jeopardy##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr

forvalues j = 1/3 {
    display as result _n "===== `j' vulnerability(ies) vs 0: 2003, 2010, 2023 ====="
    lincom `j'.jeopardy, irr
    lincom `j'.jeopardy + `j'.jeopardy#2010.ano, irr
    lincom `j'.jeopardy + `j'.jeopardy#2023.ano, irr
}


********************************************************************
* 5. JEOPARDY INDEX — SEPARATE MODELS + FIGURE 1
* (never in the same model as grupo_interseccional)
********************************************************************

* Categorical form
menbreg dentes_cariados i.jeopardy c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
estimates store jp_cat

* Linear form (trend per additional vulnerability)
menbreg dentes_cariados c.jeopardy c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
estimates store jp_lin

* Is the linear form sufficient? (p > 0.05 suggests it is)
lrtest jp_cat jp_lin

* FIGURE 1 — adjusted mean decayed teeth by number of vulnerabilities
estimates restore jp_cat
* With 95% CI (only 4 means; may take a few minutes — Stata
* shows nothing while computing)
margins jeopardy, predict(mu fixedonly)
marginsplot, recast(connected) ///
    title("") ytitle("Adjusted mean number of decayed teeth") ///
    xtitle("Number of accumulated vulnerabilities") ///
    xlabel(0 "0" 1 "1" 2 "2" 3 "3")
graph export "figura1_jeopardy.png", replace width(2000)

* Figure 1 by year (did the gradient change?) — basis for Figure 1 of the main text
menbreg dentes_cariados i.jeopardy##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
testparm i.jeopardy#i.ano
margins jeopardy#ano, predict(mu fixedonly) nose
marginsplot, noci recast(connected) xdimension(jeopardy) ///
    ytitle("Adjusted mean number of decayed teeth") ///
    xtitle("Number of accumulated vulnerabilities")
graph export "figura1_jeopardy_ano.png", replace width(2000)

* Complex need
melogit necessidade_complexa i.jeopardy c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or
melogit necessidade_complexa c.jeopardy c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, or


********************************************************************
* 6. TABLE 4 — SII AND RII BY YEAR
*
* Decayed teeth: negative binomial with ridit -> RII = exp(b);
*   SII = predicted mean at ridit=1 minus at ridit=0 (teeth).
* Complex need: Poisson with robust variance (via svy) ->
*   RII as prevalence ratio; SII in percentage points.
* Each year with its own design.
********************************************************************

foreach a in 2003 2010 2023 {

    display as result _n "================ SII/RII — `a' ================"

    * --- Decayed teeth
    svy, subpop(if ano == `a' & !missing(ridit, dentes_cariados)): ///
        nbreg dentes_cariados c.ridit, irr
    margins, at(ridit = (0 1)) post
    lincom _b[2._at] - _b[1._at]            // SII (number of teeth)

    svy, subpop(if ano == `a' & !missing(ridit, dentes_cariados)): ///
        nbreg dentes_cariados c.ridit, irr     // RII = IRR of ridit

    * --- Complex need
    svy, subpop(if ano == `a' & !missing(ridit, necessidade_complexa)): ///
        poisson necessidade_complexa c.ridit, irr
    margins, at(ridit = (0 1)) post
    lincom _b[2._at] - _b[1._at]            // SII (proportion)

    svy, subpop(if ano == `a' & !missing(ridit, necessidade_complexa)): ///
        poisson necessidade_complexa c.ridit, irr   // RII (prevalence ratio)
}

* Change in RII over time (formal test; unweighted, multilevel)
menbreg dentes_cariados c.ridit##i.ano c.idade ///
    if !missing(ridit, dentes_cariados) || mun_ano:, irr
testparm c.ridit#i.ano


********************************************************************
* 7. SENSITIVITY ANALYSES
********************************************************************

* 7.1 Models with sampling design, year by year (2010/2023 with weights)
foreach a in 2003 2010 2023 {
    display as result _n "======== svy nbreg — `a' ========"
    svy, subpop(if ano == `a' & amostra_modelo == 1): ///
        nbreg dentes_cariados ib1.grupo_interseccional c.idade c.rdpc_dec, irr
    svy, subpop(if ano == `a' & amostra_modelo == 1): ///
        logistic necessidade_complexa ib1.grupo_interseccional c.idade c.rdpc_dec
}

* 7.2 Without probable duplicates
menbreg dentes_cariados ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 & dup_suspeito == 0 || mun_ano:, irr
melogit necessidade_complexa ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 & dup_suspeito == 0 || mun_ano:, or

* 7.3 Total caries (decayed + restored with caries)
menbreg dentes_cariados_total ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr

* 7.4 Who was left out because of missing income (2023) — for the limitations
svy, subpop(if ano == 2023 & exame_valido == 1): ///
    mean dentes_cariados, over(renda_faltante)
svy, subpop(if ano == 2023 & exame_valido == 1): ///
    proportion necessidade_complexa, over(renda_faltante)


********************************************************************
* 8. SUMMARY OF MAIN MODELS
********************************************************************
* (full 95% CIs are in the output of each model above)
estimates table nb_bruto nb_ajust, eform b(%9.2f) p(%9.3f) stats(N ll)
estimates table lg_bruto lg_ajust, eform b(%9.2f) p(%9.3f) stats(N ll)


********************************************************************
* 9. SUPPLEMENTARY TABLE 4 - Interaction on the additive scale
********************************************************************
menbreg dentes_cariados ib1.grupo_interseccional c.idade i.ano c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr

* RERI race x income among MALES (ref.: White male >1 MW)
nlcom (RERI_homens: exp(_b[dentes_cariados:4.grupo_interseccional]) ///
                  - exp(_b[dentes_cariados:3.grupo_interseccional]) ///
                  - exp(_b[dentes_cariados:2.grupo_interseccional]) + 1)

* RERI race x income among FEMALES (ref.: White female >1 MW)
nlcom (RERI_mulheres: exp(_b[dentes_cariados:8.grupo_interseccional] - _b[dentes_cariados:5.grupo_interseccional]) ///
                    - exp(_b[dentes_cariados:7.grupo_interseccional] - _b[dentes_cariados:5.grupo_interseccional]) ///
                    - exp(_b[dentes_cariados:6.grupo_interseccional] - _b[dentes_cariados:5.grupo_interseccional]) + 1)
log close
