********************************************************************
* FIGURE 1 — Rate ratios of decayed teeth by number of accumulated
* vulnerabilities (Jeopardy Index) and survey year
*
* Model: multilevel negative binomial, Jeopardy x year interaction,
* random intercept for municipality-year, adjusted for age and
* municipal income (same model as section 4 of analyses.do).
*
* Output:
*   figure1_estimates.csv  RR and 95% CI for 1, 2, 3 vs 0, by year
*   Figure1.tif            figure (300 dpi)
*
* Expected values (manuscript): 1 vs 0 in 2003 = 1.08 (1.00-1.16);
* 3 vs 0 in 2003 = 1.32 (1.21-1.44); 2010 = 1.92 (1.60-2.31);
* 2023 = 2.24 (1.85-2.70); 1 vs 0 in 2023 = 1.52 (1.30-1.79).
********************************************************************

clear all
set more off
version 14

* Working folder (same as analyses.do)
cd "C:\Users\fercu\Documents\Documentos\UNIP\Areas de concentração na UNIP e no SUCUPIRA\Projeto - Desigualdades em saúde bucal e avaliação de políticas públicas no Brasil\Artigo 1 - SB Brasil\Artigo 1"
use "sbbrasil_harmonizado_2003_2010_2023.dta", clear

* rdpc_dec: municipal income in units of 10 percentile points
* (created in section 0 of analyses.do; recreated here if absent)
capture confirm variable rdpc_dec
if _rc gen rdpc_dec = rdpc_percentil * 10

*------------------------------------------------------------------*
* 1. Model
*------------------------------------------------------------------*
menbreg dentes_cariados i.jeopardy##i.ano c.idade c.rdpc_dec ///
    if amostra_modelo == 1 || mun_ano:, irr
testparm i.jeopardy#i.ano
local p_int = r(p)

*------------------------------------------------------------------*
* 2. Year-specific RRs (lincom gives the log RR and its SE)
*------------------------------------------------------------------*
tempname h
tempfile est
postfile `h' ano jeopardy rr lb ub using `est'

foreach a in 2003 2010 2023 {
    post `h' (`a') (0) (1) (.) (.)
    forvalues j = 1/3 {
        if `a' == 2003 lincom `j'.jeopardy
        else           lincom `j'.jeopardy + `j'.jeopardy#`a'.ano
        local b  = r(estimate)
        local se = r(se)
        post `h' (`a') (`j') (exp(`b')) ///
            (exp(`b' - invnormal(0.975)*`se')) ///
            (exp(`b' + invnormal(0.975)*`se'))
    }
}
postclose `h'

use `est', clear
format rr lb ub %4.2f
list, sepby(ano) noobs
export delimited using "figure1_estimates.csv", replace

*------------------------------------------------------------------*
* 3. Figure
*------------------------------------------------------------------*
* Small horizontal offset so the 3 years do not overlap
gen x = jeopardy + cond(ano == 2003, -0.12, cond(ano == 2023, 0.12, 0))

* Year label next to the last point of each line
gen lab = string(ano) if jeopardy == 3

graph set window fontface "Times New Roman"

twoway ///
    (rcap lb ub x if ano == 2003, lcolor("38 120 214") msize(zero)) ///
    (rcap lb ub x if ano == 2010, lcolor("235 105 50") msize(zero)) ///
    (rcap lb ub x if ano == 2023, lcolor("20 170 120") msize(zero)) ///
    (connected rr x if ano == 2003, lcolor("38 120 214") lwidth(medthick) ///
        msymbol(O) mcolor("38 120 214") mlabel(lab) mlabcolor(black) mlabposition(3)) ///
    (connected rr x if ano == 2010, lcolor("235 105 50") lwidth(medthick) ///
        msymbol(S) mcolor("235 105 50") mlabel(lab) mlabcolor(black) mlabposition(3)) ///
    (connected rr x if ano == 2023, lcolor("20 170 120") lwidth(medthick) ///
        msymbol(T) mcolor("20 170 120") mlabel(lab) mlabcolor(black) mlabposition(3)) ///
    , yscale(log range(0.95 2.7)) ///
      ylabel(1 "1.00" 1.25 "1.25" 1.5 "1.50" 2 "2.00" 2.5 "2.50", angle(0) grid) ///
      yline(1, lpattern(dash) lcolor(gs12)) ///
      xscale(range(-0.3 3.5)) xlabel(0 1 2 3) ///
      ytitle("Rate ratio of decayed teeth (95% CI)") ///
      xtitle("Number of accumulated vulnerabilities") ///
      legend(order(4 "2003" 5 "2010" 6 "2023") title("Survey year", size(medsmall)) ///
             ring(0) position(11) cols(1) region(lcolor(none))) ///
      graphregion(color(white)) plotregion(color(white)) ///
      note("") name(figure1, replace)

graph export "Figure1.tif", replace width(2160)

display "P for Jeopardy x year interaction = " %6.4f `p_int'
