# Trends in Intersectional Caries Inequalities among Brazilian Adolescents

Analysis code for the article:

> Batista ACB, Galiza TCO, Ferrarezi GL, Malateaux G, Mesquita AMM, Soares FC. Trends in intersectional caries inequalities among Brazilian adolescents. *Submitted to Community Dentistry and Oral Epidemiology.*

## Before you start

This code uses the harmonized SB Brasil 2003–2010–2023 database, created with the harmonization code available at:
https://github.com/GPESB/sbbrasil-harmonization (DOI: https://doi.org/10.5281/zenodo.24694232)

Run that code first to obtain `sbbrasil_harmonizado_2003_2010_2023.dta`.

## Files

| File | Description |
|---|---|
| `code/analyses.do` | Descriptive estimates, multilevel models, Jeopardy Index, SII/RII, RERI, and sensitivity analyses (Tables 1–4, Appendix Tables 3–5, Appendix Figure 2) |
| `code/figure1.do` | Estimates the rate ratios shown in Figure 1 (Jeopardy × year model), saves them to `figure1_estimates.csv`, and draws the figure |
| `code/sensitivity_analyses.do` | Additional sensitivity analyses: income cut-off harmonized across surveys, sampling-design variables as covariates, components of complex treatment need and a stricter outcome, MAIHDA, and multiple imputation of missing 2023 household income (added in v1.1) |

## How to run

1. Create the harmonized database (see "Before you start").
2. In each do-file, set the working folder (`cd`) to the folder containing the harmonized database.
3. Run `code/analyses.do` and `code/figure1.do` in Stata (version 14 or later).
4. Run `code/sensitivity_analyses.do` after `analyses.do`. The multiple imputation block (E) runs last and may take several hours.

## License

MIT License (see `LICENSE`).

## Contact

Fernanda Cunha Soares — fernanda.soares48@docente.unip.br
