# Two Decades of Intersectional Inequalities in Untreated Caries among Brazilian Adolescents

Analysis code for the article:

> Batista ACB, Galiza TCO, Ferrarezi GL, Malateaux G, Mesquita AMM, Soares FC. Two decades of intersectional inequalities in untreated caries among Brazilian adolescents. *Submitted to the Journal of Dental Research.*

## Before you start

This code uses the harmonized SB Brasil 2003–2010–2023 database, created with the harmonization code available at:
https://github.com/GPESB/sbbrasil-harmonization (DOI: https://doi.org/10.5281/zenodo.24694232)

Run that code first to obtain `sbbrasil_harmonizado_2003_2010_2023.dta`.

## Files

| File | Description |
|---|---|
| `code/analyses.do` | Descriptive estimates, multilevel models, Jeopardy Index, SII/RII, RERI, and sensitivity analyses (Tables 1–4, Appendix Tables 3–5, Appendix Figure 2) |
| `code/figure1.do` | Estimates the rate ratios shown in Figure 1 (Jeopardy × year model), saves them to `figure1_estimates.csv`, and draws the figure |

## How to run

1. Create the harmonized database (see "Before you start").
2. In `code/analyses.do`, set the working folder (`cd`) to the folder containing the harmonized database.
3. Run the do-file in Stata (version 14 or later).

## License

MIT License (see `LICENSE`).

## Contact

Fernanda Cunha Soares — Fernanda.soares48@docente.unip.br
