# STATS 506 Final Project — Partisan polarization in institutional confidence (GSS 2014–2024)

Run from this folder, in order (R 4.4):

1. `Rscript R/01_clean.R` — pulls GSS waves 2014–2024 from `gssr`, recodes, writes `data/gss_clean.rds`
2. `Rscript R/02_models.R` — survey-weighted logit/ordinal models, marginal effects, sensitivity checks → `output/results.rds` (~15 min)
3. `Rscript R/03_figures.R` — figures (`output/figures/`) and tables (`output/tables/tables.rds`)
4. `quarto render report/report.qmd --to typst` — builds `report/report.pdf`

Packages: `gssr` (install from https://kjhealy.r-universe.dev), `haven`, `dplyr`, `tidyr`, `survey`, `marginaleffects`, `ggplot2`, `knitr`.
