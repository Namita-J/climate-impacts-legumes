# climate-impacts-legumes

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25322497.svg)](https://doi.org/10.5281/zenodo.25322497)

Reproducible analysis for Chapter 1 of my PhD thesis: a systematic meta-analysis of crop model projections for grain legumes in Africa, with maize as a benchmark.

> Joshi, N., van Loon, M.P., Descheemaeker, K., Ramirez-Villegas, J., Rosenstock, T., Steward, P. *Climate Change Impacts on Legume Yield in Africa: A Meta-Analysis of Crop Model Projections.* In review.

The evidence base is 658 crop model runs from 35 studies, covering 10 legume species in 22 African countries. Each record is one model run: crop, site, climate scenario, time horizon, adaptation practice and projected yield change.

**Code (archived):** Joshi, N., van Loon, M.P., Descheemaeker, K., Ramirez-Villegas, J., Rosenstock, T., Steward, P. (2026). *climate-impacts-legumes* (all versions). Zenodo. https://doi.org/10.5281/zenodo.25322497 (v1.0.0: https://doi.org/10.5281/zenodo.25322498). Licence: MIT (see `LICENSE`); citation details in `CITATION.cff`.

**Dataset (archived):** Joshi, N. (2026). *Projected Climate Impacts on Crop Yields in Africa.* Harvard Dataverse. https://doi.org/10.7910/DVN/SELOFD

## Repository layout

```
data/        input data read by the scripts (see data/README.md)
scripts/     the analysis, numbered in the order it runs
outputs/     figures and tables written by the scripts
explorer/    builds the interactive yield projections explorer
reports/     source of the 2025 exploratory HTML reports
*.html       published pages (served by GitHub Pages, keep at the root)
```

## Running the analysis

Open `climate-impacts-legumes.Rproj` (R 4.4.1) and run the scripts from the project root. Each script sources `scripts/00_setup.R`, which holds the file paths, crop lists and shared settings, and each lists what it reads and writes in its header.

| Script | What it does | Paper |
|---|---|---|
| `01_openalex_search.R` | Cross-checks the literature search with the OpenAlex API | Methods 2.1 |
| `02_climate_deltas.R` | Recomputes ΔT and ΔP at each site from NEX-GDDP-CMIP6 (needs the rasters, see below) | Methods 2.2 |
| `03_gamm.R` | Fits the GAMM; model table, country random effects and diagnostics | Table 1, Fig. 4, Supp. S2, Supp. Table 4 |
| `04_study_summary.R` | Study map, crops modelled, practices tested, CO₂ study counts | Fig. 1, Results 3.1 |
| `05_response_curves.R` | Bootstrapped yield response to ΔT and ΔP, legumes and maize | Figs. 2 and 3, Supp. S3.2 |
| `06_adaptation_benefit.R` | Yield benefit of each adaptation strategy from paired runs | Fig. 5 |
| `07_protein_yield.R` | Change in yield and digestible protein yield (t/ha) | Fig. 6, Supp. S3 |

Scripts 03 to 07 run from the files in `data/` alone. Script 01 queries OpenAlex. Script 02 needs the NEX-GDDP-CMIP6 ensemble rasters (about 150 MB, not in the repository): set `Sys.setenv(NEXGDDP_DIR = "<folder>")` before running it.

All bootstraps use 1,000 replicates (500 for the protein summaries) with a fixed seed, so the outputs are the same on every run.

## Published pages

- Legumes report (2025): https://namita-j.github.io/climate-impacts-legumes/Yield-projections_legumes.html
- Other crops report (2025): https://namita-j.github.io/climate-impacts-legumes/Yield-projections_other-crops.html
- Yield projections explorer: https://namita-j.github.io/climate-impacts-legumes/Yield-projections_explorer.html

The explorer is rebuilt with:

```
Rscript explorer/africa_outline.R africa.geojson
python explorer/build_explorer.py data/yield_projections_nexgddp_ensemble.xlsx africa.geojson data.json explorer/template.html Yield-projections_explorer.html
```

The two 2025 reports are kept as published. Their source is in `reports/` and reads an earlier version of the data, so it is a record rather than part of the current analysis.
