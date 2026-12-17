# Data

All files are one row per crop model run unless stated. Variable definitions are in `metadata.xlsx`. The archived, citable copy of the dataset is on Harvard Dataverse: https://doi.org/10.7910/DVN/SELOFD

| File | What it is | Read by |
|---|---|---|
| `yield_projections_nexgddp_yearly_baseline.xlsx` | Main analysis file. Yield change per run with NEX-GDDP-CMIP6 climate deltas (`temp_change_nextgddp`, °C; `precip_change_nextgddp`, %) between each study's own baseline year and its future 20-year window. | `02`, `03`, `04`, `05`, `06` |
| `yield_projections_nexgddp_ensemble.xlsx` | The same runs with ensemble-mean deltas. | `04` (map, crop and practice counts), explorer |
| `yield_projections_local_deltas.xlsx` | Earlier version holding the absolute baseline and projected yields (t/ha). | `07` (protein) |
| `extraction_workbook.xlsx` | The original extraction workbook: reference list, metadata, screening record. | none (record) |
| `metadata.xlsx` | Variable names and definitions. | none (documentation) |
| `references.xlsx` | Reference list of the included studies. | none (documentation) |
| `search/` | OpenAlex search terms and hits. | written by `01` |

## Notes on the data

- **Climate deltas.** `02_climate_deltas.R` reproduces the stored deltas exactly for 3,213 of the 3,214 runs it can recompute (one maize run differs by 1.1 °C). 59 legume runs (studies 18, 80 and 81) and 64 maize runs carry stored deltas that the script does not recompute.
- **Country names.** Egypt appears both as `Egypt` and `Eygpt`, so the GAMM treats it as two countries (18 instead of 17). Left unchanged here because the published model results use the data as is.
- Three versions of the run table are used because the analyses were built at different stages. Bringing them onto one file would change some reported values, so it is left for the next revision of the paper.
