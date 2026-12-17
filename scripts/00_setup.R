# Shared settings for every analysis script: packages, file paths, crop lists
# and the helpers that more than one figure uses. Each script sources this
# first, so a path or a crop list is changed in one place only.
#
# Run all scripts from the project root (open climate-impacts-legumes.Rproj).

if (!file.exists("climate-impacts-legumes.Rproj")) {
  stop("Run this script from the project root: open climate-impacts-legumes.Rproj first.")
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(janitor)
  library(boot)
})

# ---- Input data (see data/README.md) ---------------------------------------
# Main analysis file: one row per crop model run, with NEX-GDDP-CMIP6 climate
# deltas against each study's own baseline year. Used for the GAMM and
# Figures 2, 3, 4 and 5.
DATA_MAIN     <- "data/yield_projections_nexgddp_yearly_baseline.xlsx"
# Same runs with ensemble-mean deltas. Used for the Figure 1 map and the
# online explorer.
DATA_ENSEMBLE <- "data/yield_projections_nexgddp_ensemble.xlsx"
# Earlier version that carries the absolute baseline and projected yields
# (t/ha) used for the protein analysis (Figure 6).
DATA_YIELDS   <- "data/yield_projections_local_deltas.xlsx"

# ---- Outputs ----------------------------------------------------------------
FIG_DIR   <- "outputs/figures"
TABLE_DIR <- "outputs/tables"
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)

# ---- Crop lists ---------------------------------------------------------------
LEGUMES <- c("Bambara", "Bush Bean", "Chickpea", "Climbing Bean", "Common Bean",
             "Cowpea", "Faba Bean", "Green grams", "Groundnut", "Soybean")
MAIZE   <- "Maize"

# ---- Analysis constants -------------------------------------------------------
# 3 x IQR outlier rule (Methods 2.3.1). 1.5 x IQR was tested and removed 7.1%
# of records, mostly real variation in maize.
IQR_MULT <- 3
# Bootstrap replicates for all confidence intervals.
N_BOOT   <- 1000
SEED     <- 123

# ---- Helpers ------------------------------------------------------------------
read_runs <- function(path) {
  read_excel(path, sheet = "Sheet1") |> clean_names()
}

# Adaptation and CO2 groups, coded the same way in every figure and the GAMM.
add_groups <- function(df) {
  df |>
    mutate(
      adaptation = factor(if_else(adaptation_type == "No", "No-adaptation", "Adaptation"),
                          levels = c("No-adaptation", "Adaptation")),
      co2_group  = if_else(co2 %in% "Yes", "With CO2 fertilization", "Without CO2 fertilization")
    )
}

# Drop values outside Q1 - k*IQR and Q3 + k*IQR within the groups already set
# with group_by().
drop_iqr_outliers <- function(df, var, k = IQR_MULT) {
  df |>
    mutate(.q1 = quantile({{ var }}, 0.25, na.rm = TRUE),
           .q3 = quantile({{ var }}, 0.75, na.rm = TRUE),
           .iqr = .q3 - .q1) |>
    filter({{ var }} >= .q1 - k * .iqr, {{ var }} <= .q3 + k * .iqr) |>
    select(-.q1, -.q3, -.iqr) |>
    ungroup()
}

ADAPT_COLOURS <- c("No-adaptation" = "#E4717A", "Adaptation" = "#5D99C6")
