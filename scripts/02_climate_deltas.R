# Recomputes the climate change at every study site from the NASA
# NEX-GDDP-CMIP6 ensemble (Methods 2.2): annual mean temperature change (dT, C)
# and total annual precipitation change (dP, %) between each study's own
# baseline year and its future 20-year window. Older scenarios are mapped to
# their nearest SSP.
# Reads:  data/yield_projections_nexgddp_yearly_baseline.xlsx (sites, scenarios, years)
#         NEX-GDDP-CMIP6 ensemble rasters (not in the repository, ~150 MB):
#           <NEXGDDP_DIR>/hist/Year_means/ensemble_mean_TAVG_<year>.tif, ensemble_sum_PTOT_<year>.tif
#           <NEXGDDP_DIR>/future/<ssp>_ENSEMBLEmean_<window>_{TAVG-mean,PTOT-sum}_mean*.tif
# Writes: outputs/tables/climate_deltas_recomputed.csv
#
# Set the raster folder before running, e.g. in R:
#   Sys.setenv(NEXGDDP_DIR = "path/to/nextgddp_data")
# The analysis file already holds the deltas used in the paper
# (temp_change_nextgddp, precip_change_nextgddp); this script lets anyone
# check them, and reports how closely the recomputed values agree.

source("scripts/00_setup.R")
suppressPackageStartupMessages(library(terra))

clim_dir <- Sys.getenv("NEXGDDP_DIR", "data/nexgddp")
if (!dir.exists(clim_dir)) stop("NEX-GDDP rasters not found in '", clim_dir, "'. Set NEXGDDP_DIR.")
fut_dir <- file.path(clim_dir, "future")
BASE_YEAR_ENSEMBLE_DIR <- file.path(clim_dir, "hist", "Year_means")

# --- Load coordinates and baseline/future info ---
df <- read_excel(DATA_MAIN, sheet = "Sheet1") %>%
  mutate(row_index = row_number())

pts <- vect(df, geom = c("longitude", "latitude"), crs = "EPSG:4326")

# --- Prepare dataframe with SSPs and time windows ---
df_todo <- df %>%
  mutate(
    ssp = case_when( # ... ssp assignments ...
      `Climate scenario` %in% c("RCP2.6", "SSP126") ~ "ssp126",
      `Climate scenario` %in% c("RCP4.5", "SSP245") ~ "ssp245",
      `Climate scenario` %in% c("RCP6.0", "SSP370") ~ "ssp370",
      `Climate scenario` %in% c("RCP8.5", "SSP585") ~ "ssp585",
      `Climate scenario` %in% c("B1", "A1B1") ~ "ssp126",
      `Climate scenario` == "B2" ~ "ssp245",
      `Climate scenario` == "A1B" ~ "ssp370",
      `Climate scenario` == "A2" ~ "ssp585",
      TRUE ~ NA_character_
    ),
    base_year = floor(`Baseline_Mid-point`), 
    fut_win = case_when( # ... fut_win assignments (unchanged) ...
      between(`Future_Mid-point`, 2021, 2040) ~ "2021-2040",
      between(`Future_Mid-point`, 2041, 2060) ~ "2041-2060",
      between(`Future_Mid-point`, 2061, 2080) ~ "2061-2080",
      between(`Future_Mid-point`, 2081, 2100) ~ "2081-2100",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ssp), !is.na(fut_win), base_year >= 1975, base_year <= 2014) 

df_todo$temp_change_nextgddp <- NA_real_
df_todo$precip_change_nextgddp <- NA_real_

# --- Loop through unique SSP × Baseline_Year × Future combinations ---
for (cmb in split(df_todo, list(df_todo$ssp, df_todo$base_year, df_todo$fut_win), drop = TRUE)) {
  
  ssp_id <- as.character(cmb$ssp[1])
  base_yr <- as.integer(cmb$base_year[1]) 
  fut_win <- as.character(cmb$fut_win[1]) # This is "2021-2040", "2041-2060", etc.
  
  message("\n🔍 Processing: ", ssp_id, " | Base Year: ", base_yr, " | Fut: ", fut_win)
  
  # ---- Load HISTORICAL BASELINE YEAR ensemble means (CORRECTED DIR, SAME PATTERN) ----
  base_tavg_file <- list.files(
    BASE_YEAR_ENSEMBLE_DIR,
    pattern = paste0("ensemble_mean_TAVG_", base_yr, "\\.tif$"),
    full.names = TRUE
  )
  base_ptot_file <- list.files(
    BASE_YEAR_ENSEMBLE_DIR,
    pattern = paste0("ensemble_sum_PTOT_", base_yr, "\\.tif$"),
    full.names = TRUE
  )
  
  # ---- Load FUTURE 20-year ensemble means (CORRECTED PATTERN) ----
  # Pattern now expects: sspXXX_ENSEMBLEmean_20XX-20XX_TAVG...
  # We use fut_win (hyphenated) directly in the search pattern.
  
  fut_tavg_file <- list.files(
    fut_dir,
    pattern = paste0(ssp_id, "_ENSEMBLEmean_", fut_win, ".*TAVG-mean_mean"),
    full.names = TRUE
  )
  fut_ptot_file <- list.files(
    fut_dir,
    pattern = paste0(ssp_id, "_ENSEMBLEmean_", fut_win, ".*PTOT-sum_mean"),
    full.names = TRUE
  )
  
  message("  Found baseline TAVG: ", length(base_tavg_file),
          " | PTOT: ", length(base_ptot_file),
          " | future TAVG: ", length(fut_tavg_file),
          " | PTOT: ", length(fut_ptot_file))
  
  if (!length(base_tavg_file) | !length(base_ptot_file) | !length(fut_tavg_file) | !length(fut_ptot_file)) {
    message("⚠️ Missing files for ", ssp_id, " | Base Year ", base_yr, " → Fut ", fut_win)
    next
  }
  
  # ---- Prepare point subset ----
  pts_cmb <- pts[as.integer(cmb$row_index), , drop = FALSE]
  
  # ---- Load rasters ----
  base_tavg <- rast(base_tavg_file)
  base_ptot <- rast(base_ptot_file)
  fut_tavg <- rast(fut_tavg_file)
  fut_ptot <- rast(fut_ptot_file)
  
  # ---- Extract values ----
  base_tavg_vals <- terra::extract(base_tavg, pts_cmb)[, -1]
  base_ptot_vals <- terra::extract(base_ptot, pts_cmb)[, -1]
  fut_tavg_vals  <- terra::extract(fut_tavg,  pts_cmb)[, -1]
  fut_ptot_vals  <- terra::extract(fut_ptot,  pts_cmb)[, -1]
  
  # ---- Compute ensemble means ----
  base_tavg_mean <- base_tavg_vals 
  base_ptot_mean <- base_ptot_vals
  
  # Future is still a 20-year ensemble stack, so rowMeans is kept
  if (is.null(dim(fut_tavg_vals))) fut_tavg_mean <- fut_tavg_vals
  else fut_tavg_mean <- rowMeans(fut_tavg_vals, na.rm = TRUE)
  
  if (is.null(dim(fut_ptot_vals))) fut_ptot_mean <- fut_ptot_vals
  else fut_ptot_mean <- rowMeans(fut_ptot_vals, na.rm = TRUE)
  
  # ---- Compute ΔT (°C) and ΔP (%) ----
  temp_delta <- fut_tavg_mean - base_tavg_mean
  precip_delta <- ifelse(
    base_ptot_mean == 0, 0,
    ((fut_ptot_mean - base_ptot_mean) / base_ptot_mean) * 100
  )
  
  # ---- Store results ----
  idx <- df_todo$row_index %in% cmb$row_index
  df_todo$temp_change_nextgddp[idx] <- temp_delta
  df_todo$precip_change_nextgddp[idx] <- precip_delta
}

# ---- Save and compare with the values stored in the analysis file ----
out <- df %>%
  select(row_index, ref_no = `Ref No`, crop = Crop,
         stored_dT = temp_change_nextgddp, stored_dP = precip_change_nextgddp) %>%
  left_join(df_todo %>% select(row_index, recomputed_dT = temp_change_nextgddp,
                               recomputed_dP = precip_change_nextgddp), by = "row_index")
readr::write_csv(out, file.path(TABLE_DIR, "climate_deltas_recomputed.csv"))

both <- out %>% filter(!is.na(stored_dT), !is.na(recomputed_dT))
cat("Rows with both stored and recomputed dT:", nrow(both), "\n")
cat("Max absolute difference dT (C):", signif(max(abs(both$stored_dT - both$recomputed_dT)), 3), "\n")
cat("Max absolute difference dP (%):",
    signif(max(abs(both$stored_dP - both$recomputed_dP), na.rm = TRUE), 3), "\n")
