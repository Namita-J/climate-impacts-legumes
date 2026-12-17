# Draws the yield response curves for legumes and maize against temperature
# change (Figure 2) and precipitation change (Figure 3): quadratic fits with
# 95% bands from a study-stratified bootstrap (Methods 2.3.1). Curves without
# CO2 fertilisation go to the Supplementary Information (S3.2).
# Reads:  data/yield_projections_nexgddp_yearly_baseline.xlsx
# Writes: outputs/figures/fig2_temperature_response.png
#         outputs/figures/fig3_precipitation_response.png
#         outputs/figures/figS_temperature_response_no_co2.png
#         outputs/figures/figS_precipitation_response_no_co2.png
#         outputs/tables/response_curve_fits.csv

source("scripts/00_setup.R")

runs <- read_runs(DATA_MAIN) |>
  mutate(crop_type = case_when(crop %in% LEGUMES ~ "Legumes", crop %in% MAIZE ~ "Maize")) |>
  filter(!is.na(crop_type)) |>
  add_groups() |>
  mutate(dp = as.numeric(climate_impacts_percent),
         dt = as.numeric(temp_change_nextgddp),
         dprecip = as.numeric(precip_change_nextgddp),
         study_id = factor(ref_no))

# Bootstrap a quadratic fit of yield change on x, with adaptation as an
# interaction, resampling within studies. Returns the curve and its 95% band.
bootstrap_curve <- function(subdat, x) {
  if (nrow(subdat) == 0) return(NULL)
  f <- as.formula(paste("dp ~ poly(", x, ", 2, raw = TRUE) * adaptation"))
  boot_fun <- function(d, i) coef(lm(f, data = d[i, ]))
  set.seed(SEED)
  boot_out <- boot(subdat, boot_fun, R = N_BOOT, strata = subdat$study_id)
  grid <- expand.grid(x = seq(min(subdat[[x]]), max(subdat[[x]]), length.out = 100),
                      adaptation = levels(subdat$adaptation))
  names(grid)[1] <- x
  X <- model.matrix(as.formula(paste("~ poly(", x, ", 2, raw = TRUE) * adaptation")), data = grid)
  pred <- X %*% t(boot_out$t)
  grid |>
    mutate(fit  = rowMeans(pred, na.rm = TRUE),
           lo95 = apply(pred, 1, quantile, probs = 0.025, na.rm = TRUE),
           hi95 = apply(pred, 1, quantile, probs = 0.975, na.rm = TRUE))
}

fit_all_groups <- function(dat, x) {
  dat |>
    group_by(crop_type, co2_group) |>
    nest() |>
    mutate(grid = map(data, bootstrap_curve, x = x)) |>
    select(crop_type, co2_group, grid) |>
    unnest(grid) |>
    ungroup()
}

count_labels <- function(dat) {
  dat |>
    count(crop_type, co2_group, adaptation) |>
    mutate(label = paste0(adaptation, " (n=", n, ")"))
}

# ---- Temperature (Figure 2) -------------------------------------------------------
temp_all <- runs |> filter(!is.na(dp), !is.na(dt))
temp_dat <- temp_all |> group_by(adaptation, crop_type, co2_group) |> drop_iqr_outliers(dp)
cat("Temperature analysis: ", nrow(temp_all), " records, ", nrow(temp_all) - nrow(temp_dat),
    " removed as outliers (", round(100 * (1 - nrow(temp_dat) / nrow(temp_all)), 1), "%), ",
    nrow(temp_dat), " kept\n", sep = "")
temp_grid <- fit_all_groups(temp_dat, "dt")

plot_temperature <- function(co2_panel) {
  labels <- count_labels(temp_dat) |> filter(co2_group == co2_panel) |>
    mutate(y = if_else(adaptation == "Adaptation", 55, 45))
  ggplot() +
    geom_point(data = filter(temp_all, co2_group == co2_panel),
               aes(dt, dp, color = adaptation), alpha = 0.35, size = 1.5) +
    geom_ribbon(data = filter(temp_grid, co2_group == co2_panel),
                aes(dt, ymin = lo95, ymax = hi95, fill = adaptation), alpha = 0.3) +
    geom_line(data = filter(temp_grid, co2_group == co2_panel),
              aes(dt, fit, color = adaptation), linewidth = 1.2) +
    geom_text(data = labels, aes(x = 2.5, y = y, label = label, color = adaptation),
              hjust = 0, fontface = "bold", size = 5) +
    scale_color_manual(values = ADAPT_COLOURS) +
    scale_fill_manual(values = ADAPT_COLOURS) +
    facet_wrap(~ crop_type) +
    labs(x = "Annual Mean Temperature Change (ΔT) °C", y = "Yield Change (%)") +
    scale_x_continuous(limits = c(0, 4.5), breaks = seq(0.5, 4.5, by = 1), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq(-60, 60, by = 30)) +
    coord_cartesian(ylim = c(-65, 65), expand = FALSE) +
    theme_bw(base_size = 14) +
    theme(legend.position = "none",
          strip.background = element_rect(fill = "grey85", color = "black"),
          strip.text = element_text(face = "bold", color = "black", size = 14),
          panel.spacing = unit(1, "lines"), panel.grid.minor = element_blank(),
          axis.text = element_text(size = 13),
          axis.title = element_text(size = 15, face = "bold"))
}
ggsave(file.path(FIG_DIR, "fig2_temperature_response.png"), plot_temperature("With CO2 fertilization"),
       width = 1078, height = 528, units = "px", dpi = 100)
ggsave(file.path(FIG_DIR, "figS_temperature_response_no_co2.png"), plot_temperature("Without CO2 fertilization"),
       width = 1078, height = 528, units = "px", dpi = 100)

# ---- Precipitation (Figure 3) -------------------------------------------------------
precip_dat <- runs |>
  filter(!is.na(dp), !is.na(dprecip)) |>
  group_by(adaptation, crop_type, co2_group) |>
  drop_iqr_outliers(dp)
# Bands wider than 80 percentage points sit where data are too sparse to say
# anything, so they are not drawn.
precip_grid <- fit_all_groups(precip_dat, "dprecip") |> filter(hi95 - lo95 <= 80)

PRECIP_COLOURS <- c("No-adaptation" = "orangered2", "Adaptation" = "turquoise4")
plot_precipitation <- function(co2_panel) {
  labels <- count_labels(precip_dat) |> filter(co2_group == co2_panel) |>
    mutate(y = if_else(adaptation == "Adaptation", 60, 52))
  ggplot() +
    geom_point(data = filter(precip_dat, co2_group == co2_panel),
               aes(dprecip, dp, color = adaptation), alpha = 0.35, size = 1.5) +
    geom_ribbon(data = filter(precip_grid, co2_group == co2_panel),
                aes(dprecip, ymin = lo95, ymax = hi95, fill = adaptation), alpha = 0.3) +
    geom_line(data = filter(precip_grid, co2_group == co2_panel),
              aes(dprecip, fit, color = adaptation), linewidth = 1.2) +
    geom_text(data = labels, aes(x = 20, y = y, label = label, color = adaptation),
              hjust = 0, fontface = "bold", size = 5) +
    scale_color_manual(values = PRECIP_COLOURS) +
    scale_fill_manual(values = PRECIP_COLOURS) +
    facet_wrap(~ crop_type) +
    labs(x = "Annual Mean Precipitation Change (ΔP) %", y = "Yield Change (%)") +
    scale_x_continuous(limits = c(-15, 50), breaks = seq(-10, 50, by = 10), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq(-60, 60, by = 30)) +
    coord_cartesian(ylim = c(-65, 65), expand = FALSE) +
    theme_bw(base_size = 14) +
    theme(legend.position = "none",
          strip.background = element_rect(fill = "grey85", color = "black"),
          strip.text = element_text(face = "bold", color = "black", size = 14),
          panel.spacing = unit(1, "lines"), panel.grid.minor = element_blank(),
          axis.text = element_text(size = 13),
          axis.title = element_text(size = 15, face = "bold"))
}
ggsave(file.path(FIG_DIR, "fig3_precipitation_response.png"), plot_precipitation("With CO2 fertilization"),
       width = 1078, height = 559, units = "px", dpi = 100)
ggsave(file.path(FIG_DIR, "figS_precipitation_response_no_co2.png"), plot_precipitation("Without CO2 fertilization"),
       width = 1078, height = 559, units = "px", dpi = 100)

# ---- Fitted values quoted in the Results ---------------------------------------
nearest <- function(grid, x, at) grid |> group_by(crop_type, co2_group, adaptation) |>
  slice_min(abs(.data[[x]] - at), n = 1, with_ties = FALSE) |> ungroup() |> mutate(at = at)
fits <- bind_rows(
  bind_rows(nearest(temp_grid, "dt", 1.5), nearest(temp_grid, "dt", 4.5)) |>
    mutate(variable = "dT (C)") |> select(-dt),
  nearest(precip_grid, "dprecip", 40) |> mutate(variable = "dP (%)") |> select(-dprecip)
) |>
  select(variable, at, crop_type, co2_group, adaptation, fit, lo95, hi95) |>
  mutate(across(c(fit, lo95, hi95), \(v) round(v, 1)))
print(fits, n = Inf)
readr::write_csv(fits, file.path(TABLE_DIR, "response_curve_fits.csv"))
