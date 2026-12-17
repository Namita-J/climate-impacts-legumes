# Converts projected legume yields (t/ha) into digestible protein yield and
# summarises the change from baseline by crop and time horizon (Methods 2.4,
# Figure 6, and the yield panel in Supplementary S3).
# Reads:  data/yield_projections_local_deltas.xlsx  (absolute yields)
# Writes: outputs/figures/fig6_protein_yield.png
#         outputs/figures/figS_yield_change_tha.png
#         outputs/tables/protein_yield_summary.csv
#
# Protein content is fixed per species, so this captures the effect of yield
# change only, not CO2 dilution of grain protein.

source("scripts/00_setup.R")
suppressPackageStartupMessages(library(forcats))

PERIODS <- c("NF (2020-2040)", "MC (2041-2070)", "LC (2071-2100)")
# Digestible protein content (%), Supplementary Table 5.
PROTEIN <- tibble(
  crop = c("Common Bean", "Cowpea", "Groundnut", "Soybean", "Bambara",
           "Bush Bean", "Chickpea", "Climbing Bean", "Green grams", "Faba Bean"),
  digestible_protein_percent = c(17, 19, 22, 32, 16, 18, 19, 18, 21, 20)
)
# Too few records to show (fewer than 5 in every horizon).
NOT_SHOWN <- c("Green grams", "Climbing Bean", "Bush Bean", "Faba Bean")

dat <- read_runs(DATA_YIELDS) |>
  filter(crop %in% LEGUMES) |>
  mutate(
    future_mid_point = as.numeric(future_mid_point),
    decade = 10 * floor(future_mid_point / 10),
    period = factor(case_when(decade <= 2040 ~ PERIODS[1],
                              decade <= 2070 ~ PERIODS[2],
                              TRUE ~ PERIODS[3]), levels = PERIODS),
    baseline_yield_t_ha  = suppressWarnings(as.numeric(baseline_yield_t_ha)),
    projected_yield_t_ha = suppressWarnings(as.numeric(projected_yield_t_ha)),
    yield_change = projected_yield_t_ha - baseline_yield_t_ha
  ) |>
  left_join(PROTEIN, by = "crop") |>
  mutate(protein_change = yield_change * digestible_protein_percent / 100) |>
  filter(!is.na(yield_change))
cat("Studies with absolute yields:", n_distinct(dat$ref_no), "\n")

# Mean change with a 95% bootstrap interval, for cells with at least 5 records.
summarise_change <- function(var) {
  set.seed(SEED)
  dat |>
    group_by(crop, period) |>
    summarise(n = n(), papers = n_distinct(ref_no),
              boot = list(if (n() >= 5) {
                bt <- boot({{ var }}, function(x, i) mean(x[i], na.rm = TRUE), R = 500)
                tibble(mean = bt$t0,
                       lo95 = quantile(bt$t, 0.025, na.rm = TRUE),
                       hi95 = quantile(bt$t, 0.975, na.rm = TRUE))
              }), .groups = "drop") |>
    unnest(boot) |>
    mutate(ci_range = hi95 - lo95)
}

heatmap <- function(summary_df, unit_fmt, fill_name, title, subtitle_var) {
  plot_df <- expand.grid(crop = sort(unique(dat$crop)), period = PERIODS, stringsAsFactors = FALSE) |>
    as_tibble() |>
    mutate(period = factor(period, levels = PERIODS)) |>
    left_join(summary_df, by = c("crop", "period")) |>
    mutate(label = if_else(is.na(mean), "No data", sprintf(unit_fmt, mean, n, papers)),
           border_width = case_when(is.na(ci_range) ~ 0.3, ci_range <= 0.05 ~ 0.3,
                                    ci_range <= 0.10 ~ 1, TRUE ~ 2)) |>
    filter(!crop %in% NOT_SHOWN)
  ggplot(plot_df, aes(x = period, y = crop)) +
    geom_tile(aes(fill = mean, linewidth = border_width), color = "black", width = 0.9, height = 0.9) +
    geom_tile(data = subset(plot_df, is.na(mean)), fill = "grey90", color = "black",
              linewidth = 0.3, width = 0.9, height = 0.9) +
    geom_text(aes(label = label), size = 4, lineheight = 0.95) +
    scale_fill_gradient2(name = fill_name, low = "red", mid = "white", high = "darkgreen",
                         midpoint = 0, na.value = "grey99") +
    scale_x_discrete(limits = PERIODS) +
    guides(linewidth = "none",
           fill = guide_colorbar(title.position = "top", title.hjust = 0.5, barwidth = 0.5)) +
    labs(title = title,
         subtitle = paste0("Fill = mean Δ ", subtitle_var, "; label shows n (obs) and p (papers).\n",
                           "Border thickness reflects uncertainty: thin ≤ 0.05 t/ha, medium 0.05–0.10, thick ≥ 0.10"),
         x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
}

yield_summary   <- summarise_change(yield_change)
protein_summary <- summarise_change(protein_change)
readr::write_csv(
  bind_rows(mutate(yield_summary, variable = "yield_change_t_ha"),
            mutate(protein_summary, variable = "protein_change_t_ha")),
  file.path(TABLE_DIR, "protein_yield_summary.csv"))
print(protein_summary, n = Inf)

ggsave(file.path(FIG_DIR, "fig6_protein_yield.png"),
       heatmap(protein_summary, "%.2f\n(n=%d; p=%d)", "Δ Protein yield (t/ha)",
               "Projected Change in Digestible Protein Yield (t/ha)", "protein yield"),
       width = 782, height = 589, units = "px", dpi = 100, bg = "white")
ggsave(file.path(FIG_DIR, "figS_yield_change_tha.png"),
       heatmap(yield_summary, "%.2f t/ha\n(n=%d; p=%d)", "Δ Yield (t/ha)",
               "Projected Change in Legume Yield (t/ha)", "yield"),
       width = 782, height = 589, units = "px", dpi = 100, bg = "white")
