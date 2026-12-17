# Estimates the yield benefit of each adaptation strategy for legumes from
# paired simulations: the same study, site, crop, scenario, climate model and
# crop model run with and without adaptation (Methods 2.1 and 2.3.1, Figure 5).
# Reads:  data/yield_projections_nexgddp_yearly_baseline.xlsx
# Writes: outputs/figures/fig5_adaptation_benefit.png
#         outputs/tables/adaptation_benefit.csv
#
# Note: d_yield is the adapted yield change minus the non-adapted yield change
# (both in % of the baseline yield), i.e. (Yf_a - Yf_0) / Yb x 100.

source("scripts/00_setup.R")

legumes <- read_runs(DATA_MAIN) |>
  filter(crop %in% LEGUMES, adaptation_type != "Late Planting")

pair_keys <- c("ref_no", "future_mid_point", "climate_scenario", "site_location",
               "crop", "gcm_rcm", "crop_model")
paired <- merge(
  legumes |> filter(adaptation_type == "No") |> rename(yield_control = climate_impacts_percent),
  legumes |> filter(adaptation_type != "No") |> rename(yield_treat = climate_impacts_percent),
  by = pair_keys
)

STRATEGIES <- c("Bundled practices", "Cultivar adjustments", "Irrigation", "Tillage", "Planting time")
dat <- paired |>
  mutate(
    d_yield = yield_treat - yield_control,
    adapt_group = case_when(
      adaptation_type.y %in% c("Fertilizer", "High Fertilizer", "Medium Fertilizer") ~ "Fertilizer application",
      adaptation_type.y %in% c("Cultivar", "Cultivar - Long duration", "Cultivar - Short duration") ~ "Cultivar adjustments",
      adaptation_type.y %in% "Combined" ~ "Bundled practices",
      adaptation_type.y %in% "Irrigation" ~ "Irrigation",
      adaptation_type.y %in% c("Tillage", "No-till", "Conservation tillage") ~ "Tillage",
      adaptation_type.y %in% c("Early Planting", "Early sowing", "Planting time") ~ "Planting time",
      TRUE ~ adaptation_type.y
    )
  ) |>
  filter(!is.na(d_yield), adapt_group %in% STRATEGIES) |>
  mutate(adapt_group = factor(adapt_group, levels = STRATEGIES))

cat("Pairs before outlier removal:\n"); print(count(dat, adapt_group))
dat <- dat |> group_by(adapt_group) |> drop_iqr_outliers(d_yield)

boot_ci <- function(x) {
  bt <- boot(x, function(d, i) mean(d[i], na.rm = TRUE), R = N_BOOT)
  ci <- boot.ci(bt, type = "perc")
  tibble(mean = mean(x, na.rm = TRUE), lower = ci$percent[4], upper = ci$percent[5])
}

set.seed(SEED)
results <- dat |>
  group_by(adapt_group) |>
  summarise(n = n(), n_studies = n_distinct(ref_no), boot = list(boot_ci(d_yield)), .groups = "drop") |>
  unnest(boot)
print(results)
readr::write_csv(results, file.path(TABLE_DIR, "adaptation_benefit.csv"))
cat("Studies contributing pairs:", n_distinct(dat$ref_no), "\n")

fig5 <- ggplot(results, aes(x = reorder(adapt_group, -mean), y = mean)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_text(aes(label = paste0("n=", n)), vjust = -0.5, size = 6) +
  labs(x = "Adaptation Strategy", y = "ΔY adapt (%)") +
  theme_minimal(base_size = 16) +
  theme(axis.title = element_text(face = "bold"),
        axis.text.x = element_text(size = 16, face = "bold"),
        axis.text.y = element_text(size = 16))
ggsave(file.path(FIG_DIR, "fig5_adaptation_benefit.png"), fig5,
       width = 1337, height = 600, units = "px", dpi = 100, bg = "white")
