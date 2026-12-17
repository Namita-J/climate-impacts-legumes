# Describes the evidence base: where the legume studies are, which legumes
# they model, which adaptation practices they test, and how many include CO2
# fertilisation (Results 3.1, Figure 1).
# Reads:  data/yield_projections_nexgddp_ensemble.xlsx  (map, crop counts, practices)
#         data/yield_projections_nexgddp_yearly_baseline.xlsx  (CO2 study counts)
# Writes: outputs/figures/fig1b_study_map.png
#         outputs/tables/legume_crop_counts.csv
#         outputs/tables/legume_adaptation_practices.csv
#         outputs/tables/co2_study_counts.csv
# Figure 1 in the paper pairs this map with the PRISMA diagram
# (outputs/figures/fig1a_prisma.png).

source("scripts/00_setup.R")
suppressPackageStartupMessages({
  library(sf)
  library(rnaturalearth)
  library(gridExtra)
})

dat_legume <- read_runs(DATA_ENSEMBLE) |>
  filter(crop %in% LEGUMES) |>
  mutate(crop_grouped = if_else(crop %in% c("Bush Bean", "Climbing Bean", "Common Bean"),
                                "Common Bean", crop))

# ---- Adaptation practices tested, per study ----------------------------------
practice_cols <- c(fertiliser = "Fertiliser", irrigation = "Irrigation", cultivar = "Cultivar",
                   soil_organic_matter_management = "Soil Organic Matter Management",
                   planting_time = "Planting Time", tillage = "Tillage", others = "Others")
practices <- dat_legume |>
  select(reference, co2, adaptation_type, all_of(names(practice_cols))) |>
  pivot_longer(all_of(names(practice_cols)), names_to = "practice", values_to = "value") |>
  filter(value == "Yes") |>
  mutate(practice = unname(practice_cols[practice])) |>
  distinct(reference, co2, practice, adaptation_type) |>
  arrange(reference, practice) |>
  rename(Reference = reference, CO2_modelled = co2, Practice = practice,
         Adaptation_type = adaptation_type)
readr::write_csv(practices, file.path(TABLE_DIR, "legume_adaptation_practices.csv"))

# ---- Crops modelled (legumes in a single study grouped as "Other Legumes") ----
crop_counts <- dat_legume |>
  group_by(crop_grouped) |>
  summarise(N = n_distinct(reference), .groups = "drop") |>
  mutate(crop_final = if_else(N == 1, "Other Legumes", crop_grouped))
dat_legume <- dat_legume |>
  left_join(crop_counts |> select(crop_grouped, crop_final), by = "crop_grouped")
final_crop_counts <- dat_legume |>
  group_by(crop_final) |>
  summarise(N = n_distinct(reference), .groups = "drop") |>
  arrange(desc(N))
readr::write_csv(final_crop_counts, file.path(TABLE_DIR, "legume_crop_counts.csv"))

# ---- Figure 1b: study map -------------------------------------------------------
sites <- dat_legume |>
  mutate(longitude = as.numeric(longitude), latitude = as.numeric(latitude)) |>
  filter(!is.na(longitude), !is.na(latitude))
paper_counts <- sites |>
  group_by(country) |>
  summarise(N_Papers = n_distinct(reference), .groups = "drop")

africa <- ne_countries(scale = "medium", continent = "Africa", returnclass = "sf") |>
  mutate(admin = if_else(admin == "United Republic of Tanzania", "Tanzania", admin)) |>
  st_transform(crs = 4326) |>
  select(country = admin, geometry) |>
  left_join(paper_counts, by = "country")

map <- ggplot() +
  geom_sf(data = africa, aes(fill = N_Papers), color = "white") +
  geom_point(data = sites, aes(x = longitude, y = latitude),
             shape = 21, color = "black", fill = "white", size = 2, alpha = 0.5) +
  scale_fill_viridis_c(option = "mako", direction = -1, na.value = "gray95") +
  labs(fill = "Crop Papers") +
  theme_minimal() +
  theme(legend.position = "bottom", legend.direction = "horizontal",
        legend.title = element_text(size = 12, face = "bold"),
        legend.text = element_text(size = 12),
        axis.text = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(), panel.grid = element_blank()) +
  guides(fill = guide_colorbar(barwidth = 10, barheight = 0.5,
                               title.position = "top", title.hjust = 0.5)) +
  coord_sf(xlim = c(-20, 52), ylim = c(-35, 50), expand = FALSE)

fig1b <- arrangeGrob(map, tableGrob(final_crop_counts, rows = NULL), ncol = 2, widths = c(2, 1))
ggsave(file.path(FIG_DIR, "fig1b_study_map.png"), fig1b,
       width = 862, height = 546, units = "px", dpi = 100, bg = "white")

# ---- Studies with and without CO2 fertilisation (Results 3.1) ------------------
co2_counts <- read_runs(DATA_MAIN) |>
  mutate(crop_type = case_when(crop %in% LEGUMES ~ "Legumes", crop %in% MAIZE ~ "Maize")) |>
  filter(!is.na(crop_type)) |>
  add_groups() |>
  group_by(crop_type, ref_no) |>
  summarise(with_co2 = any(co2_group == "With CO2 fertilization"),
            without_co2 = any(co2_group == "Without CO2 fertilization"), .groups = "drop") |>
  group_by(crop_type) |>
  summarise(only_with_co2 = sum(with_co2 & !without_co2),
            only_without_co2 = sum(!with_co2 & without_co2),
            both = sum(with_co2 & without_co2),
            total_studies = n(), .groups = "drop")
print(co2_counts)
readr::write_csv(co2_counts, file.path(TABLE_DIR, "co2_study_counts.csv"))
