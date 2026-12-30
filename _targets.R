# Workflow for Spanish provinces: landscape initialisation, summaries and tests
#
# targets::tar_make()                                      Run everything that is outdated
# targets::tar_make(ends_with("_08"))                      Run all targets of province 08
# targets::tar_make(starts_with("landscape_summary"))      Run one step (and what it needs)

library(targets)
library(tarchetypes)

# Only files that define functions: other scripts in R/ launch their own computations
source("R/define_spanish_landscape.R")
source("R/Spanish_provinces.R")
source("R/Summarize_landscapes_provinces.R")
source("R/test_landscape_provinces_IFNallometry.R")
source("R/test_landscape_provinces_medfateland.R")

# Parameters --------------------------------------------------------------
emf_dataset_path <- "~/emf_datasets/"
spain_climate_path <- "~/emf_datasets/Climate/Products/InterpolationData/Spain/"
res <- 500
buffer_dist <- 50000
meteo_match <- TRUE # Keep only locations matching the interpolated meteo grid (peninsular Spain and Balearic Islands)

# Existing landscape files are used as they are, even if the code or parameters that
# generate them change. Add province codes here to force building them again, e.g. c("08", "17")
rebuild_provinces <- character(0)

# Parallelization: `light_workers` targets are run at the same time as one heavy target
# (landscape or medfateland test). The latter uses `test_cores` cores internally.
light_workers <- 6
test_cores <- max(1, parallel::detectCores() - light_workers - 2)

# Options -----------------------------------------------------------------
tar_option_set(
  packages = "medfateland",
  format = "file",
  error = "continue", # A failing province does not stop the others
  memory = "transient",
  garbage_collection = 1,
  controller = crew::crew_controller_group(
    crew::crew_controller_local(name = "light", workers = light_workers, seconds_idle = 60),
    crew::crew_controller_local(name = "heavy", workers = 1, seconds_idle = 60)
  ),
  resources = tar_resources(crew = tar_resources_crew(controller = "light"))
)
heavy <- tar_resources(crew = tar_resources_crew(controller = "heavy"))

# Targets -----------------------------------------------------------------
provinces <- data.frame(province_code = sprintf("%02d", 1:50))
provinces$rebuild <- provinces$province_code %in% rebuild_provinces

# IFN files available (IFN4 does not cover all provinces)
ifn_provinces <- expand.grid(province_code = provinces$province_code,
                             ifn = c("ifn2", "ifn3", "ifn4"), stringsAsFactors = FALSE)
ifn_provinces$ifn_path <- paste0(emf_dataset_path, "ForestInventories/IFN_medfateland/medfateland_",
                                 ifn_provinces$ifn, "_", ifn_provinces$province_code, "_soilmod_WGS84.rds")
ifn_provinces <- ifn_provinces[file.exists(ifn_provinces$ifn_path), ]

list(
  tar_target(raster_specs_file, "data-raw/penbal_platon_specs.rds"),
  # Copied from "data-emf.creaf.cat:/srv/emf_data/fileserver/gpkg/daily_interpolated_meteo
  tar_target(meteo_grid_file, "data-raw/20251204.gpkg"),
  tar_map(
    values = provinces,
    names = "province_code",
    tar_target(landscape,
               create_province_landscape(province_code, emf_dataset_path, res, buffer_dist,
                                         raster_specs_file,
                                         meteo_grid_file = if(meteo_match) meteo_grid_file,
                                         rebuild = rebuild),
               resources = heavy),
    tar_target(landscape_plots, plot_province_landscape(landscape, province_code, res)),
    tar_target(landscape_summary, summarize_spanish_landscape(landscape[1], province_code, res)),
    tar_target(test_allometry, run_test_allometry(landscape[1], province_code, res)),
    tar_target(test_medfateland,
               run_test_medfateland(landscape[1], province_code, res, spain_climate_path, test_cores),
               resources = heavy)
  ),
  tar_map(
    values = ifn_provinces,
    names = c("ifn", "province_code"),
    tar_target(ifn_file, ifn_path),
    tar_target(ifn_summary, summarize_spanish_province_ifn(ifn_file, province_code, ifn))
  )
)
