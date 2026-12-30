# Functions to initialise forested landscapes for Spanish provinces
#
# Called from _targets.R. Requires define_spanish_landscape()

# Path of an output file corresponding to a province landscape
province_landscape_files <- function(province_code, res) {
  prefix <- paste0("data/spain_forests_provinces_", res, "m/medfateland_", province_code)
  c(sf = paste0(prefix, "_sf_", res, "m.rds"),
    raster = paste0(prefix, "_raster_", res, "m.tif"))
}

# Common raster for peninsular and balearic provinces.
# Returns NULL if `res` is not a multiple of its resolution (raster is then defined for each province)
province_target_raster <- function(raster_specs_file, res) {
  specs <- readRDS(raster_specs_file)
  r <- terra::rast(extent = specs$extent, resolution = specs$resolution, crs = specs$crs)
  res_raster <- sqrt(prod(terra::res(r)))
  if((res %% res_raster) != 0) return(NULL)
  return(terra::aggregate(r, fact = res/res_raster))
}

# Selects locations whose coordinates match those of the interpolated meteo object
filter_meteo_locations <- function(x, meteo_grid_file) {
  coords_string <- function(x) {
    cc <- sf::st_coordinates(sf::st_geometry(x))
    paste0(cc[,1], "_", cc[,2])
  }
  sel <- coords_string(x) %in% coords_string(sf::st_read(meteo_grid_file, quiet = TRUE))
  cli::cli_li(paste0("Locations matching meteo grid: ", sum(sel), " of ", length(sel)))
  return(x[sel, , drop = FALSE])
}

#' Creates (or adopts) the forested landscape of a province
#'
#' If output files already exist they are returned as they are, unless `rebuild = TRUE`.
#'
#' @param meteo_grid_file Path to the interpolated meteo object used to filter locations, or NULL to skip the filter
#' @returns Paths to the sf (.rds) and raster (.tif) files
create_province_landscape <- function(province_code, emf_dataset_path, res, buffer_dist,
                                      raster_specs_file, meteo_grid_file = NULL, rebuild = FALSE) {
  out_files <- province_landscape_files(province_code, res)
  if(all(file.exists(out_files)) && !rebuild) return(unname(out_files))

  cli::cli_h1(paste0("Processing province: ", province_code))

  # Decide imputation source depending on IFN4 availability
  ifn4_file <- paste0(emf_dataset_path, "ForestInventories/IFN_medfateland/medfateland_ifn4_",
                      province_code, "_soilmod_WGS84.rds")
  ifn_imputation_source <- if(file.exists(ifn4_file)) "IFN4" else "IFN3"

  # The common raster, biomass map and meteo grid do not include the Canary Islands
  is_canary <- province_code %in% c("35", "38")
  l <- define_spanish_landscape(emf_dataset_path = emf_dataset_path,
                                province_code = province_code,
                                target_raster = if(is_canary) NULL else province_target_raster(raster_specs_file, res),
                                buffer_dist = buffer_dist,
                                ifn_imputation_source = ifn_imputation_source,
                                res = res,
                                crs_out = if(is_canary) "EPSG:32628" else "EPSG:25830", # UTM 28N / 30N
                                biomass_correction = !is_canary)
  if(!is.null(meteo_grid_file) && !is_canary) l$sf <- filter_meteo_locations(l$sf, meteo_grid_file)

  # Write to temporary names first, so that an interrupted run does not leave
  # incomplete files that would later be taken as valid
  dir.create(dirname(out_files[["sf"]]), recursive = TRUE, showWarnings = FALSE)
  tmp_files <- c(sf = sub("\\.rds$", "_tmp.rds", out_files[["sf"]]),
                 raster = sub("\\.tif$", "_tmp.tif", out_files[["raster"]]))
  saveRDS(dplyr::as_tibble(l$sf), file = tmp_files[["sf"]])
  terra::writeRaster(l$r, filename = tmp_files[["raster"]], overwrite = TRUE)
  if(!all(file.rename(tmp_files, out_files))) cli::cli_abort("Could not write landscape files")
  return(unname(out_files))
}

# Generates test plots for a province landscape and returns their paths
plot_province_landscape <- function(landscape_files, province_code, res) {
  x <- sf::st_as_sf(readRDS(landscape_files[1]))
  r <- terra::rast(landscape_files[2])
  variables <- c("elevation", "mean_tree_height", "basal_area")
  out_files <- paste0("plots/provinces/", variables, "_", province_code, "_", res, "m.png")
  dir.create("plots/provinces", recursive = TRUE, showWarnings = FALSE)
  for(i in seq_along(variables)) {
    ggplot2::ggsave(out_files[i], medfateland::plot_variable(x, variables[i], r = r), width = 7, height = 7)
  }
  return(out_files)
}
