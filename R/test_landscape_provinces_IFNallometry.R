# Functions to test allometric models on province landscapes. Called from _targets.R

test_province_landscape_allometries <- function(sf_province, province) {
  cli::cli_h1(paste0("Testing allometric models on landscape province ", province))
  cli::cli_progress_step("Checking")
  sf_province <- sf_province |> 
    sf::st_as_sf() |>
    medfateland::check_topography(missing_action = "default", verbose = FALSE) |>
    medfateland::check_soils(missing_action = "default", verbose = FALSE) |>
    medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter", zero_action = "filter", verbose = FALSE)
  
  sf_out <- sf_province |>
    dplyr::select(id) |>
    dplyr::mutate(biomass = NA, volume = NA)
  for(i in 1:nrow(sf_province)) {
    if(!is.null(sf_province$forest[[i]])) {
      if(nrow(sf_province$forest[[i]]$treeData)>0) {
        sf_out$biomass[[i]] <- IFNallometry::IFNbiomass_medfate(sf_province$forest[[i]], traits4models::SpParamsES, level = "stand")
        sf_out$volume[[i]] <- IFNallometry::IFNvolume_medfate(sf_province$forest[[i]], traits4models::SpParamsES, province = as.character(as.numeric(province)), 
                                                              level = "stand")
      }
    }
  }
  return(sf_out)
}

# Tests a province landscape, stores the result and returns its path
run_test_allometry <- function(landscape_file, province_code, res) {
  sf_out <- test_province_landscape_allometries(readRDS(landscape_file), province_code)
  out_file <- paste0("data/spain_forests_provinces_test/test_allom_", province_code, "_", res, "m.rds")
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(sf_out, file = out_file)
  return(out_file)
}
