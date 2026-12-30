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

provinces <- c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
               as.character(11:50))
provinces <- sample(provinces)
res <- "500"
spain_climate_path <- "~/emf_datasets/Climate/Products/InterpolationData/Spain/"
for(province_code in provinces) {
  file_out <- paste0("data/spain_forests_provinces_test/test_allom_", province_code, "_", res, "m.rds")
  if(!file.exists(file_out)) {
    sf_province <- readRDS(paste0("data/spain_forests_provinces_",res,"m/medfateland_", province_code, "_sf_", res,"m.rds"))
    sf_out <- test_province_landscape_allometries(sf_province, province_code)
    saveRDS(sf_out, file = file_out)
  }
}