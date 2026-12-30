test_province_landscape <- function(sf_province, 
                                    province, spain_climate_path, progress = FALSE, parallelize = TRUE) {
  control_granier <- medfate::defaultControl(transpirationMode = "Granier", soilDomains = "buckets", rhizosphereOverlap = "total")
  control_granier$leafResults <- FALSE
  control_granier$plantResults <- FALSE
  control_granier$soilResults <- FALSE
  control_granier$snowResults <- FALSE
  control_sureau <- medfate::defaultControl(transpirationMode = "Sureau", soilDomains = "buckets", rhizosphereOverlap = "total")
  control_sureau$leafResults <- FALSE
  control_sureau$plantResults <- FALSE
  control_sureau$soilResults <- FALSE
  control_sureau$snowResults <- FALSE
  
  cli::cli_h1(paste0("Testing province landscape ", province))
  cli::cli_progress_step("Checking")
  sf_province <- sf_province |> 
    sf::st_as_sf() |>
    medfateland::check_topography(missing_action = "default", verbose = FALSE) |>
    medfateland::check_soils(missing_action = "default", verbose = FALSE) |>
    medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter", zero_action = "filter", verbose = TRUE)
  
  f_verification_spwb<-function(object, ...) {
    stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                  NA_STAND = sum(is.na(object$Stand)))
    if(stats$NA_WB == 0 && stats$NA_STAND == 0) return("OK")
    return(stats)
  }
  f_verification_growth<-function(object, ...) {
    stats <- list(NA_WB = sum(is.na(object$WaterBalance)),
                  NA_CB = sum(is.na(object$CarbonBalance)),
                  NA_STAND = sum(is.na(object$Stand)))
    if(stats$NA_WB == 0 && stats$NA_CB == 0 && stats$NA_STAND == 0) return("OK")
    return(stats)
  }
  f_problematic_plot_list <- function(sf_out, column) {
    non_ok <- unlist(lapply(sf_out[[column]], function(x) x!="OK"))
    id_problems <- sf_out$id[non_ok]
    if(length(id_problems)>0) cli::cli_inform(paste0("Plot IDs with problems: ", paste0(id_problems, collapse = ",")))
  }
  
  cli::cli_progress_step("Interpolator loading")
  year <- 2000
  date <- "2000-03-20"
  interp <- meteoland::read_interpolator(paste0(spain_climate_path, "Historic/calibrated/AEMET_", province, "_daily_interpolator_", year, ".nc"))
  

  sf_out <- sf_province |>
    dplyr::select(id)
  
  cli::cli_progress_step("Initializing spwb with Granier")
  init_spwb_granier <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                         model = "spwb", local_control = control_granier, 
                                                         parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                         progress = progress)
  
  cli::cli_progress_step("Testing spwb_day with Granier")
  sf_ver_spwb_granier <- medfateland::spwb_spatial_day(init_spwb_granier, SpParams = traits4models::SpParamsES, 
                                                       meteo = interp, date = date,
                                                       local_control = control_granier, parallelize = parallelize, 
                                                       num_cores = parallel::detectCores()-1, progress = progress)
  sf_out[["spwb_granier"]] <- lapply(sf_ver_spwb_granier$result, f_verification_spwb)
  f_problematic_plot_list(sf_out, "spwb_granier")
  
  cli::cli_progress_step("Initializing growth with Granier")
  init_growth_granier <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                           model = "growth", local_control = control_granier, 
                                                           parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                           progress = progress)
  
  cli::cli_progress_step("Testing growth_day with Granier")
  sf_ver_growth_granier <- medfateland::growth_spatial_day(init_growth_granier, SpParams = traits4models::SpParamsES, 
                                                           meteo = interp, date = date,
                                                           local_control = control_granier, parallelize = parallelize, 
                                                           num_cores = parallel::detectCores()-1, progress = progress)
  sf_out[["growth_granier"]] <- lapply(sf_ver_growth_granier$result, f_verification_growth)
  f_problematic_plot_list(sf_out, "growth_granier")
  
  cli::cli_progress_step("Initializing spwb with Sureau")
  init_spwb_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                        model = "spwb", local_control = control_sureau, 
                                                        parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                        progress = progress)
  
  cli::cli_progress_step("Testing spwb_day with Sureau")
  sf_ver_spwb_sureau <- medfateland::spwb_spatial_day(init_spwb_sureau, SpParams = traits4models::SpParamsES, 
                                                      meteo = interp, date = date,
                                                      local_control = control_sureau, parallelize = parallelize, 
                                                      num_cores = parallel::detectCores()-1, progress = progress)
  sf_out[["spwb_sureau"]] <- lapply(sf_ver_spwb_sureau$result, f_verification_spwb)
  f_problematic_plot_list(sf_out, "spwb_sureau")
  
  cli::cli_progress_step("Initializing growth with Sureau")
  init_growth_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                          model = "growth", local_control = control_sureau, 
                                                          parallelize = parallelize, num_cores = parallel::detectCores()-1,
                                                          progress = progress)
  
  cli::cli_progress_step("Testing growth_day with Sureau")
  sf_ver_growth_sureau <- medfateland::growth_spatial_day(init_growth_sureau, SpParams = traits4models::SpParamsES, 
                                                          meteo = interp, date = date,
                                                          local_control = control_sureau, parallelize = parallelize, 
                                                          num_cores = parallel::detectCores()-1, progress = progress)
  sf_out[["growth_sureau"]] <- lapply(sf_ver_growth_sureau$result, f_verification_growth)
  f_problematic_plot_list(sf_out, "growth_sureau")
  
  cli::cli_progress_done()
  return(sf_out)
}


provinces <- c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
               as.character(11:50))
provinces <- sample(provinces)
res <- "500"
spain_climate_path <- "~/emf_datasets/Climate/Products/InterpolationData/Spain/"
for(province_code in provinces) {
  file_out <- paste0("data/spain_forests_provinces_test/test_", province_code, "_", res, "m.rds")
  if(!file.exists(file_out)) {
    sf_province <- readRDS(paste0("data/spain_forests_provinces_",res,"m/medfateland_", province_code, "_sf_", res,"m.rds"))
    sf_out <- test_province_landscape(sf_province, province_code, spain_climate_path)
    saveRDS(sf_out, file = file_out)
  }
}
