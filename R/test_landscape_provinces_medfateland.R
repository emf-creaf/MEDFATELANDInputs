# Functions to test medfateland simulations on province landscapes. Called from _targets.R

test_province_landscape <- function(sf_province, 
                                    province, spain_climate_path, progress = FALSE, parallelize = TRUE,
                                    num_cores = parallel::detectCores()-1) {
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
                                                         parallelize = parallelize, num_cores = num_cores,
                                                         progress = progress)
  
  cli::cli_progress_step("Testing spwb_day with Granier")
  sf_ver_spwb_granier <- medfateland::spwb_spatial_day(init_spwb_granier, SpParams = traits4models::SpParamsES, 
                                                       meteo = interp, date = date,
                                                       local_control = control_granier, parallelize = parallelize, 
                                                       num_cores = num_cores, progress = progress)
  sf_out[["spwb_granier"]] <- lapply(sf_ver_spwb_granier$result, f_verification_spwb)
  f_problematic_plot_list(sf_out, "spwb_granier")
  
  cli::cli_progress_step("Initializing growth with Granier")
  init_growth_granier <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                           model = "growth", local_control = control_granier, 
                                                           parallelize = parallelize, num_cores = num_cores,
                                                           progress = progress)
  
  cli::cli_progress_step("Testing growth_day with Granier")
  sf_ver_growth_granier <- medfateland::growth_spatial_day(init_growth_granier, SpParams = traits4models::SpParamsES, 
                                                           meteo = interp, date = date,
                                                           local_control = control_granier, parallelize = parallelize, 
                                                           num_cores = num_cores, progress = progress)
  sf_out[["growth_granier"]] <- lapply(sf_ver_growth_granier$result, f_verification_growth)
  f_problematic_plot_list(sf_out, "growth_granier")
  
  cli::cli_progress_step("Initializing spwb with Sureau")
  init_spwb_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                        model = "spwb", local_control = control_sureau, 
                                                        parallelize = parallelize, num_cores = num_cores,
                                                        progress = progress)
  
  cli::cli_progress_step("Testing spwb_day with Sureau")
  sf_ver_spwb_sureau <- medfateland::spwb_spatial_day(init_spwb_sureau, SpParams = traits4models::SpParamsES, 
                                                      meteo = interp, date = date,
                                                      local_control = control_sureau, parallelize = parallelize, 
                                                      num_cores = num_cores, progress = progress)
  sf_out[["spwb_sureau"]] <- lapply(sf_ver_spwb_sureau$result, f_verification_spwb)
  f_problematic_plot_list(sf_out, "spwb_sureau")
  
  cli::cli_progress_step("Initializing growth with Sureau")
  init_growth_sureau <- medfateland::initialize_landscape(sf_province, SpParams = traits4models::SpParamsES, 
                                                          model = "growth", local_control = control_sureau, 
                                                          parallelize = parallelize, num_cores = num_cores,
                                                          progress = progress)
  
  cli::cli_progress_step("Testing growth_day with Sureau")
  sf_ver_growth_sureau <- medfateland::growth_spatial_day(init_growth_sureau, SpParams = traits4models::SpParamsES, 
                                                          meteo = interp, date = date,
                                                          local_control = control_sureau, parallelize = parallelize, 
                                                          num_cores = num_cores, progress = progress)
  sf_out[["growth_sureau"]] <- lapply(sf_ver_growth_sureau$result, f_verification_growth)
  f_problematic_plot_list(sf_out, "growth_sureau")
  
  cli::cli_progress_done()
  return(sf_out)
}

# Tests a province landscape, stores the result and returns its path
run_test_medfateland <- function(landscape_file, province_code, res, spain_climate_path, num_cores) {
  sf_out <- test_province_landscape(readRDS(landscape_file), province_code, spain_climate_path, num_cores = num_cores)
  out_file <- paste0("data/spain_forests_provinces_test/test_", province_code, "_", res, "m.rds")
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(sf_out, file = out_file)
  return(out_file)
}
