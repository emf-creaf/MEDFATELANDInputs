# Summarizes forest and soil for each location over initialized landscapes in Spanish provinces
library(medfateland)

summarize_medfateland<-function(medfateland_sf, SpParams, progress = FALSE) {
  summary_forest_df <- function(object, SpParams, ...) {
    df <- as.data.frame(summary.forest(object, SpParams, ...))
    df[["DominantTreeSpecies"]] <- medfate::stand_dominantTreeSpecies(object,SpParams)
    return(df)
  }
  out_forest_sf <- medfateland::landscape_summary(medfateland_sf, "forest", summary_forest_df, SpParams, progress = progress)|>
    tidyr::unnest("summary") 
  summary_soil_df <-function(object, ...) {
    df <- data.frame(FieldCapacity_mm = sum(soil_waterSAT(soil(object),model = "VG")),
                     Saturation_mm = sum(soil_waterSAT(soil(object),model = "VG")),
                     Extractable_mm = sum(soil_waterExtractable(soil(object),model = "VG")))
    return(df)
  }
  out_soil_sf <- medfateland::landscape_summary(medfateland_sf, "soil", summary_soil_df, progress = progress)|>
    tidyr::unnest("summary") 
  out_sf <- out_forest_sf |>
    dplyr::bind_cols(sf::st_drop_geometry(out_soil_sf))
  return(out_sf)
}

summarize_spanish_landscape <- function(province_code = "01", res = 500, SpParams = traits4models::SpParamsES, progress = FALSE, test = FALSE) {
  medfateland_sf <- readRDS(paste0("data/spain_forests_provinces_", res, "m/medfateland_", province_code, "_sf_", res,"m.rds"))
  medfateland_sf <- sf::st_as_sf(medfateland_sf)
  if(test) medfateland_sf <- medfateland_sf[1:10,]

  out_sf <- summarize_medfateland(medfateland_sf, SpParams, progress)
  out_sf <- out_sf |>
    dplyr::mutate(province = province_code,
                  id = medfateland_sf$id) |>
    dplyr::relocate(province , .after = "geometry")|>
    dplyr::relocate(id , .after = "province")
}

summarize_spanish_province_ifn <- function(emf_dataset_path, 
                                           province_code, 
                                           ifn_imputation_source = "IFN4",
                                           crs_out = "EPSG:25830",
                                           SpParams = traits4models::SpParamsES,
                                           progress = FALSE) {
  provinces <- c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
                 as.character(11:50))
  province_utm_fuses <- rep("30", 50) # Peninsular spain
  province_utm_fuses[c(35, 38)] <- "28" #Canarias
  
  province_code <- as.character(province_code)
  province_code <- match.arg(province_code, provinces)
  
  ifn_imputation_source <- toupper(ifn_imputation_source)
  ifn_imputation_source <- match.arg(ifn_imputation_source, c("IFN2", "IFN3", "IFN4"))
  
  ifn_file <- paste0(emf_dataset_path, "ForestInventories/IFN_medfateland/medfateland_",
                     tolower(ifn_imputation_source), "_",province_code,"_soilmod_WGS84.rds")
  
  medfateland_sf <- readRDS(ifn_file)|>
    sf::st_as_sf() |>
    sf::st_transform(crs_out)
  
  medfateland_sf <- medfateland::check_soils(medfateland_sf, missing_action = "default", verbose = FALSE, progress = FALSE)
  medfateland_sf <- medfateland::check_forests(medfateland_sf, SpParams = SpParams, missing_action = "filter", verbose = FALSE, progress = FALSE)
  
  out_sf <- summarize_medfateland(medfateland_sf, SpParams, progress)
  out_sf <- out_sf |>
    dplyr::mutate(year = medfateland_sf$year,
                  plot = medfateland_sf$plot,
                  version = medfateland_sf$version)|>
    dplyr::relocate(year , .after = "geometry")|>
    dplyr::relocate(plot , .after = "year")|>
    dplyr::relocate(version , .after = "plot")
  return(out_sf)
}

# res <- 500
# provinces <- c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
#                as.character(11:50))
# overwrite <- TRUE
# for(province_code in provinces) {
#   out_file <- paste0("data/spain_forests_provinces_",res,"m_summaries/medfateland_", province_code, "_sf_", res,"m_summary.rds")
#   if(!file.exists(out_file) || overwrite) {
#     cli::cli_h1(paste0("Processing province: ", province_code))
#     out_sf <- summarize_spanish_landscape(province_code, res, test = FALSE)
#     saveRDS(out_sf, file = out_file)
#   }
# }

overwrite <- FALSE
emf_dataset_path <- "~/datasets/"
provinces <- c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
               as.character(11:50))
for(province_code in provinces) {
  out_file <- paste0("data/spain_ifn_provinces_summaries/sf_ifn_", province_code,"_summary.rds")
  if(!file.exists(out_file) || overwrite) {
    cli::cli_h1(paste0("Processing province: ", province_code))
    ifn_imputation_source <- "IFN4"
    ifn_file <- paste0(emf_dataset_path, "ForestInventories/IFN_medfateland/medfateland_",
                       tolower(ifn_imputation_source), "_",province_code,"_soilmod_WGS84.rds")
    if(!file.exists(ifn_file)) ifn_imputation_source = "IFN3"
    out_sf <- summarize_spanish_province_ifn(emf_dataset_path, province_code = province_code, ifn_imputation_source = ifn_imputation_source)
    saveRDS(out_sf, file = out_file)
  }
}