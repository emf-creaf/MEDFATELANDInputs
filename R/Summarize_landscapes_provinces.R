# Functions to summarize forest and soil for each location, over initialized landscapes
# in Spanish provinces and over IFN plots
#
# Called from _targets.R. Requires package medfateland to be attached

summarize_medfateland<-function(medfateland_sf, SpParams, progress = FALSE) {
  summary_forest_df <- function(object, SpParams, ...) {
    df <- as.data.frame(summary.forest(object, SpParams, ...))
    df[["DominantTreeSpecies"]] <- medfate::stand_dominantTreeSpecies(object,SpParams)
    return(df)
  }
  out_forest_sf <- medfateland::landscape_summary(medfateland_sf, "forest", summary_forest_df, SpParams, progress = progress)|>
    tidyr::unnest("summary") 
  summary_soil_df <-function(object, ...) {
    df <- data.frame(FieldCapacity_mm = sum(soil_waterFC(soil(object),model = "VG")),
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

# Summarizes a province landscape, stores the result and returns its path
summarize_spanish_landscape <- function(landscape_file, province_code, res, SpParams = traits4models::SpParamsES, progress = FALSE) {
  medfateland_sf <- readRDS(landscape_file) |>
    sf::st_as_sf()

  out_sf <- summarize_medfateland(medfateland_sf, SpParams, progress)
  out_sf <- out_sf |>
    dplyr::mutate(province = province_code,
                  id = medfateland_sf$id) |>
    dplyr::relocate(province , .after = "geometry")|>
    dplyr::relocate(id , .after = "province")
  out_file <- paste0("data/spain_forests_provinces_", res, "m_summaries/medfateland_", province_code, "_sf_", res, "m_summary.rds")
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(out_sf, file = out_file)
  return(out_file)
}

# Summarizes the IFN plots of a province, stores the result and returns its path
summarize_spanish_province_ifn <- function(ifn_file, 
                                           province_code, 
                                           ifn, 
                                           crs_out = "EPSG:25830",
                                           SpParams = traits4models::SpParamsES,
                                           progress = FALSE) {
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
  out_file <- paste0("data/spain_ifn_provinces_summaries/sf_", ifn, "_", province_code, "_summary.rds")
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(out_sf, file = out_file)
  return(out_file)
}
