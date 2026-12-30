library(medfateland)


# Find plots with problems ------------------------------------------------
fl<- list.files("data/spain_forests_provinces_test/", full.names = FALSE)
fl <- fl[!unlist(lapply(fl, startsWith, prefix = "test_allom"))]
files_test_medfateland <- paste0("data/spain_forests_provinces_test/",fl)
l <-vector("list", length(files_test_medfateland))
for(i in 1:length(l)) {
  sf_prov<-readRDS(files_test_medfateland[[i]])
  sf_prov <- sf_prov |> 
    sf::st_drop_geometry() |>
    dplyr::mutate(id = paste0(substr(fl[[i]], 6,7),"_", id))
  l[[i]] <-sf_prov
}
res <-dplyr::bind_rows(l)

not_ok_spwb_granier <- unlist(lapply(res$spwb_granier, function(x) x[[1]]!="OK"))
not_ok_growth_granier <- unlist(lapply(res$growth_granier, function(x) x[[1]]!="OK"))
not_ok_spwb_sureau <- unlist(lapply(res$spwb_sureau, function(x) x[[1]]!="OK"))
not_ok_growth_sureau <- unlist(lapply(res$growth_sureau, function(x) x[[1]]!="OK"))

print(res[which(not_ok_spwb_granier | not_ok_growth_granier | not_ok_spwb_sureau | not_ok_growth_sureau),], n=23)


# Debug particular plots ---------------------------------------------------
province <- "12"
test_12 <- readRDS("data/spain_forests_provinces_test/test_12_500m.rds")
sf_province <- readRDS(paste0("data/spain_forests_provinces_500m/medfateland_12_sf_500m.rds"))
year <- 2000
date <- "2000-03-20"
interp <- meteoland::read_interpolator(paste0("~/emf_datasets/Climate/Products/InterpolationData/Spain/Historic/calibrated/AEMET_", province, "_daily_interpolator_", year, ".nc"))

sf_province <- sf_province |> 
  sf::st_as_sf() |>
  medfateland::check_topography(missing_action = "default") |>
  medfateland::check_soils(missing_action = "default") |>
  medfateland::check_forests(SpParams = traits4models::SpParamsES, missing_action = "filter", zero_action = "filter")

control_granier <- medfate::defaultControl(transpirationMode = "Granier", soilDomains = "buckets", rhizosphereOverlap = "total")
not_ok = test_12$growth_granier!="OK"
sf_not_ok <- sf_province[which(not_ok),]
x <- spwbInput(sf_not_ok$forest[[1]], soil = sf_not_ok$soil[[1]], SpParams = traits4models::SpParamsES, control = control_granier)
sf_ver_growth_granier <- medfateland::growth_spatial_day(sf_not_ok, SpParams = traits4models::SpParamsES,
                                                         meteo = interp,  date = date,
                                                         local_control = control_granier,  progress = TRUE)
