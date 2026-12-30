# Initialisation of arbitrary polygons for medfateland

## What the workflow does?

+ Creates `sf` objects and raster definitions (*.tif* files) to be used in simulations with package **medfateland** for a given province or a polygon within it.
+ Tests the resulting objects using one day simulation
+ Tests the evaluation of biomass and volume allometries on forest objects
+ Summarizes forest characteristics over cells

## Where it can be run?

+ The workflow was developed be run at EMF server, but can be transferred as long as sources `emf_dataset_path` are updated.

## Data dependencies

| Data source       | Data location    | Previous pipeline |
|-------------------|------------------|-------------------|
| Province limits   |     `[emf_dataset_path]/PoliticalBoundaries/Spain/Provincias_ETRS89_30N/`             | |
| PNOA MDT 25 m     |            `[emf_dataset_path]/Topography/Spain/PNOA_MDT25_PROVINCES_ETRS89/`    | |
| MFE 1:25000       | `[emf_dataset_path]/ForestMaps/Spain/MFE25/`    | |
| SIOSE 1:25000 (2014)  | `[emf_dataset_path]/LandCover/Spain/SIOSE_2014/` | |
| PNOA Canopy height 25 m | `[emf_dataset_path]/RemoteSensing/Spain/CanopyHeight/PNOA_NDSMV_1Cob_PROVINCES_ETRS89`| |
| Biomass in Iberian Peninsula (Su et al. 2025) | `[emf_dataset_path]/RemoteSensing/Spain/CanopyBiomass/CanopyBiomass_Su2025`| |
| IFN for medfateland     | `[emf_dataset_path]/ForestInventories/IFN_medfateland/`    | `emf_forestables_medfate` |
| SoilGrids 2.0     |  `[emf_dataset_path]/Soils/Global/SoilGrids/`  | |
| Soil depth data from Shangguan et al. (2017) | `[emf_dataset_path]/Soils/Global/SoilDepth_Shangguan2017/` | |
| Rios Pfafs | `[emf_dataset_path]/Hydrography/Spain/RedHidrografica/Rios_Pfafs/` | |

## EMF R packages dependencies

|  R package  |   Functionality provided  |
|-------------|------------------|
| **medfate** | Simulation control parameters |
| **medfateland** | Landscape initialisation routines, simulation routines for testing |
| **traits4models** | Dataset `SpParamsES` |
| **IFNallometry** | Biomass calculation for structure correction |

## Outputs

+ `sf` objects ready for **medfateland** simulations for the target area.
+ Raster definitions (*.tif* files) from which point coordinates have been defined.
+ `sf` objects containing forest characteristics.
+ `sf` objects containing test results.

## Steps

These are coded in function `define_spanish_landscape()`:

  1. Check inputs and, if necessary, set the target polygon and the buffer zone.
  2. Determine the set of Spanish provinces touched by the target area or buffer zone.
  3. Determine National Forest Map (MFE25) polygons overlapping the target area or buffer zone.
  4. If not supplied as input, define raster at desired resolution (e.g. 100m, 200m or 500 m, depending on computational resources) over the target polygon.
  5. Define target locations over the forested area (set of MFE polygons in the target area ) or the whole area (if non-forest land cover are to be included).
  6. Use digital elevation model (DEM) for touched provinces and function `add_topography()` to extract elevation and estimate slope and aspect.
  7. Define land cover type (for non-forested landscapes).
  8. Load forest inventory data for touched provinces, as sf objects for package medfateland.
  9. Use polygons in 3, DEM and function `impute_forests()` to perform imputation using: (a) the target sf with topography; (b) forest inventory data; (c) the forest map and (d) the DEM.
  10. Load mean tree height raster (m) and correct mean tree height using function `modify_forest_structure()`.
  11. Load aboveground tree biomass raster (Mg/m) from ALS-Sentinel product for the Iberian Peninsula (yrs. 2017-2021): https://zenodo.org/records/15032832 
  12. Define aboveground tree biomass function (using https://github.com/emf-creaf/IFNallometry) and correct tree density using function modify_forest_structure(). 
  13. Use function `add_soilgrids()` to draw soil information from SoilGrids 2.0 data
  14. Use global product at 250 m (Shangguan et al. 2017) and function `modify_soils()` to correct soil depth /rock fragment content.
  15. Add river network if required (in landscapes including non-forested areas).

## Alternative data sources

  + Canopy height from PlanetScope product at 30 m (derived from 3m data): https://zenodo.org/records/8154445 
  + PlanetScope product: https://zenodo.org/records/8154445 


## Workflow for Spanish provinces

The workflow for Spanish provinces is organized with package **targets** (packages **tarchetypes** and **crew** are also needed). It is defined in `_targets.R`, where parameters can be modified. For each province, it initializes the forested landscape, produces plots, summarizes the landscape and the IFN plots, and tests allometries and **medfateland** simulations. From the root folder of the project:

```r
library(targets)
tar_make()                                  # Runs all targets that are outdated
tar_make(ends_with("_08"))                  # Runs all targets of province 08
tar_make(starts_with("landscape_summary"))  # Runs one step for all provinces (and what it needs)
tar_meta(fields = error, complete_only = TRUE) # Lists targets with errors
```

Existing landscape files are not generated again, even if code or parameters change. To force it, include the province codes in `rebuild_provinces` within `_targets.R`.

## R scripts

|  R script  |   Functionality provided  |
|-------------|------------------|
| `define_spanish_landscape.R` | Function `define_spanish_landscape()`, used in all cases |
| `Spanish_provinces.R` | Functions to create and plot forested landscapes for Spanish provinces |
| `Summarize_landscapes_provinces.R` | Functions to summarize forest and soil for each location, over initialized landscapes and IFN plots in Spanish provinces |
| `test_landscape_provinces_IFNallometry.R` | Functions to test biomass and volume allometries on province landscapes |
| `test_landscape_provinces_medfateland.R` | Functions to test **medfateland** simulations on province landscapes |
| `Catalunya_counties.R` | Script to create whole-landscapes and forested landscapes for counties in Catalunya (not in `_targets.R`) |
| `Jandula_SafeNet.R`| Script for input generation for Jándula river watershed, project SafeNet (not in `_targets.R`) |
