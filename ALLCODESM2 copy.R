#This R sheet reunites all 4 R sheets used for the study + the Java script made on Google Earth Engine (GEE) when stipulated so.
#Some parts, when indicated, have been done on Onyxia, a cloud server free and available online, for more computational efficiency and more memory.


#...............................................................................
# Script: Peru.00.Master.R
# Project:      Peru PAs
# Aim:          This script creates all paths
#...............................................................................

rm(list = ls()); gc()


#1. Load packages
if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  sf, dplyr, haven, ggplot2, readr, readxl, tidyr,
  modelsummary, elevatr, raster, terra, exactextractr,
  sp, geodata, rnaturalearth, fixest, rgee, stringr,
  scales, zoo, MatchIt, did, data.table
)

#2. Create paths
main_path <- "/Users/cyp/Library/CloudStorage/OneDrive-UniversitéParis1Panthéon-Sorbonne/Paper M2 Paris/Peruall"

# Data
datain_path  <- file.path(main_path, "data-in")
dataout_path <- file.path(main_path, "data-out")

# Scripts
scripts_path <- file.path(main_path, "scripts")

# Data in
defo_path <- file.path(datain_path, "deforestationin")
districts_path <- file.path(datain_path, "districts")
pas_path <- file.path(datain_path, "pasperu")
econ_path <- file.path(datain_path, "econin")
other_path <- file.path(datain_path, "otherin")

# Data out
defoout_path <- file.path(dataout_path, "deforestationout")
econout_path <- file.path(dataout_path, "economicout")
otherout_path <- file.path(dataout_path, "otherout")
figures_path <- file.path(dataout_path, "figures")

#...............................................................................
cat("Script (Peru.00.Master.R) completed\n")
#...............................................................................







#...............................................................................
# Script : Peru.01.Data_construction.R
# Project:      Peru PAs
# Aim:          Construct all the databases for the analyses of this study
#
#
# Outputs:
#  1) DB of percent protected per district (ubigeo code) (output_percent_protected.csv)
#  2) DB of economic outcomes (panel_final.csv)
#  3) DB of deforestation (full_panel.csv)

#...............................................................................
# 0. Setup ----
#...............................................................................
if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  sf, dplyr, haven, ggplot2, readr, readxl, tidyr,
  modelsummary, elevatr, raster, terra, exactextractr,
  sp, geodata, rnaturalearth, fixest, rgee, stringr,
  scales, zoo, MatchIt, did, data.table, DBI, duckdb
)

main_path <- "/Users/cyp/Library/CloudStorage/OneDrive-UniversitéParis1Panthéon-Sorbonne/Paper M2 Paris/Peruall"
scripts_path <- file.path(main_path, "scripts")

source(file.path(scripts_path, "Peru.00.Master.R"))

#...............................................................................
# 1. Creation DB percent protected ----
#...............................................................................
#First WDPA pure db

initial <- read_csv(file.path(pas_path, "WDPA.csv"))
View(initial)
# I import the pas and districts shapefile, reproject in 32718 (better for meters), and compute PAs and Percents
# 1. Read data
pas <- st_read(file.path(pas_path, "Mergedrightprojection.gpkg"))
districts <- st_read(file.path(districts_path, "districtperu102033.gpkg"))

districts <- districts %>%
  rename(ubigeo = adm3_pcode) %>%
  st_transform(32718)
districts$ubigeo <- as.character(districts$ubigeo)

districts <- districts %>%
  mutate(
    area_total = as.numeric(st_area(.))  # in m²
  )
pas <- pas %>%
  st_transform(32718)

pas$STATUS_YR <- as.numeric(pas$STATUS_YR)
years <- 2004:2024
results <- list()
for (y in years) {
  
  cat("Processing year:", y, "\n")
  PA_y <- pas %>%
    filter(!is.na(STATUS_YR) & STATUS_YR <= y)
  if (nrow(PA_y) == 0) {
    df <- districts %>%
      st_drop_geometry() %>%
      dplyr::select(ubigeo, area_total) %>%
      mutate(
        year = y,
        area_pa = 0,
        pa_share = 0
      )
  } else {
    PA_union <- st_union(PA_y)
    inter <- st_intersection(districts, PA_union)
    inter$area_pa <- as.numeric(st_area(inter))
    pa_area <- inter %>%
      st_drop_geometry() %>%
      group_by(ubigeo) %>%
      summarise(
        area_pa = sum(area_pa),
        .groups = "drop"
      )
    df <- districts %>%
      st_drop_geometry() %>%
      dplyr::select(ubigeo, area_total) %>%
      left_join(pa_area, by = "ubigeo") %>%
      mutate(
        area_pa = ifelse(is.na(area_pa), 0, area_pa),
        pa_share = area_pa / area_total,
        year = y
      ) %>%
      dplyr::select(ubigeo, year, area_total, area_pa, pa_share)
  }
  results[[as.character(y)]] <- df
}
pa_panel <- bind_rows(results)

write.csv(
  pa_panel,
  file.path(otherout_path, "output_percent_protected.csv"),
  row.names = FALSE
)

output_percent_protected <- read_csv(file.path(otherout_path, "output_percent_protected.csv"))
View(output_percent_protected)


#...............................................................................
#2) Creation DB economic outcomes ENAHO ----
#...............................................................................

# I import HH data (outcomes from ENAHO) from 2004 to 2024.


Sum2024 <- read_csv(
  file.path(econ_path, "Sumaria-2024.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2024a <- Sum2024 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2023 <- read_csv(
  file.path(econ_path, "Sumaria-2023.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2023a <- Sum2023 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2022 <- read_csv(
  file.path(econ_path, "Sumaria-2022.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2022a <- Sum2022 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2021 <- read_csv(
  file.path(econ_path, "Sumaria-2021.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2021a <- Sum2021 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2020 <- read_csv(
  file.path(econ_path, "Sumaria-2020.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2020a <- Sum2020 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2019 <- read_csv(
  file.path(econ_path, "Sumaria-2019.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2019a <- Sum2019 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2018 <- read_csv(
  file.path(econ_path, "Sumaria-2018.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2018a <- Sum2018 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2017 <- read_csv(
  file.path(econ_path, "Sumaria-2017.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2017a <- Sum2017 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2016 <- read_csv(
  file.path(econ_path, "Sumaria-2016.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2016a <- Sum2016 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2015 <- read_csv(
  file.path(econ_path, "Sumaria-2015.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2015a <- Sum2015 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2014 <- read_csv(
  file.path(econ_path, "Sumaria-2014.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2014a <- Sum2014 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2013 <- read_csv(
  file.path(econ_path, "Sumaria-2013.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2013a <- Sum2013 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2012 <- read_csv(
  file.path(econ_path, "Sumaria-2012.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2012a <- Sum2012 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2011 <- read_csv(
  file.path(econ_path, "Sumaria-2011.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2011a <- Sum2011 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2010 <- read_csv(
  file.path(econ_path, "Sumaria-2010.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2010a <- Sum2010 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,pobreza, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2009 <- read_csv(
  file.path(econ_path, "Sumaria-2009.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2009a <- Sum2009 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2008 <- read_csv(
  file.path(econ_path, "Sumaria-2008.csv"),
  locale = locale(encoding = "Latin1")
)

Sum2008a <- Sum2008 %>%
  dplyr::select(AÑO, UBIGEO, MIEPERHO, TOTMIEHO,POBREZA, GASHOG2D, GASHOG1D, INGHOG2D, INGMO2HD, FACTOR07)

#

Sum2007 <- read_dta(
  file.path(econ_path, "Sumaria-2007.dta"))

Sum2007a <- Sum2007 %>%
  dplyr::select(aÑo, ubigeo, mieperho, totmieho,pobreza, gashog2d, gashog1d, inghog2d, ingmo2hd, factor07)

#

Sum2006 <- read_dta(
  file.path(econ_path, "Sumaria-2006.dta"))

Sum2006a <- Sum2006 %>%
  dplyr::select(aÑo, ubigeo, mieperho, totmieho,pobreza, gashog2d, gashog1d, inghog2d, ingmo2hd, factor07)

#

Sum2005 <- read_dta(
  file.path(econ_path, "Sumaria-2005.dta"))

Sum2005a <- Sum2005 %>%
  dplyr::select(aÑo, ubigeo, mieperho, totmieho,pobreza, gashog2d, gashog1d, inghog2d, ingmo2hd, factor07)

#

Sum2004 <- read_dta(
  file.path(econ_path, "Sumaria-2004.dta"))

Sum2004a <- Sum2004 %>%
  dplyr::select(aÑo, ubigeo, mieperho, totmieho,pobreza, gashog2d, gashog1d, inghog2d, ingmo2hd, factor07)

#

#2b) Merging HH outcomes

list_a <- list(
  Sum2024a, Sum2023a, Sum2022a, Sum2021a, Sum2020a,
  Sum2019a, Sum2018a, Sum2017a, Sum2016a, Sum2015a,
  Sum2014a, Sum2013a, Sum2012a, Sum2011a, Sum2010a,
  Sum2009a, Sum2008a, Sum2007a, Sum2006a, Sum2005a,
  Sum2004a
)

list_a <- lapply(list_a, function(df) {
  names(df) <- tolower(names(df))
  
  df %>%
    mutate(
      año      = as.numeric(año),
      ubigeo   = as.character(ubigeo),
      mieperho = as.numeric(mieperho),
      totmieho = as.numeric(totmieho),
      pobreza  = as.numeric(pobreza),
      gashog2d = as.numeric(gashog2d),
      gashog1d = as.numeric(gashog1d),
      inghog2d = as.numeric(inghog2d),
      ingmo2hd = as.numeric(ingmo2hd)
    )
})

Sum_all <- bind_rows(list_a)

Sum_all <- Sum_all %>%
  arrange(año)

Sum_all <- Sum_all %>%
  rename(year = `año`)


write.csv(
  Sum_all,
  file = file.path(econout_path, "Sum_all.csv"),
  row.names = FALSE
)

#2c) Merging percent protected (1) with HH outcomes (2b)


panel_final <- Sum_all %>%
  left_join(output_percent_protected, by = c("ubigeo", "year"))

panel_final <- panel_final %>%
  filter(!is.na(pa_share))

#Five districts (571 observations, 0.09% of the sample) could not be matched to the spatial dataset due to administrative inconsistencies and are excluded.
#Creating log consumption
panel_final$log_gashog2d <- log(panel_final$gashog2d)
panel_final$log_inghog2d <- log(panel_final$inghog2d)

panel_final <- panel_final %>%
  filter(year <= 2023) %>%
  mutate(
    poor   = as.integer(pobreza <= 2),
    region = substr(ubigeo, 1, 2)
  )


write.csv(
  panel_final,
  file.path(otherout_path, "panel_final.csv"),
  row.names = FALSE
)



#...............................................................................
# 3. Creation of deforestation DB ----
#...............................................................................

#Importing and binding everything for creating deforestation panel
#Cohort year : The year a pixel first becomes part of a Protected Area (PA)
#Treated: A binary variable indicating whether the pixel is currently under protection a given year
#Ever-treated: A binary variable indicating whether a pixel will ever be treated at any point in the panel. (Control group = 0, treated =1)
#Event-time: Years relative to the pixel’s cohort year (first treatment).

#...............................................................................
# I build a pixel x year panel (13.5M rows) from GEE exports.
# GEE exports contain a binary pa_share (0/1) — we replace it with
# the continuous district-level pa_share from output_percent_protected.
# To do so I spatially assign each pixel to a district (ubigeo),
# then merge pa_share on ubigeo x year.
#...............................................................................
###THIS PART HAS BEEN DONE ON GEE (JAVASCRIPT) ---- 
# That gets Hansen pixels at a native 30*30m resolution and aggregate them into 1*1km.
// ---------------------------------------------------------------------
  // 0. DATA
// ---------------------------------------------------------------------
  //Load Hansen forest change dataset and Protected Areas (PA) feature collection.

var peru = ee.FeatureCollection('USDOS/LSIB_SIMPLE/2017')
.filter(ee.Filter.eq('country_na', 'Peru'));
var peruGeom = peru.geometry();

var hansen  = ee.Image('UMD/hansen/global_forest_change_2023_v1_11');
var pa      = ee.FeatureCollection('projects/peru-488812/assets/PAs_Peru_WGS84');

var tc2000   = hansen.select('treecover2000');
var lossyear = hansen.select('lossyear');
var baseProj = tc2000.projection();   // Hansen native ~30m projection

// ---------------------------------------------------------------------
  // 1. MASTER PROJECTION
// Hansen native CRS scaled to 1km — no degree/metre mismatch
// Use Hansen 30m native CRS, but scaled to 1 km for analysis:
  // ---------------------------------------------------------------------
  var proj1km = baseProj.atScale(1000);

// ---------------------------------------------------------------------
  // 2. STABLE INTEGER PIXEL INDEX
// Guarantees stable identifiers across years.
// Integers are exact — no floating point drift across years
// ---------------------------------------------------------------------
  var pixelCoords = ee.Image.pixelCoordinates(proj1km);
var pixelIndex  = pixelCoords.select('x').int32().rename('pixel_col')
.addBands(
  pixelCoords.select('y').int32().rename('pixel_row'));

// ---------------------------------------------------------------------
  // 3. FOREST BASELINE (30m -> 1km)
// Mean share of forested 30m pixels within each 1km cell
// Threshold > 0.5 means majority of the 1km cell was forested in 2000
// ---------------------------------------------------------------------
  var forest_mask_30m = tc2000.gte(30);

var forested_1km = tc2000.gte(30)
.setDefaultProjection(baseProj)
.reduceResolution({ reducer: ee.Reducer.mean(), maxPixels: 4096 })
.reproject(proj1km)
.rename('forested_2000');

// ---------------------------------------------------------------------
  // 4. PROTECTED AREAS
// Excluded: gazetted before 2004 or after 2023 (dropped from sample)
// Study:    gazetted 2004-2023 (treated units, staggered by cohort)
// ---------------------------------------------------------------------
  var pa_excluded = pa.filter(ee.Filter.or(
    ee.Filter.lt('STATUS_YR', 2004),
    ee.Filter.gt('STATUS_YR', 2023)
  ));

var pa_study = pa.filter(ee.Filter.and(
  ee.Filter.gte('STATUS_YR', 2004),
  ee.Filter.lte('STATUS_YR', 2023)
));

// Pixels inside excluded PAs — removed from sample entirely
var excluded_mask = pa_excluded
.map(function(f) { return f.set('v', 1); })
.reduceToImage(['v'], ee.Reducer.max())
.unmask(0)
.gt(0)
.reproject(proj1km);

// Cohort year: year PA was gazetted (0 for never-treated pixels)
var cohort = pa_study
.reduceToImage(['STATUS_YR'], ee.Reducer.min())
.unmask(0)
.reproject(proj1km)
.rename('cohort_year');

// ---------------------------------------------------------------------
  // 5. FIXED GRID (built once, reused every year)
// Only pixels that are:
  //   - majority forested in 2000 (>50% of 30m pixels with cover >= 30%)
//   - not inside an excluded PA
// Sampled in proj1km to match Hansen native grid exactly
// ---------------------------------------------------------------------
  var valid_mask = forested_1km.gt(0.5).and(excluded_mask.not());

var fixedGrid = forested_1km
.addBands(cohort)
.addBands(pixelIndex)
.updateMask(valid_mask)
.clip(peruGeom)
.sample({
  region:     peruGeom,
  scale:      1000,
  projection: proj1km,    // Hansen native — no degree/metre mismatch
  geometries: true,       // kept for reduceRegions() in yearly loop
  tileScale:  4
})
.map(function(f) {
  var col = ee.Number(f.get('pixel_col')).int32();
  var row = ee.Number(f.get('pixel_row')).int32();
  return f.set({
    'pixel_id': ee.String(col).cat('_').cat(ee.String(row)),
    'longitude': f.geometry().coordinates().get(0),
    'latitude':  f.geometry().coordinates().get(1)
  });
});

print('Fixed grid — total eligible pixels:', fixedGrid.size());

// Export fixed grid as panel spine (useful for QC in R)
Export.table.toDrive({
  collection:      fixedGrid,
  description:     'peru_fixed_grid',
  folder:          'GEE_Peru_Panel',
  fileNamePrefix:  'peru_fixed_grid',
  fileFormat:      'CSV',
  selectors: [
    'pixel_id', 'pixel_col', 'pixel_row',
    'longitude', 'latitude', 'forested_2000', 'cohort_year'
  ]
});

// ---------------------------------------------------------------------
  // 6. YEARLY LOOP (2004 - 2023)
// For each year, extract time-varying variables at fixed grid points
//forest_loss — share of 30m pixels that lost forest that year (0 if none, never NA)
//pa_share — share of 1km cell covered by an active PA
//treated — binary, is this pixel inside an active PA this year?
  //ever_treated — binary, will this pixel ever be treated?
  //event_time — years since/until gazettement (NA for never-treated pixels)
// ---------------------------------------------------------------------
  var years = ee.List.sequence(2004, 2023);

years.getInfo().forEach(function(year) {
  
  // A. Forest loss share
  // .unmask(0) ensures pixels with no loss get 0, not NA
  var loss_share = lossyear
  .updateMask(forest_mask_30m)
  .eq(year - 2000)
  .setDefaultProjection(baseProj)
  .reduceResolution({ reducer: ee.Reducer.mean(), maxPixels: 4096 })
  .unmask(0)              // no loss in this cell = 0, not NA
  .reproject(proj1km)
  .rename('forest_loss');
  
  // B. PA treatment variables
  var pa_active = cohort.gt(0).and(cohort.lte(year));
  
  // Share of 1km cell covered by an active PA this year
  var pa_share = pa_active
  .unmask(0)
  .reproject(proj1km)
  .rename('pa_share');
  
  // Binary: is this pixel inside an active PA this year?
    var treated = pa_active
  .reproject(proj1km)
  .rename('treated');
  
  // Binary: will this pixel ever be treated across all years?
    var ever_treated = cohort.gt(0)
  .reproject(proj1km)
  .rename('ever_treated');
  
  // Years since/until protection (NA for never-treated pixels)
  var event_time = ee.Image.constant(year)
  .subtract(cohort)
  .updateMask(cohort.gt(0))   // NA where cohort_year = 0
  .reproject(proj1km)
  .rename('event_time');
  
  // C. Stack all yearly bands
  var yearlyImage = loss_share
  .addBands(pa_share)
  .addBands(treated)
  .addBands(ever_treated)
  .addBands(event_time);
  
  // D. Extract at fixed grid points
  // reduceRegions with proj1km guarantees pixel-perfect alignment
  var fc = yearlyImage
  .reduceRegions({
    collection: fixedGrid,
    reducer:    ee.Reducer.first(),
    scale:      1000,
    crs:        proj1km,    // same grid as images — no alignment drift
    tileScale:  4
  })
  .map(function(f) { return f.set('year', year); });
  
  // E. Export
  Export.table.toDrive({
    collection:     fc,
    description:    'peru_panel_' + year,
    folder:         'GEE_Peru_Panel',
    fileNamePrefix: 'peru_panel_' + year,
    fileFormat:     'CSV',
    selectors: [
      'pixel_id', 'pixel_col', 'pixel_row', 'longitude', 'latitude',
      'year', 'forested_2000', 'forest_loss', 'pa_share',
      'cohort_year', 'treated', 'ever_treated', 'event_time'
    ]
  });
  
  print('Queued:', year);
});




###End of the GEE part ----




# 1. Import and bind yearly CSVs from GEE
files <- list.files(path = defo_path, 
                    pattern = "peru_panel.*\\.csv$", 
                    full.names = TRUE)
full_panel <- rbindlist(lapply(files, fread))

# 2. Get one coordinate per pixel (677k unique pixels)
# We only need unique coordinates for the spatial join —
# much faster than joining on 13.5M rows
unique_coords <- full_panel[, .(longitude = first(longitude), 
                                latitude  = first(latitude)), 
                            by = pixel_id]

# 3. Convert pixel coordinates to sf points
# GEE exports coordinates in WGS84 (4326)
pts_sf <- st_as_sf(unique_coords,
                   coords = c("longitude", "latitude"),
                   crs = 4326)

# 4. Load districts shapefile
# This shapefile has adm3_pcode = ubigeo (6-digit Peruvian district code)
# Reproject to 4326 to match pixel coordinates
dis <- st_read(file.path(districts_path, "districtperu102033.gpkg")) %>%
  rename(ubigeo = adm3_pcode) %>%
  dplyr::select(ubigeo, geom) %>%
  st_transform(4326)

# 5. Spatial join: assign ubigeo to each pixel
# st_nearest_feature ensures every pixel gets a district,
pts_ubigeo <- st_join(pts_sf, dis, join = st_nearest_feature) %>%
  st_drop_geometry() %>%
  as.data.table() %>%
  dplyr::select(pixel_id, ubigeo)

# 6. Merge ubigeo into full_panel via pixel_id
# This adds one ubigeo per pixel, broadcasted across all 20 years
full_panel <- merge(full_panel, pts_ubigeo, by = "pixel_id", all.x = TRUE)

# 7. Remove binary GEE pa_share
# I replace it with the continuous district-level share from Section 1.
full_panel[, pa_share := NULL]

# 8. Load district-level pa_share
# str_pad restores 6-digit format.
pa_panel <- fread(file.path(otherout_path, "output_percent_protected.csv"))
pa_panel[, ubigeo := stringr::str_pad(as.character(ubigeo), 
                                      width = 6, pad = "0")]

# Harmonize types before merging
full_panel[, ubigeo := as.character(ubigeo)]

# 9. Merge continuous pa_share on ubigeo x year
full_panel <- merge(
  full_panel,
  pa_panel[, .(ubigeo, year, pa_share)],
  by    = c("ubigeo", "year"),
  all.x = TRUE
)
full_panel[, region := substr(ubigeo, 1, 2)]

# 10. Checks
cat("NA in ubigeo:",   sum(is.na(full_panel$ubigeo)),   "\n")
cat("NA in pa_share:", sum(is.na(full_panel$pa_share)), "\n")
cat("pa_share range:", range(full_panel$pa_share, na.rm = TRUE), "\n")
cat("Rows:",           nrow(full_panel),                "\n")

# 11. Save
fwrite(full_panel, file.path(otherout_path, "full_panel.csv"))


#...............................................................................
# 4. Creation of district_panel (socioeconomic regressions) ----
#...............................................................................

#Aggregate per district
cohort_map <- panel_final %>%
  group_by(ubigeo) %>%
  summarise(
    cohort_year = ifelse(any(pa_share > 0),
                         min(year[pa_share > 0]),
                         0),
    .groups = "drop"
  )

district_panel <- panel_final %>%
  group_by(ubigeo, year) %>%
  summarise(
    mean_poor    = weighted.mean(poor,         factor07, na.rm = TRUE),
    mean_log_exp = weighted.mean(log_gashog2d, factor07, na.rm = TRUE),
    mean_log_inc = weighted.mean(log_inghog2d, factor07, na.rm = TRUE),
    pa_share     = mean(pa_share, na.rm = TRUE),
    region       = first(region),
    .groups      = "drop"
  ) %>%
  left_join(cohort_map, by = "ubigeo") %>%
  mutate(
    cohort_year_cs = as.numeric(cohort_year),
    ubigeo_num     = as.integer(as.factor(ubigeo))
  )



#Removing really small cohorts for CS estimator
district_panel <- district_panel %>%
  filter(!cohort_year_cs %in% c(2008, 2012, 2022, 2023))




#...............................................................................
# Script: Peru.01.Regressions.R
# Project:      Peru PAs
# Aim:          Regressing everything (on deforestation and socioeconomic outcomes)
# Forest loss (per pixel)
# Log income, log expenditures
# Heterogeneity analysis
# 
# The CS for deforestation has been entirely done on Onyxia, for more GOs and RAM
#...............................................................................
# 0. Setup ----
#...............................................................................

# Install pacman if needed
if (!require("pacman")) install.packages("pacman")

# Load all packages (install if missing)
pacman::p_load(
  sf, dplyr, haven, ggplot2, readr, readxl, tidyr,
  modelsummary, elevatr, raster, terra, exactextractr,
  sp, geodata, rnaturalearth, fixest, rgee, stringr,
  scales, zoo, MatchIt, did, data.table, patchwork
)

source(file.path(scripts_path, "Peru.00.Master.R"))

full_panel <- read_csv(file.path(otherout_path, "full_panel.csv"))
panel_final <- read_csv(file.path(otherout_path, "panel_final.csv"))
# ..............................................................................
#1) Empirical Strategy - Deforestation regressions, TWFE ----
# ..............................................................................

#TWFE defo
twfe <- feols(
  forest_loss ~ pa_share | pixel_id + year,
  data = full_panel,
  cluster = ~pixel_id
)

summary(twfe)


#TWFE region*year
twfe_final <- feols(
  forest_loss ~ pa_share | pixel_id + region^year,
  data = full_panel,
  cluster = ~region
)

summary(twfe_final)

# ..............................................................................
#1b) Empirical Strategy - Deforestation CS Onyxia  ---- 
# ..............................................................................
#CS
##################################This part has been done on onyxia

if (!require("pacman")) install.packages("pacman")

# Load all packages (install if missing)
pacman::p_load(
  sf, dplyr, haven, ggplot2, readr, readxl, tidyr,
  modelsummary, elevatr, raster, terra, exactextractr,
  sp, geodata, rnaturalearth, fixest, rgee, stringr,
  scales, zoo, MatchIt, did, data.table, patchwork
)

data <- fread("full_panel.csv")
View(data)
panel_subset <- copy(data)


View(panel_subset)

panel_subset[, pixel_id_num := as.integer(as.factor(pixel_id))]
panel_subset[, gname_did    := cohort_year]
panel_subset[, gname_did     := as.numeric(cohort_year)]
panel_subset[, pixel_id_num  := as.integer(as.factor(pixel_id))]




#CHECKS BEFORE REGRESSION
# Cohort distribution
cat("── Cohort distribution ──\n")
print(panel_subset[, .(pixels = uniqueN(pixel_id_num)),
                   by = gname_did][order(gname_did)])

# Panel dimensions
cat(sprintf("\nTotal pixel-year obs : %d\n", nrow(panel_subset)))
cat(sprintf("Unique pixels        : %d\n",  uniqueN(panel_subset$pixel_id_num)))
cat(sprintf("Years                : %d to %d\n",
            min(panel_subset$year), max(panel_subset$year)))

# NA check on key variables
cat("\nNA check:\n")
print(panel_subset[, lapply(.SD, function(x) sum(is.na(x))),
                   .SDcols = c("pixel_id_num", "year", "gname_did",
                               "forest_loss", "pa_share", "ubigeo", "region")])

# pa_share range
cat("\npa_share range:", range(panel_subset$pa_share, na.rm = TRUE), "\n")

# forest_loss range
cat("forest_loss range:", range(panel_subset$forest_loss, na.rm = TRUE), "\n")

# treated vs pa_share consistency check
cat("\nConsistency check treated vs pa_share:\n")
print(panel_subset[, .(
  treated_1_pa_0 = sum(treated == 1 & pa_share == 0),
  treated_0_pa_1 = sum(treated == 0 & pa_share >  0),
  both_0         = sum(treated == 0 & pa_share == 0),
  both_positive  = sum(treated == 1 & pa_share >  0)
)])

# Never-treated pixels (control group)
cat("\nNever-treated pixels (gname_did == 0):",
    uniqueN(panel_subset[gname_did == 0, pixel_id_num]), "\n")
cat("Ever-treated pixels (gname_did > 0): ",
    uniqueN(panel_subset[gname_did > 0,  pixel_id_num]), "\n")

#CS
cs_full <- att_gt(
  yname         = "forest_loss",
  tname         = "year",
  idname        = "pixel_id_num",
  gname         = "gname_did",
  data          = panel_subset,
  panel         = FALSE,
  control_group = "nevertreated",
  clustervars   = "pixel_id_num",
  bstrap        = TRUE,
  cband         = TRUE,
  biters        = 1000,
  print_details = FALSE
)

# Aggregations
agg_simple <- aggte(cs_full, type = "simple")
agg_es     <- aggte(cs_full, type = "dynamic", na.rm = TRUE)
agg_group  <- aggte(cs_full, type = "group")
summary(agg_simple)
summary(agg_es)
summary(agg_group)

saveRDS(agg_simple, "agg_simple.rds")
saveRDS(agg_es,     "agg_es.rds")
saveRDS(agg_group,  "agg_group.rds")





# ..............................................................................
#1c) Empirical Strategy - CS Placebo  ---- 
# ..............................................................................


#PLACEBO
set.seed(42)
never_treated_ids <- unique(panel_subset[gname_did == 0, pixel_id_num])

# Use 30% subsample — statistically valid, computationally tractable
subsample_ids <- sample(never_treated_ids,
                        size    = round(0.3 * length(never_treated_ids)),
                        replace = FALSE)

observed_gyears <- panel_subset[gname_did > 0,
                                .(gname_did = first(gname_did)),
                                by = pixel_id_num]$gname_did

fake_map <- data.table(
  pixel_id_num = subsample_ids,
  gname_fake   = sample(observed_gyears,
                        length(subsample_ids),
                        replace = TRUE)
)

placebo_panel <- merge(
  panel_subset[pixel_id_num %in% subsample_ids & gname_did == 0],
  fake_map,
  by = "pixel_id_num"
)
placebo_panel[, gname_did  := as.numeric(gname_fake)]
placebo_panel[, gname_fake := NULL]

# Split: 80% fake-treated, 20% true never-treated controls
n_ctrl       <- round(0.2 * length(subsample_ids))
ctrl_ids     <- sample(subsample_ids, n_ctrl, replace = FALSE)
placebo_ctrl <- panel_subset[pixel_id_num %in% ctrl_ids & gname_did == 0]

placebo_panel   <- placebo_panel[!pixel_id_num %in% ctrl_ids]
placebo_panel   <- rbind(placebo_panel, placebo_ctrl)

cat("Never-treated controls:", uniqueN(placebo_panel[gname_did == 0, pixel_id_num]), "\n")
cat("Fake-treated pixels:",    uniqueN(placebo_panel[gname_did > 0,  pixel_id_num]), "\n")

cs_placebo <- att_gt(
  yname         = "forest_loss",
  tname         = "year",
  idname        = "pixel_id_num",
  gname         = "gname_did",
  data          = placebo_panel,
  panel         = FALSE,
  control_group = "nevertreated",
  clustervars   = "pixel_id_num",
  bstrap        = TRUE,
  cband         = TRUE,
  biters        = 1000,
  print_details = FALSE
)

agg_es_placebo <- aggte(cs_placebo, type = "dynamic", na.rm = TRUE)
summary(agg_es_placebo)


#PLOTS

es_theme <- function() {
  theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.line          = element_line(color = "grey80"),
      axis.ticks         = element_line(color = "grey80"),
      plot.title         = element_text(size = 11, face = "bold", hjust = 0.5),
      axis.title         = element_text(size = 10),
      axis.text          = element_text(size = 9),
      legend.text        = element_text(size = 9)
    )
}
#Combined real vs placebo plot

extract_es <- function(agg, label) {
  data.frame(
    event_time = agg$egt,
    att        = agg$att.egt,
    se         = agg$se.egt,
    sample     = label
  )
}

es_df <- rbind(
  extract_es(agg_es,         "Real treatment"),
  extract_es(agg_es_placebo, "Placebo")
)

es_df$ci_lo  <- es_df$att - 1.96 * es_df$se
es_df$ci_hi  <- es_df$att + 1.96 * es_df$se
es_df$period <- ifelse(es_df$event_time < 0, "Pre-treatment", "Post-treatment")
es_df$period <- factor(es_df$period, levels = c("Pre-treatment", "Post-treatment"))

#Plot 1: Real treatment
p_real <- ggplot(es_df[es_df$sample == "Real treatment", ],
                 aes(x = event_time, y = att,
                     color = period, shape = period)) +
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
  geom_vline(xintercept = -0.5, linewidth = 0.4,
             linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                width = 0.3, linewidth = 0.4) +
  geom_point(size = 2.5) +
  scale_color_manual(
    values = c("Pre-treatment"  = "#888780",
               "Post-treatment" = "#1D9E75")
  ) +
  scale_shape_manual(
    values = c("Pre-treatment"  = 1,
               "Post-treatment" = 16)
  ) +
  labs(
    title = "(a) CS event study — real treatment",
    x     = "Years relative to PA designation",
    y     = "ATT (forest loss, pp)",
    color = NULL, shape = NULL,
    caption = "Never-treated controls. Doubly robust."
  ) +
  es_theme() +
  theme(legend.position = "bottom")

# Plot 2: Placebo
p_placebo <- ggplot(es_df[es_df$sample == "Placebo", ],
                    aes(x = event_time, y = att,
                        color = period, shape = period)) +
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
  geom_vline(xintercept = -0.5, linewidth = 0.4,
             linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                width = 0.3, linewidth = 0.4) +
  geom_point(size = 2.5) +
  scale_color_manual(
    values = c("Pre-treatment"  = "#888780",
               "Post-treatment" = "#1D9E75")
  ) +
  scale_shape_manual(
    values = c("Pre-treatment"  = 1,
               "Post-treatment" = 16)
  ) +
  labs(
    title   = "(b) Placebo test — fake treatment",
    x       = "Years relative to PA designation",
    y       = "ATT (forest loss, pp)",
    color   = NULL, shape = NULL,
    caption = "Fake years assigned to never-treated pixels."
  ) +
  es_theme() +
  theme(legend.position = "bottom")

combined <- p_real + p_placebo +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave("CS_deforestation_placebo.pdf",
       plot = combined, width = 12, height = 4.5)
cat("Saved: CS_deforestation_placebo.pdf\n")


#Baseline 1: for TWFE (continuous pa_share)
# Untreated pixel-years (pa_share == 0)
baseline_twfe <- panel_subset[pa_share == 0, mean(forest_loss, na.rm = TRUE)]
cat("Baseline TWFE (pa_share = 0):", baseline_twfe, "\n")
cat("As %:", round(baseline_twfe * 100, 4), "%\n")

#Baseline 2: for CS (binary treated)
# Never-treated pixel-years (treated == 0 & ever_treated == 0)
baseline_cs <- panel_subset[ever_treated == 0, mean(forest_loss, na.rm = TRUE)]
cat("Baseline CS (never-treated):", baseline_cs, "\n")
cat("As %:", round(baseline_cs * 100, 4), "%\n")


# ..............................................................................
#1d) ONYXIA: Empirical Strategy - Deforestation regressions, Heterogeneity AMAZON  ---- 
# ..............................................................................

# Strict Amazon definition (correct INEI codes)
# 01:Amazonas, 16:Loreto, 17:Madre de Dios, 22:San Martín, 25:Ucayali
amazon_codes <- c("01", "16", "17", "22", "25")

data <- fread("full_panel.csv")
data <- data[!is.na(cohort_year) & cohort_year != Inf]
data[, pixel_id_num := as.integer(as.factor(pixel_id))]
data[, gname_did    := as.integer(cohort_year)]
data[, amazon       := ifelse(region %in% amazon_codes, 1, 0)]

# Check classification
cat("Amazon pixels:     ", uniqueN(data[amazon == 1, pixel_id_num]), "\n")
cat("Non-Amazon pixels: ", uniqueN(data[amazon == 0, pixel_id_num]), "\n")

# Drop always-treated units
min_year <- min(data$year, na.rm = TRUE)
data <- data[gname_did > min_year | gname_did == 0]

results_amz_defo <- list()

for (grp in c("amazon", "non_amazon")) {
  cat(sprintf("\n── Estimating: %s ──\n", grp))
  grp_val <- ifelse(grp == "amazon", 1, 0)
  
  sub <- data[amazon == grp_val] %>% as.data.frame()
  
  cat(sprintf("  Treated: %d | Never-treated: %d | Obs: %d\n",
              n_distinct(sub$pixel_id_num[sub$gname_did > 0]),
              n_distinct(sub$pixel_id_num[sub$gname_did == 0]),
              nrow(sub)))
  
  results_amz_defo[[grp]] <- tryCatch({
    att_gt(
      yname                  = "forest_loss",
      tname                  = "year",
      idname                 = "pixel_id_num",
      gname                  = "gname_did",
      data                   = sub,
      panel                  = FALSE,
      control_group          = "nevertreated",
      est_method             = "dr",
      clustervars            = "pixel_id_num",
      bstrap                 = FALSE,
      cband                  = FALSE,
      faster_mode            = FALSE,
      allow_unbalanced_panel = TRUE,
      print_details          = FALSE
    )
  }, error = function(e) {
    cat("  Error:", e$message, "\n"); NULL
  })
  rm(sub); gc()
}

# Aggregate
agg_simple_defo <- lapply(results_amz_defo, function(x) {
  if (!is.null(x)) tryCatch(aggte(x, type = "simple",  na.rm = TRUE), error = function(e) NULL) else NULL
})

agg_dyn_defo <- lapply(results_amz_defo, function(x) {
  if (!is.null(x)) tryCatch(aggte(x, type = "dynamic", na.rm = TRUE), error = function(e) NULL) else NULL
})

# Summary
cat("\n── Amazon ──\n");             summary(agg_simple_defo$amazon)
cat("\n── Non-Amazon ──\n");         summary(agg_simple_defo$non_amazon)
cat("\n── Amazon dynamic ──\n");     summary(agg_dyn_defo$amazon)
cat("\n── Non-Amazon dynamic ──\n"); summary(agg_dyn_defo$non_amazon)

# Save
saveRDS(agg_simple_defo, "agg_simple_defo_amazon_strict.rds")
saveRDS(agg_dyn_defo,    "agg_dyn_defo_amazon_strict.rds")
cat("Saved RDS files.\n")

# Obs counts and baseline
for (grp in c("amazon", "non_amazon")) {
  grp_val <- ifelse(grp == "amazon", 1, 0)
  baseline <- data[amazon == grp_val & gname_did == 0, mean(forest_loss, na.rm = TRUE)]
  cat(sprintf("\n── %s ──\n", grp))
  cat("Treated pixels:      ", uniqueN(data[amazon == grp_val & gname_did > 0,  pixel_id_num]), "\n")
  cat("Never-treated pixels:", uniqueN(data[amazon == grp_val & gname_did == 0, pixel_id_num]), "\n")
  cat("Total pixel-year obs:", nrow(data[amazon == grp_val]), "\n")
  cat(sprintf("Baseline forest loss: %.4f (%.2f%%)\n", baseline, baseline * 100))
}

# Plot
es_theme <- function() {
  theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor    = element_blank(),
      panel.grid.major.x  = element_blank(),
      axis.line           = element_line(color = "grey80"),
      axis.ticks          = element_line(color = "grey80"),
      plot.title          = element_text(size = 11, face = "bold", hjust = 0.5),
      axis.title          = element_text(size = 10),
      axis.text           = element_text(size = 9),
      legend.text         = element_text(size = 9)
    )
}

es_rows <- list()
for (grp in names(agg_dyn_defo)) {
  obj <- agg_dyn_defo[[grp]]
  if (is.null(obj)) next
  es_rows[[grp]] <- data.frame(
    event_time = obj$egt,
    att        = obj$att.egt,
    se         = obj$se.egt,
    group      = grp
  )
}

es_df <- do.call(rbind, es_rows)
es_df$ci_lo  <- es_df$att - 1.96 * es_df$se
es_df$ci_hi  <- es_df$att + 1.96 * es_df$se
es_df$period <- factor(
  ifelse(es_df$event_time < 0, "Pre-treatment", "Post-treatment"),
  levels = c("Pre-treatment", "Post-treatment")
)
es_df$group <- factor(es_df$group,
                      levels = c("amazon", "non_amazon"),
                      labels = c("Amazon", "Non-Amazon"))

# Find all unique periods, drop the first two, and filter the dataset
all_periods <- sort(unique(es_df$event_time[!is.na(es_df$event_time)]))
periods_to_keep <- all_periods[-(1:2)] 
es_df <- es_df[es_df$event_time %in% periods_to_keep, ]

# Keep original confidence interval capping
es_df$ci_lo <- pmax(es_df$ci_lo, -0.05)
es_df$ci_hi <- pmin(es_df$ci_hi,  0.05)


# Generate the plot
p <- ggplot(
  es_df[!is.na(es_df$att), ],
  aes(x = event_time, y = att, color = period, shape = period)
) +
  geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
  geom_vline(xintercept = -0.5, linewidth = 0.4,
             linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                width = 0.3, linewidth = 0.4) +
  geom_point(size = 2) +
  scale_x_continuous(
    breaks = seq(min(es_df$event_time, na.rm = TRUE), 
                 max(es_df$event_time, na.rm = TRUE), 
                 by = 2)
  ) +
  scale_color_manual(values = c("Pre-treatment" = "#888780",
                                "Post-treatment" = "#1D9E75")) +
  scale_shape_manual(values = c("Pre-treatment" = 1,
                                "Post-treatment" = 16)) +
  facet_wrap(~ group, nrow = 1) +
  labs(
    x     = "Years relative to PA designation",
    y     = "ATT (forest loss)",
    color = NULL,
    shape = NULL
  ) +
  es_theme() +
  theme(legend.position = "bottom")

# Save and export
ggsave("CS_het_defo_amazon_strict.pdf", plot = p, width = 10, height = 4.5)
cat("Saved: CS_het_defo_amazon_strict.pdf\n")

##################################End of the part that has been done on onyxia

# ..............................................................................
#2) Empirical Strategy - Economic regressions, TWFE ---- 
# ..............................................................................


# 1. TWFE — log expenditures
twfe_exp <- feols(
  mean_log_exp ~ pa_share | ubigeo + year,
  data    = district_panel,
  cluster = ~ubigeo
)
View(district_panel)
summary(twfe_exp)

twfe_exp_reg <- feols(
  mean_log_exp ~ pa_share | ubigeo + region^year,
  data    = district_panel,
  cluster = ~ubigeo
)
summary(twfe_exp_reg)

# 3. TWFE — log income
twfe_inc <- feols(
  mean_log_inc ~ pa_share | ubigeo + year,
  data    = district_panel,
  cluster = ~ubigeo
)
summary(twfe_inc)

twfe_inc_reg <- feols(
  mean_log_inc ~ pa_share | ubigeo + region^year,
  data    = district_panel,
  cluster = ~ubigeo
)

summary(twfe_inc_reg)


# ..............................................................................
# 2b) Empirical Strategy - Economic regressions, CS ----
# ..............................................................................

district_panel <- district_panel %>%
  mutate(mean_log_inc = ifelse(is.infinite(mean_log_inc), NA, mean_log_inc))

# CS — log expenditures
cs_exp <- att_gt(
  yname         = "mean_log_exp",
  tname         = "year",
  idname        = "ubigeo_num",
  gname         = "cohort_year_cs",
  data          = as.data.frame(district_panel),
  panel         = FALSE,
  control_group = "nevertreated",
  clustervars   = "ubigeo_num",
  bstrap        = TRUE,
  cband         = TRUE,
  biters        = 1000,
  print_details = FALSE
)

agg_exp_simple  <- aggte(cs_exp, type = "simple")
agg_exp_dynamic <- aggte(cs_exp, type = "dynamic", na.rm = TRUE)
agg_exp_group   <- aggte(cs_exp, type = "group")

summary(agg_exp_simple)
summary(agg_exp_dynamic)
summary(agg_exp_group)

# CS — log income
cs_inc <- att_gt(
  yname         = "mean_log_inc",
  tname         = "year",
  idname        = "ubigeo_num",
  gname         = "cohort_year_cs",
  data          = as.data.frame(district_panel),
  panel         = FALSE,
  control_group = "nevertreated",
  clustervars   = "ubigeo_num",
  bstrap        = TRUE,
  cband         = TRUE,
  biters        = 1000,
  print_details = FALSE
)

agg_inc_simple  <- aggte(cs_inc, type = "simple")
agg_inc_dynamic <- aggte(cs_inc, type = "dynamic", na.rm = TRUE)
agg_inc_group   <- aggte(cs_inc, type = "group")

summary(agg_inc_simple)
summary(agg_inc_dynamic)
summary(agg_inc_group)

# Plots for CS (socioeconomic)
es_theme <- function() {
  theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.line          = element_line(color = "grey80"),
      axis.ticks         = element_line(color = "grey80"),
      plot.title         = element_text(size = 11, face = "bold", hjust = 0.5),
      axis.title         = element_text(size = 10),
      axis.text          = element_text(size = 9),
      legend.text        = element_text(size = 9)
    )
}

make_es_df <- function(agg_obj, label) {
  data.frame(
    event_time = agg_obj$egt,
    att        = agg_obj$att.egt,
    se         = agg_obj$se.egt
  ) %>%
    mutate(
      ci_lo   = att - 1.96 * se,
      ci_hi   = att + 1.96 * se,
      period  = ifelse(event_time < 0, "Pre-treatment", "Post-treatment"),
      outcome = label
    )
}

es_df_trimmed <- es_df %>%
  filter(event_time > -16 & event_time < 17)

plot_list_trimmed <- list()

# 2. Re-run the plotting loop with the trimmed data
for (out in levels(es_df_trimmed$outcome)) {
  p <- ggplot(es_df_trimmed %>% filter(outcome == out),
              aes(x = event_time, y = att,
                  color = period, shape = period)) +
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    geom_vline(xintercept = -0.5, linewidth = 0.4,
               linetype = "dashed", color = "grey50") +
    geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                  width = 0.3, linewidth = 0.4) +
    geom_point(size = 2.5) +
    scale_color_manual(values = c("Pre-treatment"  = "#888780",
                                  "Post-treatment" = "#1D9E75")) +
    scale_shape_manual(values = c("Pre-treatment"  = 1,
                                  "Post-treatment" = 16)) +
    labs(
      title = out,
      x     = "Years relative to PA designation",
      y     = "ATT",
      color = NULL,
      shape = NULL
    ) +
    es_theme() +
    theme(legend.position = "bottom")
  
  plot_list_trimmed[[out]] <- p
  
  fname <- paste0("CS_", gsub(" ", "_", tolower(out)), "_trimmed.pdf")
  ggsave(fname, plot = p, width = 5, height = 4.5)
}

# 3. Combine and save the final version
combined_trimmed <- wrap_plots(plot_list_trimmed, nrow = 1) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave("CS_socioeconomic_pretrends_trimmed.pdf",
       plot = combined_trimmed, width = 10, height = 4.5)

# No meaningful selection bias from dropping early-treated units.
#district_panel %>%
#mutate(early_treated = cohort_year_cs > 0 &
#cohort_year_cs <= min(year)) %>%
#group_by(early_treated) %>%
#summarise(
#mean_log_exp = mean(mean_log_exp, na.rm = TRUE),
#mean_log_inc = mean(mean_log_inc, na.rm = TRUE),
#n_districts  = n_distinct(ubigeo)
#)


###
#Number of observations
first_year <- min(district_panel$year, na.rm = TRUE)

#Count for Expenditures
#CS drops: 1. NAs in outcome, 2. Always-treated (cohort_year_cs <= first_year)
obs_exp <- district_panel %>%
  filter(!is.na(mean_log_exp)) %>%
  filter(cohort_year_cs > first_year | cohort_year_cs == 0) %>%
  nrow()

dist_exp <- district_panel %>%
  filter(!is.na(mean_log_exp)) %>%
  filter(cohort_year_cs > first_year | cohort_year_cs == 0) %>%
  summarise(n = n_distinct(ubigeo_num)) %>%
  pull(n)

#Count for Income
obs_inc <- district_panel %>%
  filter(!is.na(mean_log_inc)) %>%
  filter(cohort_year_cs > first_year | cohort_year_cs == 0) %>%
  nrow()

dist_inc <- district_panel %>%
  filter(!is.na(mean_log_inc)) %>%
  filter(cohort_year_cs > first_year | cohort_year_cs == 0) %>%
  summarise(n = n_distinct(ubigeo_num)) %>%
  pull(n)

cat("--- FINAL TABLE NUMBERS ---\n")
cat("Log Expenditures N:", obs_exp, " (Districts:", dist_exp, ")\n")
cat("Log Income N:      ", obs_inc, " (Districts:", dist_inc, ")\n")

###

# Test for Expenditures
summary(cs_exp)$pre.test

# For Income
summary(cs_inc)$pre.test
# ..............................................................................
# 2c) Heterogeneity analysis - Economic outcomes by AMAZON ----
# ..............................................................................
# Strict Amazon definition (correct INEI codes)
# 01:Amazonas, 16:Loreto, 17:Madre de Dios, 22:San Martín, 25:Ucayali
amazon_codes <- c("01", "16", "17", "22", "25")

district_panel <- district_panel %>%
  mutate(mean_log_inc = ifelse(is.infinite(mean_log_inc), NA, mean_log_inc),
         amazon       = ifelse(region %in% amazon_codes, 1, 0))

# Drop always-treated units
min_year_dist <- min(district_panel$year, na.rm = TRUE)
district_panel <- district_panel %>%
  filter(cohort_year_cs > min_year_dist | cohort_year_cs == 0)

# Diagnostics
cat("\n── Diagnostics ──\n")
district_panel %>%
  group_by(amazon) %>%
  summarise(
    n_treated = n_distinct(ubigeo_num[cohort_year_cs > 0]),
    n_control = n_distinct(ubigeo_num[cohort_year_cs == 0]),
    n_obs     = n(),
    .groups   = "drop"
  ) %>%
  print()

es_theme <- function() {
  theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor    = element_blank(),
      panel.grid.major.x  = element_blank(),
      axis.line           = element_line(color = "grey80"),
      axis.ticks          = element_line(color = "grey80"),
      plot.title          = element_text(size = 11, face = "bold", hjust = 0.5),
      axis.title          = element_text(size = 10),
      axis.text           = element_text(size = 9),
      legend.text         = element_text(size = 9)
    )
}

outcomes <- c("mean_log_exp", "mean_log_inc")
results_amz_dist <- list()

for (grp in c("amazon", "non_amazon")) {
  cat(sprintf("\n── Estimating: %s ──\n", grp))
  grp_val <- ifelse(grp == "amazon", 1, 0)
  
  sub <- district_panel %>%
    filter(amazon == grp_val) %>%
    as.data.frame()
  
  sub$ubigeo_num     <- as.integer(sub$ubigeo_num)
  sub$year           <- as.integer(sub$year)
  sub$cohort_year_cs <- as.integer(sub$cohort_year_cs)
  
  cat(sprintf("  Treated: %d | Never-treated: %d | Obs: %d\n",
              n_distinct(sub$ubigeo_num[sub$cohort_year_cs > 0]),
              n_distinct(sub$ubigeo_num[sub$cohort_year_cs == 0]),
              nrow(sub)))
  
  for (out in outcomes) {
    key <- paste(grp, out, sep = ".")
    cat(sprintf("  Running: %s\n", out))
    
    results_amz_dist[[key]] <- tryCatch(
      att_gt(
        yname                  = out,
        tname                  = "year",
        idname                 = "ubigeo_num",
        gname                  = "cohort_year_cs",
        data                   = sub,
        panel                  = FALSE,
        control_group          = "nevertreated",
        est_method             = "dr",
        clustervars            = "ubigeo_num",
        bstrap                 = FALSE,
        cband                  = FALSE,
        faster_mode            = FALSE,
        allow_unbalanced_panel = TRUE,
        print_details          = FALSE
      ),
      error = function(e) { cat("  FAILED:", e$message, "\n"); NULL }
    )
    gc()
  }
  rm(sub); gc()
}

# Aggregate
agg_simple_dist <- lapply(results_amz_dist, function(x) {
  if (!is.null(x)) tryCatch(aggte(x, type = "simple",  na.rm = TRUE), error = function(e) NULL) else NULL
})

agg_dyn_dist <- lapply(results_amz_dist, function(x) {
  if (!is.null(x)) tryCatch(aggte(x, type = "dynamic", na.rm = TRUE), error = function(e) NULL) else NULL
})

# Summary table
rows <- list()
for (key in names(agg_simple_dist)) {
  obj <- agg_simple_dist[[key]]
  if (is.null(obj)) next
  parts <- strsplit(key, "\\.")[[1]]
  av <- obj$overall.att
  sv <- obj$overall.se
  rows[[key]] <- data.frame(
    group   = parts[1],
    outcome = parts[2],
    att     = round(av, 4),
    se      = round(sv, 4),
    ci_lo   = round(av - 1.96 * sv, 4),
    ci_hi   = round(av + 1.96 * sv, 4),
    sig     = ifelse(abs(av/sv) > 2.576, "***",
                     ifelse(abs(av/sv) > 1.960, "**",
                            ifelse(abs(av/sv) > 1.645, "*", "")))
  )
}

if (length(rows) == 0) {
  cat("All estimations failed.\n")
} else {
  amz_table <- do.call(rbind, rows)
  rownames(amz_table) <- NULL
  cat("\n── Amazon vs Non-Amazon table ──\n")
  print(amz_table)
}

# Obs counts
cat("\n── Obs counts ──\n")
district_panel %>%
  group_by(amazon) %>%
  summarise(
    n_treated = n_distinct(ubigeo_num[cohort_year_cs > 0]),
    n_control = n_distinct(ubigeo_num[cohort_year_cs == 0]),
    .groups   = "drop"
  ) %>%
  print()

# Pre-trend check
cat("\n── Pre-trend check ──\n")
for (key in names(agg_dyn_dist)) {
  obj <- agg_dyn_dist[[key]]
  if (is.null(obj)) next
  pre <- data.frame(
    event_time = obj$egt,
    att        = round(obj$att.egt, 4),
    se         = round(obj$se.egt,  4)
  )
  cat("\n==", key, "==\n")
  print(pre[pre$event_time < 0, ])
}

# Event study df and plot
if (length(agg_dyn_dist) > 0 && any(!sapply(agg_dyn_dist, is.null))) {
  
  es_rows <- list()
  for (key in names(agg_dyn_dist)) {
    obj <- agg_dyn_dist[[key]]
    if (is.null(obj)) next
    parts <- strsplit(key, "\\.")[[1]]
    es_rows[[key]] <- data.frame(
      event_time = obj$egt,
      att        = obj$att.egt,
      se         = obj$se.egt,
      group      = parts[1],
      outcome    = parts[2]
    )
  }
  
  es_df <- do.call(rbind, es_rows)
  es_df$ci_lo   <- es_df$att - 1.96 * es_df$se
  es_df$ci_hi   <- es_df$att + 1.96 * es_df$se
  
  es_df$period  <- factor(
    ifelse(es_df$event_time < 0, "Pre-treatment", "Post-treatment"),
    levels = c("Pre-treatment", "Post-treatment")
  )
  
  es_df$group   <- factor(es_df$group,
                          levels = c("amazon", "non_amazon"),
                          labels = c("Amazon", "Non-Amazon"))
  
  es_df$outcome <- factor(es_df$outcome,
                          levels = c("mean_log_exp", "mean_log_inc"),
                          labels = c("Log Expenditures", "Log Income"))
  
  # Keep the +/- 10 year window
  es_df_plot <- es_df[!is.na(es_df$event_time) & 
                        es_df$event_time >= -10 & 
                        es_df$event_time <= 10, ]
  
  # Capping CI for visualization
  es_df_plot$ci_lo <- pmax(es_df_plot$ci_lo, -0.8)
  es_df_plot$ci_hi <- pmin(es_df_plot$ci_hi,  0.8)
  
  combined_amz <- ggplot(
    es_df_plot,
    aes(x = event_time, y = att, color = period, shape = period)
  ) +
    geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    geom_vline(xintercept = -0.5, linewidth = 0.4,
               linetype = "dashed", color = "grey50") +
    geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                  width = 0.3, linewidth = 0.4) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = seq(-10, 10, by = 2)) + 
    scale_color_manual(values = c("Pre-treatment" = "#888780",
                                  "Post-treatment" = "#1D9E75")) +
    scale_shape_manual(values = c("Pre-treatment" = 1,
                                  "Post-treatment" = 16)) +
    facet_grid(outcome ~ group) +
    labs(
      x     = "Years relative to PA designation",
      y     = "ATT",
      color = NULL,
      shape = NULL
      # Caption removed from here
    ) +
    es_theme() +
    theme(legend.position = "bottom")
  
  ggsave("CS_het_amazon_district_clean.pdf", plot = combined_amz, width = 10, height = 8)
  cat("Saved: CS_het_amazon_district_clean.pdf\n")
}




#...............................................................................
# Script: Peru.03.covariates_matching.R
# Project:      Peru PAs
# Aim:          Baseline Covariate Extraction for Balance Tables
# Made on Onyxia
# OVERVIEW OF STEPS:
# 1. STRATIFIED SAMPLING: Extracts a 10% representative sample of treated and 
#    control pixels from the 2004 baseline to ensure computational efficiency.
# 2. TOPOGRAPHIC EXTRACTION: Downloads SRTM elevation data and calculates the 
#    slope (in degrees) to quantify the ruggedness of the terrain.
# 3. MARKET ACCESS: Identifies major Peruvian cities (>50k pop) and calculates 
#    the Euclidean distance to each pixel using a metric UTM projection.
# 4. INFRASTRUCTURE ACCESS: Computes the shortest distance to the 2004 road 
#    network, establishing a baseline for physical accessibility.
# 5. BALANCE VERIFICATION: Produces a summary table to compare the 'High and Far' 
#    characteristics of future Protected Areas against control units.
#...............................................................................
# All this part has been done on Onyxia
# 0. Setup ---------------------
library(sf)
library(nngeo)
library(data.table)
library(terra)
library(elevatr)
library(modelsummary)
library(maps)

#...............................................................................
# 1. Baseline 2014 Defo. outcome ---------------------
#...............................................................................


# STEP 1: Baseline Stratified Sampling
# I use the 2004 baseline to capture pre-treatment conditions
set.seed(123)
pixel_sample <- panel_subset[year == 2004, .SD[sample(.N, .N * 0.1)], by = ever_treated]

# STEP 2: Extract Topography (Elevation & Slope)
# A. Convert data.table to an sf spatial object
pixel_sample_sf <- st_as_sf(pixel_sample, coords = c("longitude", "latitude"), crs = 4326)

# B. Use the sf object as the 'locations' argument
peru_elev <- get_elev_raster(locations = pixel_sample_sf, 
                             prj = "EPSG:4326", z = 7, clip = "bbox")

# C. Calculate slope using 'terra'
peru_slope <- terrain(rast(peru_elev), v = "slope", unit = "degrees")

# D. Extract and assign Elevation and Slope values back to data.table
pixel_sample[, elevation := terra::extract(rast(peru_elev), vect(pixel_sample_sf))[, 2]]
pixel_sample[, slope := terra::extract(peru_slope, vect(pixel_sample_sf))[, 2]]
# STEP 3: Compute Distance to Cities (>50k)
data(world.cities)
peru_cities <- world.cities[world.cities$country.etc == "Peru" & world.cities$pop > 50000, ]
cities_sf <- st_as_sf(peru_cities, coords = c("long", "lat"), crs = 4326) %>% 
  st_transform(32718)

pts_sf_proj <- st_as_sf(pixel_sample, coords = c("longitude", "latitude"), crs = 4326) %>% 
  st_transform(32718)

# Find minimum distance to the closest city in Kilometers
dist_matrix <- st_distance(pts_sf_proj, cities_sf_proj)
pixel_sample[, dist_city_50k := as.numeric(apply(dist_matrix, 1, min)) / 1000]

# STEP 4: Compute Distance to Roads (2004 Baseline)
# Reading the shapefile imported via Onyxia terminal
roads_raw <- st_read("PER_roads.shp")
roads_proj <- st_transform(roads_raw, 32718)

# Nearest neighbor distance to the 2004 road network
dist_results <- st_nn(pts_sf_proj, roads_proj, k = 1, returnDist = TRUE)
pixel_sample[, dist_road_2004 := unlist(dist_results$dist) / 1000]

# STEP 5: Final Verification & Balance Table
pixel_sample[, Group := ifelse(ever_treated == 1, "Future PA", "Control")]

# Check for missing values and summarize
print(summary(pixel_sample[, .(elevation, slope, dist_city_50k, dist_road_2004)]))

datasummary(
  (`Elevation (m)` = elevation) + 
    (`Slope (deg)` = slope) + 
    (`Dist. City (km)` = dist_city_50k) + 
    (`Dist. Road (km)` = dist_road_2004) ~ 
    Group * (Mean + SD),
  data = pixel_sample,
  title = "Table: Baseline Geographic Balance (2004)",
  fmt = 2,
  output = "markdown"
)


#End of the part that has been done on Onyxia



#...............................................................................
# 2. Baseline 2014 Socioecon. outcomes ---------------------
#...............................................................................


cohort_2004 <- panel_final %>%
  group_by(ubigeo) %>%
  summarise(
    ever_treated = as.integer(any(pa_share > 0 & year > 2004)),
    .groups = "drop"
  )

baseline_district_balance <- panel_final %>%
  filter(year == 2004) %>%
  group_by(ubigeo) %>%
  summarise(
    mean_log_exp = weighted.mean(log_gashog2d, w = factor07, na.rm = TRUE),
    mean_log_inc = weighted.mean(log_inghog2d, w = factor07, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(cohort_2004, by = "ubigeo") %>%
  mutate(
    mean_log_inc = ifelse(is.infinite(mean_log_inc), NA, mean_log_inc),
    mean_log_exp = ifelse(is.infinite(mean_log_exp), NA, mean_log_exp),
    Group = if_else(ever_treated == 1, "Future PA", "Control")
  )

# Step 2: Counts
n_treated <- sum(baseline_district_balance$Group == "Future PA", na.rm = TRUE)
n_control <- sum(baseline_district_balance$Group == "Control",   na.rm = TRUE)
n_total   <- nrow(baseline_district_balance)

# Step 3: Manual summary with t-test
compute_row <- function(var, label, data) {
  x_t <- data %>% filter(Group == "Future PA") %>% pull({{var}})
  x_c <- data %>% filter(Group == "Control")   %>% pull({{var}})
  
  ttest <- t.test(x_t, x_c)
  
  data.frame(
    Variable   = label,
    Mean_PA    = round(mean(x_t, na.rm = TRUE), 3),
    SD_PA      = round(sd(x_t,   na.rm = TRUE), 3),
    Mean_Ctrl  = round(mean(x_c, na.rm = TRUE), 3),
    SD_Ctrl    = round(sd(x_c,   na.rm = TRUE), 3),
    Diff       = round(mean(x_t, na.rm = TRUE) - mean(x_c, na.rm = TRUE), 3),
    p_value    = round(ttest$p.value, 3)
  )
}

balance_rows <- bind_rows(
  compute_row(mean_log_exp, "Log Expenditure", baseline_district_balance),
  compute_row(mean_log_inc, "Log Income",      baseline_district_balance)
)

# Step 4: GT Table
balance_gt <- balance_rows %>%
  gt() %>%
  tab_header(
    title    = md("**Baseline District-Level Economic Characteristics (2004)**"),
    subtitle = "Treated vs. Control districts prior to PA designation"
  ) %>%
  tab_spanner(
    label   = md(paste0("**Future PA** (*N* = ", n_treated, ")")),
    columns = c(Mean_PA, SD_PA)
  ) %>%
  tab_spanner(
    label   = md(paste0("**Control** (*N* = ", n_control, ")")),
    columns = c(Mean_Ctrl, SD_Ctrl)
  ) %>%
  tab_spanner(
    label   = "**Difference**",
    columns = c(Diff, p_value)
  ) %>%
  cols_label(
    Variable  = "Variable",
    Mean_PA   = "Mean",
    SD_PA     = "SD",
    Mean_Ctrl = "Mean",
    SD_Ctrl   = "SD",
    Diff      = "Coef.",
    p_value   = "p-value"
  ) %>%
  fmt_number(
    columns  = c(Mean_PA, SD_PA, Mean_Ctrl, SD_Ctrl, Diff),
    decimals = 3
  ) %>%
  fmt_number(
    columns  = p_value,
    decimals = 3
  ) %>%
  # Highlight significant differences
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_body(
      columns = c(Diff, p_value),
      rows    = p_value < 0.05
    )
  ) %>%
  # Add total N footnote
  tab_footnote(
    footnote  = md(paste0("Total districts: *N* = ", n_total,
                          ". Means computed at district level using weighted household averages (ENAHO survey weight *factor07*). ",
                          "Difference tested via two-sample t-test.")),
    locations = cells_title(groups = "title")
  ) %>%
  tab_options(
    table.width                    = px(750),
    column_labels.background.color = "#2e4053",
    column_labels.font.weight      = "bold",
    row.striping.include_table_body = TRUE
  ) %>%
  tab_style(
    style     = cell_text(color = "white"),
    locations = cells_column_labels()
  ) %>%
  tab_style(
    style     = cell_text(color = "white"),
    locations = cells_column_spanners()
  )

balance_gt

summary(panel_final$gashog2d)      # total HH expenditure
summary(panel_final$log_gashog2d)




#...............................................................................
# Script: Peru.04.Descriptive_stats.R
# Project:      Peru PAs
# Aim:          Getting the descriptive statistics for the study.
# 
#...............................................................................
# 0. Setup ----
#...............................................................................



if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  sf, dplyr, haven, ggplot2, readr, readxl, tidyr,
  modelsummary, elevatr, raster, terra, exactextractr,
  sp, geodata, rnaturalearth, fixest, rgee, stringr,
  scales, zoo, MatchIt, did, data.table, DBI, duckdb
)

main_path <- "/Users/cyp/Library/CloudStorage/OneDrive-UniversitéParis1Panthéon-Sorbonne/Paper M2 Paris/Peruall"
scripts_path <- file.path(main_path, "scripts")

source(file.path(scripts_path, "Peru.00.Master.R"))
#...............................................................................
# 1. PAs and Districts ----
#...............................................................................

PA2 <- PA
PA2$PA_area_m2 <- st_area(PA2)
PA2$PA_area_km2 <- as.numeric(PA2$PA_area_m2) / 1e6

#For PAs

mean(PA2$PA_area_km2)
sd(PA2$PA_area_km2)
min(PA2$PA_area_km2)
max(PA2$PA_area_km2)
median(PA2$PA_area_km2)


sum(pa$STATUS_YR >= 2004)


#For Districts

nrow(district)
mean(district$area_sqkm)
sd(district$area_sqkm)
min(district$area_sqkm)
max(district$area_sqkm)
median(district$area_sqkm)


summary(panel[year == 2023, pa_share * 100])
sd(panel[year == 2023, pa_share * 100])


uniqueN(panel[year == 2004 & pa_share > 0, district])



#...............................................................................
# 2. Economic outcomes ----
#...............................................................................

panel_final %>%
  summarise(
    # Sample
    N                    = sum(!is.na(pobreza)),
    n_districts          = n_distinct(ubigeo),
    n_years              = n_distinct(year),
    
    # Poverty
    pct_extreme_poor     = round(mean(pobreza == 1, na.rm = TRUE) * 100, 2),
    pct_poor             = round(mean(pobreza == 2, na.rm = TRUE) * 100, 2),
    pct_non_poor         = round(mean(pobreza == 3, na.rm = TRUE) * 100, 2),
    pct_poor_binary      = round(mean(pobreza %in% c(1,2), na.rm = TRUE) * 100, 2),
    
    # Expenditures — full sample
    N_exp                = sum(!is.na(gashog2d)),
    mean_exp             = round(mean(gashog2d,   na.rm = TRUE), 0),
    sd_exp               = round(sd(gashog2d,     na.rm = TRUE), 0),
    median_exp           = round(median(gashog2d, na.rm = TRUE), 0),
    min_exp              = round(min(gashog2d,    na.rm = TRUE), 0),
    max_exp              = round(max(gashog2d,    na.rm = TRUE), 0),
    
    # Expenditures by poverty status
    mean_exp_extreme     = round(mean(gashog2d[pobreza == 1],   na.rm = TRUE), 0),
    sd_exp_extreme       = round(sd(gashog2d[pobreza == 1],     na.rm = TRUE), 0),
    median_exp_extreme   = round(median(gashog2d[pobreza == 1], na.rm = TRUE), 0),
    min_exp_extreme      = round(min(gashog2d[pobreza == 1],    na.rm = TRUE), 0),
    max_exp_extreme      = round(max(gashog2d[pobreza == 1],    na.rm = TRUE), 0),
    
    mean_exp_poor        = round(mean(gashog2d[pobreza == 2],   na.rm = TRUE), 0),
    sd_exp_poor          = round(sd(gashog2d[pobreza == 2],     na.rm = TRUE), 0),
    median_exp_poor      = round(median(gashog2d[pobreza == 2], na.rm = TRUE), 0),
    min_exp_poor         = round(min(gashog2d[pobreza == 2],    na.rm = TRUE), 0),
    max_exp_poor         = round(max(gashog2d[pobreza == 2],    na.rm = TRUE), 0),
    
    mean_exp_nonpoor     = round(mean(gashog2d[pobreza == 3],   na.rm = TRUE), 0),
    sd_exp_nonpoor       = round(sd(gashog2d[pobreza == 3],     na.rm = TRUE), 0),
    median_exp_nonpoor   = round(median(gashog2d[pobreza == 3], na.rm = TRUE), 0),
    min_exp_nonpoor      = round(min(gashog2d[pobreza == 3],    na.rm = TRUE), 0),
    max_exp_nonpoor      = round(max(gashog2d[pobreza == 3],    na.rm = TRUE), 0),
    
    # Income — full sample
    N_inc                = sum(!is.na(inghog2d)),
    mean_inc             = round(mean(inghog2d,   na.rm = TRUE), 0),
    sd_inc               = round(sd(inghog2d,     na.rm = TRUE), 0),
    median_inc           = round(median(inghog2d, na.rm = TRUE), 0),
    min_inc              = round(min(inghog2d,    na.rm = TRUE), 0),
    max_inc              = round(max(inghog2d,    na.rm = TRUE), 0),
    
    # Income by poverty status
    mean_inc_extreme     = round(mean(inghog2d[pobreza == 1],   na.rm = TRUE), 0),
    sd_inc_extreme       = round(sd(inghog2d[pobreza == 1],     na.rm = TRUE), 0),
    median_inc_extreme   = round(median(inghog2d[pobreza == 1], na.rm = TRUE), 0),
    min_inc_extreme      = round(min(inghog2d[pobreza == 1],    na.rm = TRUE), 0),
    max_inc_extreme      = round(max(inghog2d[pobreza == 1],    na.rm = TRUE), 0),
    
    mean_inc_poor        = round(mean(inghog2d[pobreza == 2],   na.rm = TRUE), 0),
    sd_inc_poor          = round(sd(inghog2d[pobreza == 2],     na.rm = TRUE), 0),
    median_inc_poor      = round(median(inghog2d[pobreza == 2], na.rm = TRUE), 0),
    min_inc_poor         = round(min(inghog2d[pobreza == 2],    na.rm = TRUE), 0),
    max_inc_poor         = round(max(inghog2d[pobreza == 2],    na.rm = TRUE), 0),
    
    mean_inc_nonpoor     = round(mean(inghog2d[pobreza == 3],   na.rm = TRUE), 0),
    sd_inc_nonpoor       = round(sd(inghog2d[pobreza == 3],     na.rm = TRUE), 0),
    median_inc_nonpoor   = round(median(inghog2d[pobreza == 3], na.rm = TRUE), 0),
    min_inc_nonpoor      = round(min(inghog2d[pobreza == 3],    na.rm = TRUE), 0),
    max_inc_nonpoor      = round(max(inghog2d[pobreza == 3],    na.rm = TRUE), 0)
    
  ) %>%
  t() %>%
  as.data.frame() %>%
  setNames("Value") %>%
  print()
#...............................................................................
# 3. Controls ----
#...............................................................................


names(elevdis_clean)[names(elevdis_clean) == "mean_elevation"]   <- "Elevation (m)"
names(elevdis_clean)[names(elevdis_clean) == "mean_slope"]       <- "Slope (degrees)"
names(elevdis_clean)[names(elevdis_clean) == "avg_temp_c"]       <- "Temperature (C)"
names(elevdis_clean)[names(elevdis_clean) == "avg_precip_mm"]    <- "Precipitation (mm)"
names(elevdis_clean)[names(elevdis_clean) == "dist_city100k_km"] <- "Distance to city (km)"

datasummary(
  `Elevation (m)` + `Slope (degrees)` + `Temperature (C)` +
    `Precipitation (mm)` + `Distance to city (km)` ~ 
    Mean + SD + Min + Median + Max,
  data   = elevdis_clean,
  title  = "Descriptive Statistics — District-Level Controls",
  fmt    = 2,
  output = "latex"
)

#...............................................................................
# 4. Forest ----
#...............................................................................

#Forested 2000

df_unique <- full_panel %>%
  filter(!is.na(forested_2000)) %>%
  distinct(pixel_id, .keep_all = TRUE)
mean(df_unique$forested_2000)
median(df_unique$forested_2000)
min(df_unique$forested_2000)
max(df_unique$forested_2000)
sd(df_unique$forested_2000)
nrow(df_unique)


#Cumulative loss
pixel_cum_loss <- full_panel %>%
  group_by(pixel_id) %>%
  summarise(
    total_loss = sum(forest_loss, na.rm = TRUE)
  )

mean(pixel_cum_loss$total_loss)
median(pixel_cum_loss$total_loss)
min(pixel_cum_loss$total_loss)
max(pixel_cum_loss$total_loss)
sd(pixel_cum_loss$total_loss)


#Percentage ever/never-treated
round(prop.table(table(full_panel$ever_treated)) * 100, 2)


#Share of pixels with/without loss
full_panel %>%
  group_by(pixel_id) %>%
  summarise(any_loss = any(forest_loss > 0)) %>%
  summarise(pct_any_loss = mean(any_loss) * 100)

#Never/ever treated
full_panel %>%
  group_by(pixel_id) %>%
  summarise(years_with_loss = sum(forest_loss > 0)) %>%
  summarise(mean = mean(years_with_loss),
            median = median(years_with_loss),
            max = max(years_with_loss),
            min = min(years_with_loss),
            sd = sd(years_with_loss))







#1. Years with most deforestation
annual_loss_ha <- full_panel %>%
  mutate(forest_loss_ha = forest_loss * forested_2000 * 100) %>%
  group_by(year) %>%
  summarise(
    mean_loss_pct = round(mean(forest_loss, na.rm = TRUE) * 100, 3),
    total_loss_ha = round(sum(forest_loss_ha, na.rm = TRUE), 0)
  ) %>%
  arrange(year)

print(annual_loss_ha)

#2. Regions with most deforestation
regional_loss <- full_panel %>%
  mutate(forest_loss_ha = forest_loss * forested_2000 * 100) %>%
  filter(!is.na(NAME_1)) %>%
  group_by(NAME_1) %>%
  summarise(
    mean_loss_pct = round(mean(forest_loss, na.rm = TRUE) * 100, 3),
    total_loss_ha = round(sum(forest_loss_ha, na.rm = TRUE), 0),
    n_pixels      = n_distinct(pixel_id),
  ) %>%
  arrange(desc(total_loss_ha))

top5    <- head(regional_loss, 5)
bottom5 <- tail(regional_loss, 5)

print(top5)
print(bottom5)


