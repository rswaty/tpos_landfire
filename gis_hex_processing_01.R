

# Notes ----
## LANDFIRE data GIS Processing
## downloads data; makes hex shapefile for leaflet map
## run this first
## code by Randy Swaty
## December 15, 2025

# Set up ----

## load packages

library(exactextractr)
library(janitor)
library(raster)
library(rlandfire)
library(sf)
library(terra)
library(tidyverse)


# load landscape name and shape

landscape_name <- "Tallgrass Prairie and Oak Savanna"

shp <- st_read("inputs/tpos.shp") %>% 
  st_transform(crs = 5070) %>%
  st_union() %>%
  st_sf()

vect(shp)
plot(shp)

# load conus-wide LANDFIRE attribute tables for joining later

bps_url <- "https://landfire.gov/sites/default/files/CSV/LF2016/LF16_BPS.csv" # will likely get warning, but it's OK
bps_conus_atts <- read.csv(bps_url)

evt_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVT.csv" # will likely get warning, but it's OK
evt_conus_atts <- read.csv(evt_url)

fbfm13_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_FBFM13.csv"
fbfm13_conus_atts <- read.csv(fbfm13_url)

fbfm40_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_FBFM40.csv"
fbfm40_conus_atts <- read.csv(fbfm40_url)

scl_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_SClass.csv"
scl_conus_atts <- read.csv(scl_url)


# non-accessible/accessible versions from LANDFIRE-note use versions from Sarah Hagen for maps and charts

#evc_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVC.csv"
evc_conus_atts <- read.csv("inputs/LF22_EVC_230_acc.csv")

#evh_url <- "https://landfire.gov/sites/default/files/CSV/2024/LF2024_EVH.csv"
evh_conus_atts <- read.csv("inputs/LF22_EVH_230_acc.csv")


# Download LANDFIRE data for Area of Interest (AoI), manage that data ----

aoi <- getAOI(shp)

products <-  c("200BPS", "250SCLASS", "250EVC", "250EVH", "250EVT", "250FBFM13", "250FBFM40")  
projection <- 5070  
resolution <- 30
email <- "rswaty@tnc.org" # REPLACE WITH YOUR E-MAIL ADDRESS PLEASE! 

# R specific arguments
save_file <- tempfile(fileext = ".zip")

# call API
ncal <- landfireAPIv2(
  products, 
  aoi, 
  projection, 
  resolution, 
  path = save_file,
  email = email)


# define the destination path
dest_file <- file.path("inputs", "landfire_data.zip")

# move and rename the file
file.rename(save_file, dest_file)

# create a temporary directory for unzipping
temp_dir <- tempfile()
dir.create(temp_dir)

# unzip the file into the temporary directory
unzip(dest_file, exdir = temp_dir)

# get the list of unzipped files
unzipped_files <- list.files(temp_dir, full.names = TRUE)

# rename each unzipped file to "landfire_data" with its full original extension
for (file in unzipped_files) {
  file_name <- basename(file)
  file_extension <- sub("^[^.]*", "", file_name)  # Extract the full extension
  new_file_path <- file.path("inputs", paste0("landfire_data", file_extension))
  file.rename(file, new_file_path)
}

# clean up the temporary directory
unlink(temp_dir, recursive = TRUE)


# Process datasets ----

# load in downloaded LANDFIRE tif
stacked_rasters <- rast("inputs/landfire_data.tif")

# "split" downloaded raster into separate layers
for(lyr in names(stacked_rasters)) assign(lyr, stacked_rasters[[lyr]])



# Address bands by name (adapt if your bands are named differently)
US_200BPS    <- stacked_rasters[["US_200BPS"]]
US_250EVT    <- stacked_rasters[["US_250EVT"]]
US_250EVC    <- stacked_rasters[["US_250EVC"]]
US_250EVH    <- stacked_rasters[["US_250EVH"]]
US_250FBFM13 <- stacked_rasters[["US_250FBFM13"]]
US_250FBFM40 <- stacked_rasters[["US_250FBFM40"]]

# --- Hex grid (template-simple) ----------------------------------------------
# Set hex side length in meters (10930 ≈ ~25,000 acres; use 5500 for ~15,000 acres)
hex_side <- 10930

# Build grid over AOI, clip, keep only polygonal parts, add index
hex_grid <- st_make_grid(
  shp,
  cellsize = hex_side,
  square   = FALSE,
  what     = "polygons"
) |> st_sf(crs = st_crs(shp))

library(sf)
library(dplyr)

hex_grid_clipped <- hex_grid |>
  sf::st_make_valid() |>
  sf::st_intersection(sf::st_make_valid(shp)) |>
  sf::st_collection_extract("POLYGON") |>
  sf::st_make_valid() |>
  (\(x) x[!sf::st_is_empty(x), ])() |>
  sf::st_cast("MULTIPOLYGON") |>
  dplyr::mutate(index = dplyr::row_number())

# Final guardrail: ensure polygonal
stopifnot(all(sf::st_geometry_type(hex_grid_clipped) %in% c("POLYGON","MULTIPOLYGON")))

plot(hex_grid_clipped)

# --- Transform hexes ONCE to the raster CRS ----------------------------------
hex_r_crs_wkt <- terra::crs(stacked_rasters, proj = TRUE)   # WKT for the stack CRS
hex_for_extract <- sf::st_transform(hex_grid_clipped, hex_r_crs_wkt)


extract_majority <- function(r, hex_sf, index_col = "index") {
  df <- exactextractr::exact_extract(r, hex_sf, 'majority',
                                     append_cols = index_col, progress = TRUE)
  val_col <- if ("majority" %in% names(df)) "majority" else "value"
  df |>
    dplyr::rename(value = dplyr::all_of(val_col)) |>
    dplyr::select(dplyr::all_of(index_col), value)
}

# --- BpS ----------------------------------------------------------------------
bps_df <- extract_majority(US_200BPS, hex_for_extract) |>
  dplyr::left_join(
    dplyr::select(bps_conus_atts, VALUE, BPS_MODEL, BPS_NAME, FRI_ALLFIR),
    by = c("value" = "VALUE")
  ) |>
  dplyr::rename(
    bps_value    = value,
    bps_model    = BPS_MODEL,
    bps_name     = BPS_NAME,
    bps_fri_allf = FRI_ALLFIR
  )


# --- EVT ----------------------------------------------------------------------
evt_df <- extract_majority(US_250EVT, hex_for_extract) |>
  left_join(
    dplyr::select(evt_conus_atts, VALUE, EVT_NAME),
    by = c("value" = "VALUE")
  ) |>
  dplyr::rename(
    evt_value = value,
    evt_name  = EVT_NAME
  )

# --- EVC ----------------------------------------------------------------------
evc_df <- extract_majority(US_250EVC, hex_for_extract) 

evc_df <- evc_df |>
  left_join(
    dplyr::select(evc_conus_atts, Value, CLASSNAMES),
    by = c("value" = "Value")
  ) |>
  dplyr::rename(
    evc_value      = value,
    evc_classnames = CLASSNAMES
  )

# --- EVH ----------------------------------------------------------------------
evh_df <- extract_majority(US_250EVH, hex_for_extract) 

evh_df <- evh_df |>
  left_join(
    dplyr::select(evh_conus_atts, VALUE, CLASSNAMES),
    by = c("value" = "VALUE")
  ) |>
  dplyr::rename(
    evh_value      = value,
    evh_classnames = CLASSNAMES
  )

# --- FBFM13 -------------------------------------------------------------------
fbfm13_df <- extract_majority(US_250FBFM13, hex_for_extract) |>
  left_join(
    dplyr::select(fbfm13_conus_atts, VALUE, FBFM13),
    by = c("value" = "VALUE")
  ) |>
  dplyr::rename(
    fbfm13_value = value,
    fbfm13       = FBFM13
  )

# --- FBFM40 -------------------------------------------------------------------
fb40_label <- intersect(c("FBFM13", "FBFM40"), names(fbfm40_conus_atts))[1]
stopifnot(!is.na(fb40_label))  # Ensure a label column exists

fbfm40_df <- extract_majority(US_250FBFM40, hex_for_extract) |>
  left_join(
    dplyr::select(fbfm40_conus_atts, VALUE, dplyr::all_of(fb40_label)),
    by = c("value" = "VALUE")
  ) |>
  dplyr::rename(
    fbfm40_value = value,
    fbfm40_label = !!rlang::sym(fb40_label)
  )

# --- Join everything back to polygons ----------------------------------------
hex_out <- hex_for_extract |>
  left_join(dplyr::select(bps_df,    index, bps_value,  bps_model, bps_name, bps_fri_allf), by = "index") |>
  left_join(dplyr::select(evt_df,    index, evt_value,  evt_name),                           by = "index") |>
  left_join(dplyr::select(evc_df,    index, evc_value,  evc_classnames),                     by = "index") |>
  left_join(dplyr::select(evh_df,    index, evh_value,  evh_classnames),                     by = "index") |>
  left_join(dplyr::select(fbfm13_df, index, fbfm13_value, fbfm13),                           by = "index") |>
  left_join(dplyr::select(fbfm40_df, index, fbfm40_value, fbfm40_label),                     by = "index")

# --- Write output -------------------------------------------------------------
dir.create("outputs", showWarnings = FALSE)
st_write(hex_out, "outputs/landfire_hexes.gpkg", layer = "landfire_hexes", delete_dsn = TRUE)





