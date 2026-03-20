

# load in downloaded LANDFIRE tif
stacked_rasters <- rast("inputs/landfire_data.tif")

## crop and mask stacked raster

stacked_rasters_aoi <- stacked_rasters %>%
  crop(shp) %>%
  mask(shp)

for(lyr in names(stacked_rasters_aoi)) assign(lyr, stacked_rasters_aoi[[lyr]])


## BpS ----

# set attribute table
bps_conus_atts <- bps_conus_atts %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# set levels and categories for attribute table
levels(US_200BPS)[[1]] <- bps_conus_atts
terra::activeCat(US_200BPS) <- "VALUE"
names(US_200BPS) <- "VALUE"  

# get pixel count per value
bps_freq <- terra::freq(US_200BPS) |> 
  as.data.frame() |> 
  dplyr::filter(!is.na(value))

# make attribute table
bps_aoi_atts <- bps_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_200BPS)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))


# write raster and attributes
terra::writeRaster(
  US_200BPS, "outputs/bps_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S", overwrite = TRUE
)

foreign::write.dbf(bps_aoi_atts, "outputs/bps_aoi.tif.vat.dbf")
utils::write.csv(bps_aoi_atts, "outputs/bps_aoi_attributes.csv", row.names = FALSE)


# build color file for charts/map legend

# exclude unwanted classes
summary_bps_name <- bps_aoi_atts %>%
  filter(!BPS_NAME %in% c("Open Water", "Barren-Rock/Sand/Clay")) %>%
  group_by(BPS_NAME) %>%
  summarise(bps_name_totals = sum(REL_PERCENT, na.rm = TRUE), .groups = "drop")

# keep groups >= 1% of AOI
top_groups <- summary_bps_name %>%
  filter(bps_name_totals >= 1)

# filter to top groups
filtered_bps_name_groups <- bps_aoi_atts %>%
  filter(BPS_NAME %in% top_groups$BPS_NAME)

# assemble VALUE,R,G,B,255,label (no headers)
bps_color_file <- filtered_bps_name_groups %>%
  mutate(z = 255L) %>%
  select(VALUE, R, G, B, z, BPS_NAME) %>%
  arrange(BPS_NAME)

# Optional: shorten names by removing geography prefixes
# geographies <- c(
#   "Boreal ",
#   "Central Interior and Appalachian ",
#   "Great Lakes ",
#   "Laurentian ",
#   "Laurentian-Acadian ",
#   "North-Central Interior "
# )
# bps_color_file$BPS_NAME <- gsub(paste(geographies, collapse = "|"), "", bps_color_file$BPS_NAME)

# write color file 
utils::write.table(
  bps_color_file,
  file = "outputs/bps_color_file.txt",
  sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
)

## EVT ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE)
evt_conus_atts <- evt_conus_atts %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250EVT)[[1]] <- evt_conus_atts
activeCat(US_250EVT) <- "VALUE"
names(US_250EVT) <- "VALUE"

# fast pixel counts (no full in-memory read)
evt_freq <- terra::freq(US_250EVT) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))


evt_aoi_atts <- evt_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_250EVT)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)) %>%
  arrange(desc(REL_PERCENT))

# write outputs (use official layer id in filenames)
terra::writeRaster(
  US_250EVT, "outputs/US_250EVT_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(evt_aoi_atts, "outputs/US_250EVT_aoi.tif.vat.dbf")
write.csv(evt_aoi_atts, "outputs/US_250EVT_aoi_attributes.csv", row.names = FALSE)

## color file for use in QGIS ----
# top 10 by REL_PERCENT, excluding common non-veg classes
evt_color_file <- evt_aoi_atts %>%
  filter(!EVT_NAME %in% c("Open Water", "Barren-Rock/Sand/Clay")) %>%
  slice_max(order_by = REL_PERCENT, n = 10, with_ties = FALSE) %>%   # replaces deprecated top_n()
  transmute(
    VALUE,
    R, G, B,
    z = 255L,
    EVT_NAME
  )

write.table(
  evt_color_file,
  file = "outputs/US_250EVT_color_file.txt",
  sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
)


## EVC ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE)
evc_conus_atts <- evc_conus_atts %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    Value = suppressWarnings(as.integer(Value)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250EVC)[[1]] <- evc_conus_atts
activeCat(US_250EVC) <- "Value"
names(US_250EVC) <- "Value"

# fast pixel counts (no full in-memory read)
evc_freq <- terra::freq(US_250EVC) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))

evc_aoi_atts <- evc_freq %>%
  rename(Value = value, Freq = count) %>%
  mutate(Value = as.integer(Value)) %>%
  left_join(cats(US_250EVC)[[1]], by = "Value") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))

# write outputs (use official layer id in filenames)
terra::writeRaster(
  US_250EVC, "outputs/US_250EVC_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(evc_aoi_atts, "outputs/US_250EVC_aoi.tif.vat.dbf")
write.csv(evc_aoi_atts, "outputs/US_250EVC_aoi_attributes.csv", row.names = FALSE)


## color file for use in QGIS ----
# include all classes by CLASSNAMES
evc_color_file <- evc_aoi_atts %>%
  transmute(
    Value,
    R, G, B,
    z = 255L,
    CLASSNAMES
  )

write.table(
  evc_color_file,
  file = "outputs/US_250EVC_color_file.txt",
  sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
)

## EVH ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE, and Value vs VALUE)
evh_conus_atts <- evh_conus_atts %>%
  {
    # If the key column is "Value", rename it to "VALUE"
    if ("Value" %in% names(.) && !("VALUE" %in% names(.))) {
      rename(., VALUE = Value)
    } else .
  } %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250EVH)[[1]] <- evh_conus_atts
activeCat(US_250EVH) <- "VALUE"
names(US_250EVH) <- "VALUE"

# fast pixel counts (no full in-memory read)
evh_freq <- terra::freq(US_250EVH) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))

evh_aoi_atts <- evh_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_250EVH)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))

# write outputs
terra::writeRaster(
  US_250EVH, "outputs/US_250EVH_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(evh_aoi_atts, "outputs/US_250EVH_aoi.tif.vat.dbf")
write.csv(evh_aoi_atts, "outputs/US_250EVH_aoi_attributes.csv", row.names = FALSE)

## color file for use in QGIS ----
# include all classes by CLASSNAMES
evh_color_file <- evh_aoi_atts %>%
  transmute(
    VALUE,
    R, G, B,
    z = 255L,
    CLASSNAMES
  )

write.table(
  evh_color_file,
  file = "outputs/US_250EVH_color_file.txt",
  sep = ",", row.names = FALSE, col.names = FALSE, quote = FALSE
)

## SCLASS ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE)
scl_conus_atts <- scl_conus_atts %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250SCLASS)[[1]] <- scl_conus_atts
activeCat(US_250SCLASS) <- "VALUE"
names(US_250SCLASS) <- "VALUE"

# fast pixel counts (no full in-memory read)
scls_freq <- terra::freq(US_250SCLASS) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))

scls_aoi_atts <- scls_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_250SCLASS)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))

# write outputs
terra::writeRaster(
  US_250SCLASS, "outputs/US_250SCLASS_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(scls_aoi_atts, "outputs/US_250SCLASS_aoi.tif.vat.dbf")
write.csv(scls_aoi_atts, "outputs/US_250SCLASS_aoi_attributes.csv", row.names = FALSE)




## FBFM13 ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE)
fbfm13_conus_atts <- fbfm13_conus_atts %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250FBFM13)[[1]] <- fbfm13_conus_atts
activeCat(US_250FBFM13) <- "VALUE"
names(US_250FBFM13) <- "VALUE"

# fast pixel counts (no full in-memory read)
fbfm13_freq <- terra::freq(US_250FBFM13) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))

fbfm13_aoi_atts <- fbfm13_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_250FBFM13)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))

# write outputs
terra::writeRaster(
  US_250FBFM13, "outputs/US_250FBFM13_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(fbfm13_aoi_atts, "outputs/US_250FBFM13_aoi.tif.vat.dbf")
write.csv(fbfm13_aoi_atts, "outputs/US_250FBFM13_aoi_attributes.csv", row.names = FALSE)




## FBFM40 ----

# set attribute table (handle both R/G/B and RED/GREEN/BLUE)
fbfm40_conus_atts <- fbfm40_conus_atts %>%
  {
    if (!all(c("R","G","B") %in% names(.)) && all(c("RED","GREEN","BLUE") %in% names(.))) {
      mutate(., R = as.integer(RED), G = as.integer(GREEN), B = as.integer(BLUE))
    } else .
  } %>%
  mutate(
    VALUE = suppressWarnings(as.integer(VALUE)),
    R = suppressWarnings(as.integer(R)),
    G = suppressWarnings(as.integer(G)),
    B = suppressWarnings(as.integer(B))
  )

# attach full levels and pin active category + name
levels(US_250FBFM40)[[1]] <- fbfm40_conus_atts
activeCat(US_250FBFM40) <- "VALUE"
names(US_250FBFM40) <- "VALUE"

# fast pixel counts (no full in-memory read)
fbfm40_freq <- terra::freq(US_250FBFM40) %>%
  as.data.frame() %>%
  dplyr::filter(!is.na(value))

fbfm40_aoi_atts <- fbfm40_freq %>%
  rename(VALUE = value, Freq = count) %>%
  mutate(VALUE = as.integer(VALUE)) %>%
  left_join(cats(US_250FBFM40)[[1]], by = "VALUE") %>%
  filter(Freq > 0) %>%
  mutate(
    ACRES = round(Freq * 0.2223945, 0),
    REL_PERCENT = round((Freq / sum(Freq)) * 100, 0)
  ) %>%
  arrange(desc(REL_PERCENT))

# write outputs
terra::writeRaster(
  US_250FBFM40, "outputs/US_250FBFM40_aoi.tif",
  gdal = c("COMPRESS=NONE", "TFW=YES"),
  datatype = "INT2S",
  overwrite = TRUE
)

write.dbf(fbfm40_aoi_atts, "outputs/US_250FBFM40_aoi.tif.vat.dbf")
write.csv(fbfm40_aoi_atts, "outputs/US_250FBFM40_aoi_attributes.csv", row.names = FALSE)

  

## VDEP ----

## Combine BpS and S_class for VDEP ----

# subset reference conditions to BpS models present in AOI 
aoi_bps_models <- bps_aoi_atts$BPS_MODEL

aoi_ref_con <- ref_con %>%
  dplyr::filter(model_code %in% aoi_bps_models)

# count combinations using terra::crosstab ---
combine_raw <- terra::crosstab(c(US_200BPS, US_250SCLASS), long = TRUE, useNA = FALSE) |>
  as.data.frame()

# standardize the two value columns coming from crosstab
# expected names when both layers are named "VALUE": "VALUE" and "VALUE.1"
if (all(c("VALUE", "VALUE.1") %in% names(combine_raw))) {
  combine_raw <- combine_raw |>
    dplyr::rename(bps_value = VALUE, scl_value = VALUE.1)
} else {
  # fallback: take the first two non-count columns as the value cols
  count_col <- if ("Freq" %in% names(combine_raw)) "Freq" else "n"
  vcols <- setdiff(names(combine_raw), count_col)
  stopifnot(length(vcols) >= 2)
  combine_raw <- combine_raw |>
    dplyr::rename(bps_value = !!vcols[1], scl_value = !!vcols[2])
}

# pick the count column name from crosstab result
count_col <- if ("Freq" %in% names(combine_raw)) "Freq" else "n"

# s-class label column: prefer LABEL, else CLASSNAMES
sclass_label_col <- if ("LABEL" %in% names(scls_aoi_atts)) "LABEL" else "CLASSNAMES"

# join S-Class labels 
combine <- combine_raw %>%
  dplyr::filter(.data[[count_col]] > 0) %>%
  dplyr::mutate(
    bps_value = suppressWarnings(as.integer(bps_value)),
    scl_value = suppressWarnings(as.integer(scl_value))
  ) %>%
  dplyr::filter(bps_value > 0) %>%                      # drop nodata/negative BpS codes
  dplyr::left_join(
    scls_aoi_atts %>% dplyr::select(VALUE, !!sclass_label_col),
    by = c("scl_value" = "VALUE")
  ) %>%
  dplyr::left_join(
    bps_conus_atts %>% dplyr::select(VALUE, BPS_MODEL, BPS_NAME),
    by = c("bps_value" = "VALUE")
  )

# clean up duplicates (result of variants) and aggregate counts
# (sum over the crosstab count column per BPS_MODEL/BPS_NAME/S-class label)
combine_summed <- combine %>%
  dplyr::group_by(BPS_MODEL, BPS_NAME, !!rlang::sym(sclass_label_col)) %>%
  dplyr::summarize(sum_count = sum(.data[[count_col]], na.rm = TRUE), .groups = "drop") %>%
  dplyr::filter(BPS_MODEL > 0)

# compute current S-Class percent within each BpS model
combine_pct <- combine_summed %>%
  dplyr::group_by(BPS_MODEL) %>%
  dplyr::mutate(total_bps_count = sum(sum_count, na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(current_percent = as.integer((sum_count / total_bps_count) * 100)) %>%
  tidyr::unite(
    col = model_label,
    c("BPS_MODEL", !!rlang::sym(sclass_label_col)),
    sep = "_",
    remove = FALSE
  )

# join in reference conditions 
combine_joined <- combine_pct %>%
  dplyr::left_join(ref_con, by = "model_label")

# clean vdep
clean_vdep <- aoi_ref_con %>%
  dplyr::left_join(
    combine_joined %>% dplyr::select(model_label, current_percent),
    by = "model_label"
  ) %>%
  dplyr::mutate(current_percent = tidyr::replace_na(current_percent, 0L))

# write clean_vdep as .csv
if (!dir.exists("outputs")) dir.create("outputs", recursive = TRUE)
write.csv(clean_vdep, file = "outputs/clean_vdep.csv", row.names = FALSE)




