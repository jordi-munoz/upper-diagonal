# 01 · Download Barcelona boundaries (Open Data BCN) ----------------------------
#
# Dataset: "Unitats administratives de la ciutat de Barcelona"
# https://opendata-ajuntament.barcelona.cat/data/ca/dataset/20170706-districtes-barris
# Licence: CC BY 4.0, Ajuntament de Barcelona.
#
# Files are downloaded only if missing, so the script is idempotent.

source(here::here("R", "00_setup.R"))

base_url <- paste0(
  "https://opendata-ajuntament.barcelona.cat/data/dataset/",
  "808daafa-d9ce-48c0-925a-fa5afdb1ed41/resource/"
)

geo_files <- tibble::tribble(
  ~file, ~resource,
  "BarcelonaCiutat_SeccionsCensals.csv", "e16856a7-b3c0-4c32-a468-cc190cbbf7a9",
  "BarcelonaCiutat_Barris.csv", "b21fa550-56ea-4f4c-9adc-b8009381896e",
  "BarcelonaCiutat_Districtes.csv", "576bc645-9481-4bc4-b8bf-f5972c20df3f",
  # Historical layer whose census sections (SCIN) match elections 2006-2008
  "ua_2010_shp.zip", "db24c680-e46e-41a2-934a-ee5a32398d6c"
)

for (i in seq_len(nrow(geo_files))) {
  dest <- file.path(paths$raw_geo, geo_files$file[i])
  if (!file.exists(dest)) {
    message("Downloading ", geo_files$file[i])
    utils::download.file(
      paste0(base_url, geo_files$resource[i], "/download"),
      dest,
      mode = "wb",
      quiet = TRUE
    )
  }
}

ua_dir <- file.path(paths$raw_geo, "ua_2010")
if (!dir.exists(ua_dir)) {
  utils::unzip(file.path(paths$raw_geo, "ua_2010_shp.zip"), exdir = ua_dir)
}

message("Geo files ready in ", paths$raw_geo)
