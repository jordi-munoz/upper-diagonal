# 03 · Geography and section -> barri lookup ------------------------------------
#
# Barcelona census sections changed during the period:
#   L2008  1,482 sections  elections 2006-2008  geometry: ua_2010 SCIN layer
#   L2010  1,061 sections  elections 2010-2012  codes match the current layer
#   L2015  1,068 sections  elections 2015-2026  current layer
#
# Since 2009 sections nest within the 73 barris, so L2010 and L2015 sections
# get their barri directly from the current layer. L2008 sections predate the
# barri design and are assigned to the barri they overlap most.

source(here::here("R", "00_setup.R"))

# Current layers ---------------------------------------------------------------

barris <- read_bcn_wkt_csv(
  file.path(paths$raw_geo, "BarcelonaCiutat_Barris.csv")
) |>
  transmute(
    district = as.integer(codi_districte),
    district_name = nom_districte,
    barri = as.integer(codi_barri),
    barri_name = nom_barri
  )

districts <- read_bcn_wkt_csv(
  file.path(paths$raw_geo, "BarcelonaCiutat_Districtes.csv")
) |>
  transmute(
    district = as.integer(codi_districte),
    district_name = nom_districte
  )

sections_l2015 <- read_bcn_wkt_csv(
  file.path(paths$raw_geo, "BarcelonaCiutat_SeccionsCensals.csv")
) |>
  transmute(
    layout = "L2015",
    district = as.integer(codi_districte),
    section = as.integer(codi_seccio_censal),
    barri = as.integer(codi_barri)
  )

# Pre-2010 layout ----------------------------------------------------------------

scin_path <- list.files(
  file.path(paths$raw_geo, "ua_2010"), "SCIN.*\\.shp$", full.names = TRUE
)
stopifnot(length(scin_path) == 1)

sections_l2008 <- st_read(scin_path, quiet = TRUE) |>
  st_transform(crs_bcn) |>
  clean_polygons() |>
  transmute(
    layout = "L2008",
    district = as.integer(CDISTRICTE),
    section = as.integer(SCINDTO)
  )

lookup_l2008 <- assign_barri_by_overlap(sections_l2008, barris)
sections_l2008 <- sections_l2008 |>
  left_join(lookup_l2008, by = c("district", "section"))

message(
  "L2008 sections whose largest overlap with a barri is < 90%: ",
  sum(lookup_l2008$overlap_share < 0.9), " of ", nrow(lookup_l2008)
)

# Lookup table -------------------------------------------------------------------

# The district of a section comes from its own code; the barri's district is
# kept separately (they can differ for pre-2010 sections on a border).
barri_names <- st_drop_geometry(barris) |>
  rename(barri_district = district)

section_lookup <- bind_rows(
  st_drop_geometry(sections_l2015) |> mutate(overlap_share = 1),
  st_drop_geometry(sections_l2015) |>
    mutate(layout = "L2010", overlap_share = 1),
  st_drop_geometry(sections_l2008)
) |>
  left_join(barri_names, by = "barri") |>
  mutate(in_area = in_study_area(barri)) |>
  select(layout, district, section, barri, barri_name, barri_district,
         district_name, overlap_share, in_area)

stopifnot(!anyDuplicated(section_lookup[, c("layout", "district", "section")]))

# Section geometries for maps (one sf with the two distinct geometries).
section_geo <- bind_rows(
  sections_l2015 |> select(layout, district, section),
  sections_l2015 |> mutate(layout = "L2010") |>
    select(layout, district, section),
  sections_l2008 |> select(layout, district, section)
)

stopifnot(
  identical(attr(section_geo, "sf_column"), "geometry"),
  !any(st_is_empty(section_geo)),
  all(st_geometry_type(section_geo) == "MULTIPOLYGON")
)

saveRDS(section_lookup, file.path(paths$processed, "section_lookup.rds"))
saveRDS(
  list(barris = barris, districts = districts, sections = section_geo),
  file.path(paths$processed, "geo.rds")
)

message("Study-area sections per layout:")
print(count(section_lookup, layout, in_area))
