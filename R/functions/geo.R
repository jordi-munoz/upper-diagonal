# Geography -------------------------------------------------------------------
#
# Barcelona boundaries from Open Data BCN (dataset 20170706-districtes-barris).
# All layers are projected to ETRS89 / UTM 31N (EPSG:25831).

crs_bcn <- 25831

#' Read an Open Data BCN CSV with a WKT geometry column into sf
#'
#' @param path Path to BarcelonaCiutat_*.csv.
#' @param wkt_col Name of the WKT column in ETRS89.
#' @return An sf object in EPSG:25831.
read_bcn_wkt_csv <- function(path, wkt_col = "geometria_etrs89") {
  d <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  # Column case is inconsistent across files (Codi_Districte vs codi_districte)
  names(d) <- tolower(names(d))
  check_columns(d, wkt_col, path)
  d <- d[, setdiff(names(d), "geometria_wgs84")]
  sf::st_as_sf(d, wkt = wkt_col, crs = crs_bcn) |>
    clean_polygons()
}

#' Make polygons valid, keep only polygonal parts and use a standard
#' geometry column name
#'
#' st_make_valid() can return GEOMETRYCOLLECTIONs (polygon + stray lines);
#' those are reduced to their polygonal part. The geometry column is renamed
#' to "geometry" so layers from different sources can be row-bound.
#'
#' @param x An sf object.
#' @return An sf object with MULTIPOLYGON geometries in column "geometry".
clean_polygons <- function(x) {
  x <- sf::st_make_valid(x)
  is_coll <- sf::st_geometry_type(x) == "GEOMETRYCOLLECTION"
  if (any(is_coll)) {
    g <- sf::st_geometry(x)
    # A GEOMETRYCOLLECTION is a list of sfg: keep its (multi)polygons only.
    g[is_coll] <- lapply(g[is_coll], \(gc) {
      polys <- Filter(\(p) inherits(p, c("POLYGON", "MULTIPOLYGON")), gc)
      sf::st_union(sf::st_sfc(polys))[[1]]
    }) |>
      sf::st_sfc(crs = sf::st_crs(x))
    sf::st_geometry(x) <- g
  }
  x <- sf::st_cast(x, "MULTIPOLYGON", warn = FALSE)
  sf::st_geometry(x) <- "geometry"
  x
}

#' Barris that make up the study area ("part alta")
#'
#' Pedralbes (21, Les Corts) and the barris of Sarrià-Sant Gervasi except
#' Vallvidrera, el Tibidabo i les Planes (22), which is mostly Collserola
#' forest and has a different social and electoral profile:
#' 23 Sarrià, 24 les Tres Torres, 25 Sant Gervasi - la Bonanova,
#' 26 Sant Gervasi - Galvany, 27 el Putxet i el Farró.
study_area_barris <- c(21L, 23L, 24L, 25L, 26L, 27L)

#' Is a unit inside the study area?
#'
#' Membership is defined by barri. Pre-2010 sections get the barri they
#' overlap most (see assign_barri_by_overlap()).
#'
#' @param barri Integer barri code.
#' @return Logical vector (FALSE for NA).
in_study_area <- function(barri) {
  barri <- as.integer(barri)
  !is.na(barri) & barri %in% study_area_barris
}

#' Assign each polygon of an old layout to the barri it overlaps most
#'
#' @param sections sf with columns district, section.
#' @param barris sf with column barri.
#' @return Tibble: district, section, barri, overlap_share (share of the
#'   section area falling in the assigned barri).
assign_barri_by_overlap <- function(sections, barris) {
  sections <- sections |>
    dplyr::mutate(.sid = dplyr::row_number(), .area = sf::st_area(sections))
  inter <- suppressWarnings(
    sf::st_intersection(
      sections[, c(".sid", "district", "section", ".area")],
      barris[, "barri"]
    )
  )
  inter$.ia <- sf::st_area(inter)
  inter |>
    sf::st_drop_geometry() |>
    dplyr::mutate(overlap_share = as.numeric(.data$.ia / .data$.area)) |>
    dplyr::group_by(.data$.sid) |>
    dplyr::slice_max(.data$overlap_share, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      district = .data$district,
      section = .data$section,
      barri = .data$barri,
      overlap_share = .data$overlap_share
    )
}
