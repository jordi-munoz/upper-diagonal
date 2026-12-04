test_that("election_catalog is complete and consistent", {
  cat <- election_catalog()
  expect_equal(nrow(cat), 20)
  expect_false(anyDuplicated(cat$election_id) > 0)
  expect_true(all(cat$type %in% c("A", "G", "M")))
  expect_equal(cat$layout[cat$election_id == "A20061"], "L2008")
  expect_equal(cat$layout[cat$election_id == "G20111"], "L2010")
  expect_equal(cat$layout[cat$election_id == "A20241"], "L2015")
  # Every election now covers the whole of Catalonia (G2026 included).
  expect_false("catalonia_scope" %in% names(cat))
})

test_that("election_label distinguishes the two 2019 general elections", {
  expect_equal(
    election_label(c("G", "G", "A"), c(2019, 2019, 2024), c(1, 2, 1)),
    c("G 2019 (abr)", "G 2019 (nov)", "A 2024")
  )
  expect_error(election_label("A", c(1, 2), 1))
})

test_that("section_layout splits at 2010 and 2014", {
  d <- as.Date(c("2008-03-09", "2010-11-28", "2015-05-24", NA))
  expect_equal(section_layout(d), c("L2008", "L2010", "L2015", NA))
})

test_that("in_study_area = Pedralbes + Sarrià-St Gervasi minus Vallvidrera", {
  expect_equal(
    in_study_area(c(21, 22, 23, 24, 25, 26, 27, 19, 28, NA)),
    c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_equal(in_study_area("23"), TRUE)
  expect_equal(in_study_area(integer()), logical())
})

test_that("assign_barri_by_overlap picks the barri with largest overlap", {
  sq <- function(x0, y0, w, h) {
    st_polygon(list(rbind(
      c(x0, y0), c(x0 + w, y0), c(x0 + w, y0 + h), c(x0, y0 + h), c(x0, y0)
    )))
  }
  barris <- st_sf(
    barri = c(1L, 2L),
    geometry = st_sfc(sq(0, 0, 10, 10), sq(10, 0, 10, 10), crs = 25831)
  )
  sections <- st_sf(
    district = c(1L, 1L),
    section = c(1L, 2L),
    geometry = st_sfc(sq(2, 0, 10, 10), sq(14, 0, 4, 4), crs = 25831)
  )
  out <- assign_barri_by_overlap(sections, barris)
  expect_equal(out$barri, c(1L, 2L))
  expect_equal(out$overlap_share, c(0.8, 1))
})

test_that("clean_polygons drops stray lines and standardises the column", {
  poly <- st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  line <- st_linestring(rbind(c(2, 2), c(3, 3)))
  x <- st_sf(
    id = 1:2,
    geom = st_sfc(st_geometrycollection(list(poly, line)), poly, crs = 25831)
  )
  out <- clean_polygons(x)
  expect_equal(attr(out, "sf_column"), "geometry")
  expect_true(all(st_geometry_type(out) == "MULTIPOLYGON"))
  expect_equal(as.numeric(st_area(out)), c(1, 1))
  # layers with different original column names can now be row-bound
  y <- clean_polygons(st_sf(id = 3L, other = st_sfc(poly, crs = 25831)))
  expect_equal(nrow(dplyr::bind_rows(out, y)), 3)
  expect_false(any(st_is_empty(dplyr::bind_rows(out, y))))
})

test_that("check_columns reports missing columns", {
  expect_true(check_columns(data.frame(a = 1), "a", "x.csv"))
  expect_error(
    check_columns(data.frame(a = 1), c("a", "b"), "x.csv"),
    "Missing columns in x.csv: b"
  )
})

test_that("read_bcn_wkt_csv builds sf with lower-case names", {
  p <- tempfile(fileext = ".csv")
  writeLines(c(
    '"Codi_Districte","geometria_etrs89","geometria_wgs84"',
    '"05","POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))","x"'
  ), p)
  g <- read_bcn_wkt_csv(p)
  expect_s3_class(g, "sf")
  expect_true("codi_districte" %in% names(g))
  expect_false("geometria_wgs84" %in% names(g))
  expect_equal(sf::st_crs(g)$epsg, 25831L)
})
