test_that("pct and pp format numbers in Catalan style", {
  expect_equal(pct(0.2734), "27,3 %")
  expect_equal(pct(0.5, 1), "50 %")
  expect_equal(pp(0.042), "+4,2 pp")
  expect_equal(pp(-0.1), "−10,0 pp")
  expect_equal(pp(0.153, 1), "+15 pp")
})

test_that("eur formats amounts in Catalan style", {
  expect_equal(eur(32430.4), "32.430 €")
  expect_equal(eur(c(999, NA)), c("999 €", NA))
  expect_equal(eur(25000, scale = 1e-3, suffix = " k€"), "25 k€")
})

test_that("text_on picks a readable ink for each fill", {
  expect_equal(text_on("#FFFFFF"), ink$text)
  expect_equal(text_on("#000000"), "#FFFFFF")
  expect_equal(text_on(party_colors()[["ERC"]]), ink$text)
  expect_equal(text_on(party_colors()[["PSC"]]), "#FFFFFF")
})

test_that("short_barri shortens only long names", {
  expect_equal(
    short_barri(c("Sant Gervasi - la Bonanova", "Sarrià", "Pedralbes")),
    c("St. Gervasi-Bonanova", "Sarrià", "Pedralbes")
  )
})

test_that("themes and party scales build valid ggplot objects", {
  expect_s3_class(theme_ud(), "theme")
  expect_s3_class(theme_ud(grid = "x"), "theme")
  expect_s3_class(theme_ud(grid = "none"), "theme")
  expect_s3_class(theme_map(), "theme")
  p <- ggplot2::ggplot(
    data.frame(x = 1:2, y = 1:2, p = c("PP", "PSC")),
    ggplot2::aes(x, y, fill = p, colour = p)
  ) +
    ggplot2::geom_point() +
    scale_fill_party() +
    scale_colour_party()
  built <- ggplot2::ggplot_build(p)
  expect_setequal(
    built$data[[1]]$colour,
    unname(party_colors()[c("PP", "PSC")])
  )
})

test_that("export_figure writes a vector PDF and the data as CSV", {
  dir <- withr::local_tempdir()
  p <- ggplot2::ggplot(data.frame(x = 1:2, y = 1:2), ggplot2::aes(x, y)) +
    ggplot2::geom_point()
  d <- data.frame(party = c("PP", "ERC"), share = c(0.4, 0.2))
  out <- export_figure(p, d, "fig-test", width = 4, height = 3, dir = dir)
  expect_named(out, c("pdf", "csv"))
  expect_true(all(file.exists(out)))
  # A PDF file, not a raster image
  expect_identical(readBin(out[["pdf"]], "raw", 4), charToRaw("%PDF"))
  csv <- readr::read_csv(out[["csv"]], show_col_types = FALSE)
  expect_equal(csv$party, d$party)
  expect_equal(csv$share, d$share)
})

test_that("export_figure drops sf geometry from the data", {
  dir <- withr::local_tempdir()
  pts <- sf::st_as_sf(
    data.frame(id = 1:2, lon = c(2.1, 2.2), lat = c(41.4, 41.5)),
    coords = c("lon", "lat"), crs = 4326
  )
  p <- ggplot2::ggplot(pts) +
    ggplot2::geom_sf()
  out <- export_figure(p, pts, "fig-sf", width = 3, height = 3, dir = dir)
  csv <- readr::read_csv(out[["csv"]], show_col_types = FALSE)
  expect_named(csv, "id")
})

test_that("export_figure validates its inputs", {
  d <- data.frame(a = 1)
  p <- ggplot2::ggplot(d)
  expect_error(export_figure("no", d, "x", 1, 1, tempdir()), "ggplot")
  expect_error(export_figure(p, "no", "x", 1, 1, tempdir()), "data frame")
})
