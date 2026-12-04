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
