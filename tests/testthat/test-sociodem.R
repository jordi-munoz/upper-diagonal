adrh_fixture <- function() {
  bom <- "﻿"
  sec <- "08019 Barcelona;0801905 Barcelona distrito 05;"
  write_fixture(c(
    paste0(
      bom, "Municipios;Distritos;Secciones;Indicadores de renta media;",
      "Periodo;Total"
    ),
    "08019 Barcelona;;;Renta neta media por persona;2024;20.326",
    "08019 Barcelona;0801905 Barcelona distrito 05;;Población;2024;150.000",
    paste0(
      sec, "0801905001 Barcelona sección 05001;",
      "Renta neta media por persona;2024;31.250"
    ),
    paste0(
      sec, "0801905001 Barcelona sección 05001;",
      "Renta neta media por persona;2023;30.100"
    ),
    paste0(
      sec, "0801905001 Barcelona sección 05001;",
      "Porcentaje de población española;2024;84,5"
    ),
    paste0(
      sec, "0801905012 Barcelona sección 05012;",
      "Población;2024;1.296"
    ),
    paste0(
      sec, "0801905012 Barcelona sección 05012;",
      "Tamaño medio del hogar;2024;"
    ),
    paste0(
      sec, "0801905012 Barcelona sección 05012;",
      "Indicador desconocido;2024;3"
    )
  ))
}

test_that("parse_es_number reads Spanish thousands and decimal marks", {
  expect_equal(
    parse_es_number(c("17.698", "41,1", "1.234,5", "", ".", NA, "7")),
    c(17698, 41.1, 1234.5, NA, NA, NA, 7)
  )
})

test_that("adrh_indicator_key maps INE names to short keys", {
  expect_equal(
    adrh_indicator_key(c(
      "Renta neta media por persona", "Población",
      "Porcentaje de hogares unipersonales", "Otro"
    )),
    c("income_person", "population", "pct_single_person", NA)
  )
})

test_that("read_adrh keeps section rows and parses codes and values", {
  out <- read_adrh(adrh_fixture())
  expect_named(out, c(
    "section_id", "muni_code", "district", "section",
    "indicator", "year", "value"
  ))
  # municipality/district totals and unknown indicators are dropped
  expect_equal(nrow(out), 5)
  expect_true(all(out$muni_code == "08019"))
  expect_true(all(out$district == 5L))
  expect_setequal(out$section, c(1L, 12L))
  inc <- out |> filter(indicator == "income_person", year == 2024L)
  expect_equal(inc$value, 31250)
  expect_equal(inc$section_id, "0801905001")
  # percentages become proportions
  expect_equal(out$value[out$indicator == "pct_spanish"], 0.845)
  expect_true(is.na(out$value[out$indicator == "household_size"]))
})

test_that("read_adrh filters years and validates its input", {
  out <- read_adrh(adrh_fixture(), years = 2023)
  expect_equal(unique(out$year), 2023L)
  expect_error(read_adrh("nope.csv"), "File not found")
  bad <- write_fixture(c("a;b;c", "1;2;3"))
  expect_error(read_adrh(bad), "Missing columns")
})

test_that("weighted_mean ignores incomplete pairs", {
  expect_equal(weighted_mean(c(1, 3, NA), c(1, 3, 10)), 2.5)
  expect_equal(weighted_mean(c(1, 3), c(NA, 2)), 3)
  expect_true(is.na(weighted_mean(c(NA, 1), c(1, NA))))
  expect_true(is.na(weighted_mean(numeric(0), numeric(0))))
})

test_that("summarise_profile weights by population and households", {
  d <- tibble::tibble(
    group = c("a", "a", "b"),
    population = c(1000, 3000, 500),
    income_person = c(20000, 40000, 10000),
    income_household = c(50000, 90000, 30000),
    household_size = c(2, 3, 2.5),
    pct_single_person = c(0.4, 0.2, 0.3),
    pct_spanish = c(0.9, 0.7, 0.8),
    age_mean = c(40, 50, 45),
    pct_65plus = c(0.2, 0.3, 0.25),
    pct_under18 = c(0.1, 0.2, 0.15)
  )
  out <- summarise_profile(d, "group")
  a <- out |> filter(group == "a")
  expect_equal(a$n_sections, 2L)
  expect_equal(a$population, 4000)
  expect_equal(a$income_person, (1000 * 20000 + 3000 * 40000) / 4000)
  # households: 500 and 1000
  expect_equal(a$household_size, 4000 / 1500)
  expect_equal(a$pct_single_person, (500 * 0.4 + 1000 * 0.2) / 1500)
  expect_equal(a$income_household, (500 * 50000 + 1000 * 90000) / 1500)
  expect_equal(a$pct_foreign, 1 - (1000 * 0.9 + 3000 * 0.7) / 4000)
  expect_equal(a$age_mean, 47.5)
  expect_equal(out$income_person[out$group == "b"], 10000)
})

test_that("weighted_percentile ranks by cumulative weight, ignoring NA", {
  # weights 1, 3, 1 sorted by x: 10 (w1), 20 (w3), 30 (w1); NA excluded
  out <- weighted_percentile(c(30, 10, NA, 20), c(1, 1, 100, 3))
  expect_equal(out, c(5 / 5, 1 / 5, NA, 4 / 5))
  expect_equal(weighted_percentile(c(5, 6), c(NA, 2)), c(NA, 1))
})

padro_fixture <- function() {
  write_fixture(c(
    paste0(
      "Data_Referencia,Codi_Districte,Nom_Districte,Codi_Barri,Nom_Barri,",
      "Valor,LLOC_NAIX_CONTINENT,EDAT_Q,SEXE"
    ),
    "2026-01-01,5,Sarrià-Sant Gervasi,23,Sarrià,10,2,5,1",
    "2026-01-01,5,Sarrià-Sant Gervasi,23,Sarrià,5,2,5,2",
    "2026-01-01,5,Sarrià-Sant Gervasi,23,Sarrià,..,3,0,2",
    "2026-01-01,5,Sarrià-Sant Gervasi,23,Sarrià,85,4,14,1",
    paste0(
      '2026-01-01,1,Ciutat Vella,4,"Sant Pere, Santa Caterina i la Ribera",',
      "20,1,2,2"
    )
  ))
}

test_that("birthplace_continent and padro_sex decode Open Data BCN codes", {
  expect_equal(
    as.character(birthplace_continent(c("1", "2", "3", "4", "5", "999"))),
    c("Àfrica", "Amèrica", "Àsia", "Europa", "Oceania", "No consta")
  )
  expect_equal(padro_sex(c("1", "2")), c("Dones", "Homes"))
})

test_that("read_bcn_padro_continent parses counts, codes and ages", {
  out <- read_bcn_padro_continent(padro_fixture())
  expect_named(out, c(
    "barri", "barri_name", "continent", "age_q", "age_from", "sex", "pop",
    "confidential"
  ))
  expect_equal(nrow(out), 5)
  expect_equal(out$barri, c(23L, 23L, 23L, 23L, 4L))
  expect_equal(out$barri_name[5], "Sant Pere, Santa Caterina i la Ribera")
  expect_equal(out$age_from, c(25L, 25L, 0L, 70L, 10L))
  expect_equal(out$sex[1:2], c("Dones", "Homes"))
  # ".." marks a suppressed small cell
  expect_true(is.na(out$pop[3]))
  expect_equal(out$confidential, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_error(read_bcn_padro_continent("nope.csv"), "File not found")
  expect_error(
    read_bcn_padro_continent(write_fixture(c("a,b", "1,2"))),
    "Missing columns"
  )
})

test_that("summarise_origin gives shares and the profile of each group", {
  d <- read_bcn_padro_continent(padro_fixture())
  out <- summarise_origin(d, "barri")
  s <- out |> filter(barri == 23L)
  expect_equal(s$pop[s$continent == "Amèrica"], 15)
  expect_equal(s$share[s$continent == "Amèrica"], 15 / 100)
  expect_equal(s$share[s$continent == "Europa"], 85 / 100)
  expect_equal(s$pct_women[s$continent == "Amèrica"], 10 / 15)
  expect_equal(s$pct_20_64[s$continent == "Amèrica"], 1)
  expect_equal(s$pct_65plus[s$continent == "Europa"], 1)
  expect_equal(s$pct_under20[s$continent == "Europa"], 0)
  # suppressed cells do not count
  expect_equal(s$pop[s$continent == "Àsia"], 0)
  expect_true(is.na(s$pct_women[s$continent == "Àsia"]))
})

test_that("read_ine_population keeps totals for the requested level and year", {
  bom <- "﻿"
  p <- write_fixture(c(
    paste0(bom, "Provincias;Municipios;Secciones;Sexo;Edad;Periodo;Total"),
    "08 Barcelona;08019 Barcelona;;Total;Todas las edades;2026;1.717.247",
    paste0("08 Barcelona;08019 Barcelona;0801905001 Barcelona sección 05001;",
           "Total;Todas las edades;2026;1.882"),
    paste0("08 Barcelona;08019 Barcelona;0801905001 Barcelona sección 05001;",
           "Total;Todas las edades;2025;1.895"),
    paste0("08 Barcelona;08019 Barcelona;0801905001 Barcelona sección 05001;",
           "Mujeres;Todas las edades;2026;1.000"),
    paste0("08 Barcelona;08019 Barcelona;0801905002 Barcelona sección 05002;",
           "Total;De 0 a 4 años;2026;50")
  ))
  s <- read_ine_population(p, "Secciones", 2026)
  expect_equal(s, tibble::tibble(code = "0801905001",
                                 name = "Barcelona sección 05001", pop = 1882))
  m <- read_ine_population(p, "Municipios", 2026)
  expect_equal(m$code, "08019")
  expect_equal(m$pop, 1717247)
  expect_error(read_ine_population("nope.csv", "Municipios", 2026),
               "File not found")
})

test_that("rank_as_municipality splits a unit off its parent and ranks it", {
  munis <- tibble::tibble(
    code = c("08019", "08101", "25120", "28079"),
    pop = c(1000, 300, 150, 3000)
  )
  # 160 taken from 08019: 840, 300, 160, 150 in Catalonia
  expect_equal(rank_as_municipality(munis, 160, "08019",
                                    provinces = c("08", "25")), 3L)
  expect_equal(rank_as_municipality(munis, 160, "08019"), 4L)
  expect_error(rank_as_municipality(munis, 160, "99999"), "not found")
})
