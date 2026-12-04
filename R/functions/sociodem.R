# Socio-economic indicators by census section ----------------------------------
#
# Source: INE, Atlas de Distribución de Renta de los Hogares (ADRH).
#   * table 30824: income indicators (renta media y mediana)
#   * table 30832: demographic indicators
# Both are long tables with columns Municipios; Distritos; Secciones;
# <indicator>; Periodo; Total, numbers in Spanish format ("17.698", "41,1").

#' Parse numbers written with Spanish separators
#'
#' @param x Character vector, e.g. "1.234,5".
#' @return Numeric vector; empty strings and "." become NA.
parse_es_number <- function(x) {
  x <- trimws(x)
  x[x %in% c("", ".", "..")] <- NA_character_
  x <- gsub(".", "", x, fixed = TRUE)
  as.numeric(sub(",", ".", x, fixed = TRUE))
}

#' Short keys for the ADRH indicators used in the study
#'
#' @param x INE indicator names.
#' @return Character vector of keys; NA for indicators not used.
adrh_indicator_key <- function(x) {
  keys <- c(
    "Renta neta media por persona" = "income_person",
    "Renta neta media por hogar" = "income_household",
    "Media de la renta por unidad de consumo" = "income_mean_uc",
    "Mediana de la renta por unidad de consumo" = "income_median_uc",
    "Renta bruta media por persona" = "gross_income_person",
    "Renta bruta media por hogar" = "gross_income_household",
    "Población" = "population",
    "Edad media de la población" = "age_mean",
    "Porcentaje de población menor de 18 años" = "pct_under18",
    "Porcentaje de población de 65 y más años" = "pct_65plus",
    "Tamaño medio del hogar" = "household_size",
    "Porcentaje de hogares unipersonales" = "pct_single_person",
    "Porcentaje de población española" = "pct_spanish"
  )
  unname(keys[x])
}

#' Read an ADRH table at census-section level
#'
#' @param path Path to an INE ADRH csv (national file or a regional extract).
#' @param years Optional integer vector of years to keep.
#' @return Long tibble: section_id, muni_code, district, section, indicator,
#'   year, value. Percentages are returned as proportions.
read_adrh <- function(path, years = NULL) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  d <- readr::read_delim(
    path,
    delim = ";", col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8"), progress = FALSE
  )
  names(d) <- gsub("﻿", "", names(d), fixed = TRUE)
  check_columns(d, c("Secciones", "Periodo", "Total"), path)
  names(d)[4] <- "indicator_name"

  out <- d |>
    dplyr::filter(!is.na(.data$Secciones), nzchar(.data$Secciones)) |>
    dplyr::mutate(
      section_id = substr(.data$Secciones, 1, 10),
      year = as.integer(.data$Periodo),
      indicator = adrh_indicator_key(.data$indicator_name),
      value = parse_es_number(.data$Total)
    ) |>
    dplyr::filter(!is.na(.data$indicator))

  if (!is.null(years)) {
    out <- dplyr::filter(out, .data$year %in% years)
  }

  out |>
    dplyr::mutate(
      muni_code = substr(.data$section_id, 1, 5),
      district = as.integer(substr(.data$section_id, 6, 7)),
      section = as.integer(substr(.data$section_id, 8, 10)),
      value = dplyr::if_else(
        startsWith(.data$indicator, "pct_"), .data$value / 100, .data$value
      )
    ) |>
    dplyr::select(
      "section_id", "muni_code", "district", "section",
      "indicator", "year", "value"
    )
}

#' Weighted mean over complete (value, weight) pairs
#'
#' @param x Values.
#' @param w Weights.
weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok) || sum(w[ok]) == 0) {
    return(NA_real_)
  }
  sum(x[ok] * w[ok]) / sum(w[ok])
}

#' Weighted percentile rank (share of total weight at or below each value)
#'
#' Units with a missing value or weight get NA and do not count in the total.
#'
#' @param x Values (e.g. income per person by section).
#' @param w Weights (e.g. population).
weighted_percentile <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  out <- rep(NA_real_, length(x))
  o <- which(ok)[order(x[ok])]
  out[o] <- cumsum(w[o]) / sum(w[o])
  out
}

#' Aggregate section indicators to larger areas
#'
#' Person-level indicators are weighted by population; household-level ones by
#' the number of households (population / mean household size).
#'
#' @param d Wide tibble with one row per section and the ADRH keys as columns.
#' @param by Grouping columns.
#' @return One row per group with n_sections, population and the indicators;
#'   pct_spanish is turned into pct_foreign.
summarise_profile <- function(d, by) {
  d |>
    dplyr::mutate(households = .data$population / .data$household_size) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      n_sections = dplyr::n(),
      income_person = weighted_mean(.data$income_person, .data$population),
      income_household = weighted_mean(
        .data$income_household,
        .data$households
      ),
      pct_foreign = 1 - weighted_mean(.data$pct_spanish, .data$population),
      age_mean = weighted_mean(.data$age_mean, .data$population),
      pct_65plus = weighted_mean(.data$pct_65plus, .data$population),
      pct_under18 = weighted_mean(.data$pct_under18, .data$population),
      household_size = sum(.data$population[!is.na(.data$households)]) /
        sum(.data$households, na.rm = TRUE),
      pct_single_person = weighted_mean(
        .data$pct_single_person,
        .data$households
      ),
      population = sum(.data$population, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::relocate("population", .after = "n_sections")
}

# Birthplace by continent (Ajuntament de Barcelona, padró) ------------------
#
# Open Data BCN file pad_mdb_lloc-naix-continent_edat-q_sexe: population on 1
# January by barri, continent of birth, five-year age group and sex. Codes
# follow the Catalan alphabetical order of continents (checked against known
# patterns: Asia-born are a third of el Raval; women dominate at 85+).
# Spain is part of "Europa". Cells below the disclosure threshold are "..".

#' Decode continent-of-birth codes
#'
#' @param code Character codes ("1"-"5", "999").
birthplace_continent <- function(code) {
  labels <- c(
    "1" = "Àfrica", "2" = "Amèrica", "3" = "Àsia", "4" = "Europa",
    "5" = "Oceania", "999" = "No consta"
  )
  factor(unname(labels[code]), levels = unname(labels))
}

#' Decode padró sex codes (1 = women, 2 = men)
#'
#' @param code Character codes.
padro_sex <- function(code) {
  unname(c("1" = "Dones", "2" = "Homes")[code])
}

#' Read the padró population by barri, continent of birth, age and sex
#'
#' @param path Path to the Open Data BCN csv.
#' @return Tibble: barri, barri_name, continent, age_q, age_from, sex, pop,
#'   confidential.
read_bcn_padro_continent <- function(path) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  d <- readr::read_csv(
    path,
    col_types = readr::cols(.default = "c"), progress = FALSE
  )
  check_columns(
    d, c("Codi_Barri", "Nom_Barri", "Valor", "LLOC_NAIX_CONTINENT", "EDAT_Q",
         "SEXE"),
    path
  )
  d |>
    dplyr::transmute(
      barri = as.integer(.data$Codi_Barri),
      barri_name = .data$Nom_Barri,
      continent = birthplace_continent(.data$LLOC_NAIX_CONTINENT),
      age_q = as.integer(.data$EDAT_Q),
      age_from = 5L * .data$age_q,
      sex = padro_sex(.data$SEXE),
      pop = suppressWarnings(as.numeric(.data$Valor)),
      confidential = .data$Valor == ".."
    )
}

#' Population by continent of birth and the profile of each group
#'
#' @param d Output of read_bcn_padro_continent() (optionally with extra
#'   grouping columns).
#' @param by Grouping columns.
#' @return One row per group and continent: pop, share of the group's
#'   population, and within each continent the share of women and of people
#'   aged under 20, 20-64 and 65+. Suppressed cells are left out.
summarise_origin <- function(d, by) {
  d |>
    dplyr::filter(!is.na(.data$pop)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "continent")))) |>
    dplyr::summarise(
      pop_women = sum(.data$pop[.data$sex == "Dones"]),
      pop_under20 = sum(.data$pop[.data$age_from < 20]),
      pop_20_64 = sum(.data$pop[.data$age_from >= 20 & .data$age_from < 65]),
      pop_65plus = sum(.data$pop[.data$age_from >= 65]),
      pop = sum(.data$pop),
      .groups = "drop"
    ) |>
    tidyr::complete(
      tidyr::nesting(!!!rlang::syms(by)), .data$continent,
      fill = list(pop = 0, pop_women = 0, pop_under20 = 0, pop_20_64 = 0,
                  pop_65plus = 0)
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::mutate(share = .data$pop / sum(.data$pop)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      pct_women = safe_divide(.data$pop_women, .data$pop),
      pct_under20 = safe_divide(.data$pop_under20, .data$pop),
      pct_20_64 = safe_divide(.data$pop_20_64, .data$pop),
      pct_65plus = safe_divide(.data$pop_65plus, .data$pop)
    ) |>
    dplyr::select(dplyr::all_of(by), "continent", "pop", "share",
                  "pct_women", "pct_under20", "pct_20_64", "pct_65plus")
}

# Official population (INE, Estadística Continua de Población) --------------

#' Read total population by municipality or census section
#'
#' Works with INE tables such as 68542 (municipalities) and 691xx (sections
#' by province). Keeps both sexes and all ages.
#'
#' @param path Path to the INE csv.
#' @param level Column holding the unit: "Municipios" or "Secciones".
#' @param year Reference year (1 January).
#' @return Tibble: code, name, pop.
read_ine_population <- function(path, level, year) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  d <- readr::read_delim(
    path,
    delim = ";", col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8"), progress = FALSE
  )
  names(d) <- gsub("﻿", "", names(d), fixed = TRUE)
  check_columns(d, c(level, "Sexo", "Edad", "Periodo", "Total"), path)
  # A unit row has its own level filled and the next finer level empty
  finer <- c(Municipios = "Secciones")[level]
  d <- d |>
    dplyr::filter(
      !is.na(.data[[level]]), .data$Sexo == "Total",
      .data$Edad == "Todas las edades", .data$Periodo == as.character(year)
    )
  if (!is.na(finer) && finer %in% names(d)) {
    d <- dplyr::filter(d, is.na(.data[[finer]]))
  }
  d |>
    dplyr::transmute(
      code = sub(" .*$", "", .data[[level]]),
      name = sub("^[^ ]+ ", "", .data[[level]]),
      pop = parse_es_number(.data$Total)
    )
}

#' Rank a sub-municipal unit as if it were a municipality of its own
#'
#' @param munis Tibble with code (5-digit INE municipality code) and pop.
#' @param unit_pop Population of the unit.
#' @param parent Code of the municipality the unit belongs to; its population
#'   is reduced by unit_pop.
#' @param provinces Optional 2-digit province codes to restrict the ranking.
#' @return Integer rank (1 = most populated).
rank_as_municipality <- function(munis, unit_pop, parent, provinces = NULL) {
  if (!parent %in% munis$code) {
    stop("Parent municipality not found: ", parent, call. = FALSE)
  }
  if (!is.null(provinces)) {
    munis <- dplyr::filter(munis, substr(.data$code, 1, 2) %in% provinces)
  }
  pops <- munis$pop
  pops[munis$code == parent] <- pops[munis$code == parent] - unit_pop
  as.integer(sum(pops > unit_pop) + 1)
}
