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
