# Election catalogue ---------------------------------------------------------
#
# Metadata for every election in data/raw/electoral. The election id follows
# the Generalitat de Catalunya convention: <type><year><round>, where type is
# A (Parlament), G (Congrés) or M (municipals).

#' Catalogue of elections included in the study
#'
#' @return A tibble with one row per election.
election_catalog <- function() {
  tibble::tribble(
    ~election_id, ~date,
    "A20061", "2006-11-01",
    "A20101", "2010-11-28",
    "A20121", "2012-11-25",
    "A20151", "2015-09-27",
    "A20171", "2017-12-21",
    "A20211", "2021-02-14",
    "A20241", "2024-05-12",
    "G20081", "2008-03-09",
    "G20111", "2011-11-20",
    "G20151", "2015-12-20",
    "G20161", "2016-06-26",
    "G20191", "2019-04-28",
    "G20192", "2019-11-10",
    "G20231", "2023-07-23",
    # Date inferred from the timestamp of the Ministry file (2026-11-30 03:12,
    # i.e. the night after polling day). Provisional count.
    "G20261", "2026-11-29",
    "M20071", "2007-05-27",
    "M20111", "2011-05-22",
    "M20151", "2015-05-24",
    "M20191", "2019-05-26",
    "M20231", "2023-05-28"
  ) |>
    dplyr::mutate(
      date = as.Date(date),
      type = substr(election_id, 1, 1),
      year = as.integer(substr(election_id, 2, 5)),
      round = as.integer(substr(election_id, 6, 6)),
      type_label = dplyr::recode(
        type,
        A = "Parlament", G = "Congrés", M = "Municipals"
      ),
      type_label = factor(
        type_label,
        levels = c("Parlament", "Congrés", "Municipals")
      ),
      label = election_label(type, year, round),
      # Section layout used by the Ajuntament de Barcelona at the time.
      layout = section_layout(date),
      # The 2026 file only covers the province of Barcelona.
      catalonia_scope = dplyr::if_else(
        election_id == "G20261", "Província de Barcelona", "Catalunya"
      )
    )
}

#' Short human-readable label, e.g. "A 2024" or "G 2019 (nov)"
#'
#' @param type Character vector with A/G/M.
#' @param year Integer year.
#' @param round Integer round within the year (1 or 2).
election_label <- function(type, year, round) {
  stopifnot(length(type) == length(year), length(year) == length(round))
  suffix <- dplyr::case_when(
    type == "G" & year == 2019 & round == 1 ~ " (abr)",
    type == "G" & year == 2019 & round == 2 ~ " (nov)",
    TRUE ~ ""
  )
  paste0(type, " ", year, suffix)
}

#' Section layout of Barcelona in force on a given date
#'
#' Barcelona redrew its census sections in 2009-2010 (1,482 -> 1,061) and
#' again slightly in 2013-2014 (1,061 -> 1,068).
#'
#' @param date Date vector.
#' @return Character vector: "L2008", "L2010" or "L2015".
section_layout <- function(date) {
  date <- as.Date(date)
  dplyr::case_when(
    is.na(date) ~ NA_character_,
    date < as.Date("2010-01-01") ~ "L2008",
    date < as.Date("2014-01-01") ~ "L2010",
    TRUE ~ "L2015"
  )
}
