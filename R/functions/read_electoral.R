# Readers for the raw electoral files -----------------------------------------
#
# Two sources:
#   * Generalitat de Catalunya (gencat) section-level CSVs: *-Vots-SE.csv and
#     *-Participació-SE.csv, semicolon separated, UTF-8 with (double) BOM.
#   * Ministerio del Interior (MIR) polling-station file used for G20261:
#     semicolon separated, fixed blocks of 4 fields per candidacy.
#
# All readers return a common long format keyed by
#   election_id, muni_code (5-digit INE), district, section.

#' Read a gencat semicolon CSV as character columns with clean names
#'
#' @param path Path to the CSV file.
#' @return A tibble with all columns as character.
read_gencat_csv <- function(path) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  d <- readr::read_delim(
    path,
    delim = ";",
    col_types = readr::cols(.default = readr::col_character()),
    locale = readr::locale(encoding = "UTF-8"),
    trim_ws = TRUE,
    progress = FALSE
  )
  names(d) <- clean_gencat_names(names(d))
  d
}

#' Strip BOMs and normalise gencat column names to snake_case
#'
#' @param x Character vector of column names.
clean_gencat_names <- function(x) {
  x <- gsub("\ufeff", "", x)
  x <- trimws(x)
  dplyr::recode(
    x,
    "Codi Província" = "province_code",
    "Nom Província" = "province_name",
    "Codi Vegueria" = "vegueria_code",
    "Nom Vegueria" = "vegueria_name",
    "Codi Comarca" = "comarca_code",
    "Nom Comarca" = "comarca_name",
    "Codi Municipi" = "muni_code",
    "Nom Municipi" = "muni_name",
    "Districte" = "district",
    "Secció" = "section",
    "Sigles Candidatura" = "party_raw",
    "Nom Candidatura" = "party_name",
    "Vots" = "votes",
    "Població" = "population",
    "Cens" = "census",
    "Abstenció" = "abstention",
    "Vots nuls" = "null_votes",
    "Vots en blanc" = "blank_votes",
    "Vots a candidatures" = "party_votes",
    "Vots vàlids" = "valid_votes"
  )
}

#' Parse an integer column that may contain blanks
#'
#' @param x Character vector.
as_int <- function(x) {
  suppressWarnings(as.integer(trimws(x)))
}

#' Read a gencat votes file (long: one row per section x candidacy)
#'
#' @param path Path to *-Vots-SE.csv.
#' @param election_id Election id, e.g. "A20241".
#' @return Tibble: election_id, muni_code, muni_name, comarca_name,
#'   province_code, district, section, party_raw, party_name, votes.
read_gencat_votes <- function(path, election_id) {
  d <- read_gencat_csv(path)
  required <- c("muni_code", "district", "section", "party_raw", "votes")
  check_columns(d, required, path)
  d |>
    dplyr::transmute(
      election_id = election_id,
      muni_code = sprintf("%05d", as_int(.data$muni_code)),
      muni_name = .data$muni_name,
      comarca_name = .data$comarca_name,
      province_code = sprintf("%02d", as_int(.data$province_code)),
      district = as_int(.data$district),
      section = as_int(.data$section),
      party_raw = squish(.data$party_raw),
      party_name = squish(.data$party_name),
      votes = as_int(.data$votes)
    ) |>
    dplyr::filter(!is.na(.data$votes))
}

#' Read a gencat participation file (one row per section)
#'
#' @param path Path to *-Participació-SE.csv.
#' @param election_id Election id.
#' @return Tibble with census, voters, abstention, null, blank, party and
#'   valid votes per section.
read_gencat_turnout <- function(path, election_id) {
  d <- read_gencat_csv(path)
  required <- c(
    "muni_code", "district", "section", "census", "null_votes",
    "blank_votes", "party_votes", "valid_votes"
  )
  check_columns(d, required, path)
  d |>
    dplyr::transmute(
      election_id = election_id,
      muni_code = sprintf("%05d", as_int(.data$muni_code)),
      muni_name = .data$muni_name,
      comarca_name = .data$comarca_name,
      province_code = sprintf("%02d", as_int(.data$province_code)),
      district = as_int(.data$district),
      section = as_int(.data$section),
      census = as_int(.data$census),
      null_votes = as_int(.data$null_votes),
      blank_votes = as_int(.data$blank_votes),
      party_votes = as_int(.data$party_votes),
      valid_votes = as_int(.data$valid_votes),
      voters = .data$valid_votes + .data$null_votes
    )
}

#' Read the Ministry polling-station (mesa) file and aggregate to sections
#'
#' Layout (1-based field positions, semicolon separated):
#'   2 CCAA, 3 province, 5 municipality (3 digits), 6 district, 7 section,
#'   8 mesa, 13 census, 16 voters, 20 blank votes, 22 null votes, then blocks
#'   of four fields per candidacy starting at 24: code, acronym, votes, pct.
#'
#' @param path Path to mesas_escrutinio_*.csv.
#' @param election_id Election id.
#' @return A list with `votes` and `turnout` tibbles in the gencat format.
read_mir_mesas <- function(path, election_id) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  lines <- readr::read_lines(path, locale = readr::locale(encoding = "UTF-8"))
  lines <- lines[nzchar(trimws(lines))]
  fields <- strsplit(lines, ";", fixed = TRUE)
  n_fields <- lengths(fields)
  if (any(n_fields < 27)) {
    stop("Unexpected MIR layout in ", path, call. = FALSE)
  }

  header <- tibble::tibble(
    row_id = seq_along(fields),
    province_code = vapply(fields, `[`, "", 3),
    muni3 = vapply(fields, `[`, "", 5),
    district = as_int(vapply(fields, `[`, "", 6)),
    section = as_int(vapply(fields, `[`, "", 7)),
    census = as_int(vapply(fields, `[`, "", 13)),
    voters = as_int(vapply(fields, `[`, "", 16)),
    blank_votes = as_int(vapply(fields, `[`, "", 20)),
    null_votes = as_int(vapply(fields, `[`, "", 22))
  ) |>
    dplyr::mutate(muni_code = paste0(.data$province_code, .data$muni3))

  party_blocks <- purrr::imap(fields, function(f, i) {
    starts <- seq(24, length(f) - 3, by = 4)
    tibble::tibble(
      row_id = i,
      party_code = trimws(f[starts]),
      party_raw = squish(f[starts + 1]),
      votes = as_int(f[starts + 2])
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(.data$party_code != "0000", nzchar(.data$party_raw))

  keys <- c("election_id", "muni_code", "province_code", "district", "section")

  votes <- party_blocks |>
    dplyr::left_join(header, by = "row_id") |>
    dplyr::mutate(election_id = election_id) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(keys, "party_raw")))) |>
    dplyr::summarise(votes = sum(.data$votes), .groups = "drop") |>
    dplyr::mutate(party_name = .data$party_raw)

  turnout <- header |>
    dplyr::mutate(election_id = election_id) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      dplyr::across(
        c("census", "voters", "blank_votes", "null_votes"), sum
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      valid_votes = .data$voters - .data$null_votes,
      party_votes = .data$valid_votes - .data$blank_votes
    )

  list(votes = votes, turnout = turnout)
}

#' Collapse internal whitespace and trim
#'
#' @param x Character vector.
squish <- function(x) {
  gsub("\\s+", " ", trimws(x))
}

#' Stop with an informative error if columns are missing
#'
#' @param d Data frame.
#' @param required Character vector of required names.
#' @param path File path, for the message.
check_columns <- function(d, required, path) {
  missing <- setdiff(required, names(d))
  if (length(missing) > 0) {
    stop(
      "Missing columns in ", basename(path), ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}
