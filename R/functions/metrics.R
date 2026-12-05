# Electoral metrics ---------------------------------------------------------
#
# Shares are computed over valid votes (party votes + blank), the standard
# denominator in Spanish electoral statistics.

#' Aggregate votes by family and compute vote shares
#'
#' @param votes Long tibble with `party`, `votes` and grouping columns.
#' @param turnout Tibble with `valid_votes`, `census`, `voters` and the same
#'   grouping columns (already aggregated or not).
#' @param by Character vector of grouping columns (e.g. c("election_id",
#'   "unit")).
#' @return Tibble: by columns, party, votes, valid_votes, share (0-1).
compute_shares <- function(votes, turnout, by) {
  check_columns(votes, c(by, "party", "votes"), "votes")
  check_columns(turnout, c(by, "valid_votes"), "turnout")
  valid <- turnout |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(valid_votes = sum(.data$valid_votes), .groups = "drop")
  all_parties <- unique(votes[["party"]])
  votes |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "party")))) |>
    dplyr::summarise(votes = sum(.data$votes), .groups = "drop") |>
    tidyr::complete(
      tidyr::nesting(!!!rlang::syms(by)),
      party = all_parties,
      fill = list(votes = 0L)
    ) |>
    dplyr::inner_join(valid, by = by) |>
    dplyr::mutate(share = safe_divide(.data$votes, .data$valid_votes))
}

#' Turnout and composition of the vote by group
#'
#' @param turnout Tibble with census, voters, null, blank and valid votes.
#' @param by Grouping columns.
compute_turnout <- function(turnout, by) {
  turnout |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      dplyr::across(
        c("census", "voters", "null_votes", "blank_votes", "valid_votes"),
        \(x) sum(x, na.rm = TRUE)
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      turnout = safe_divide(.data$voters, .data$census),
      blank_share = safe_divide(.data$blank_votes, .data$valid_votes)
    )
}

#' Winner (largest family) and runner-up per group
#'
#' "Altres" is never declared the winner because it is not a party.
#'
#' @param shares Output of compute_shares().
#' @param by Grouping columns.
#' @return Tibble: by, winner, winner_share, second, second_share, margin.
find_winner <- function(shares, by) {
  shares |>
    dplyr::filter(.data$party != "Altres") |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::arrange(dplyr::desc(.data$share), .by_group = TRUE) |>
    dplyr::summarise(
      winner = dplyr::first(.data$party),
      winner_share = dplyr::first(.data$share),
      second = dplyr::nth(.data$party, 2),
      second_share = dplyr::nth(.data$share, 2),
      .groups = "drop"
    ) |>
    dplyr::mutate(margin = .data$winner_share - .data$second_share)
}

#' Duncan dissimilarity index between two share distributions
#'
#' Half the sum of absolute differences: the share of voters that would
#' have to change party for both distributions to be identical (0-1).
#'
#' @param a,b Numeric vectors of shares over the same, aligned categories.
dissimilarity_index <- function(a, b) {
  if (length(a) != length(b)) {
    stop("`a` and `b` must have the same length.", call. = FALSE)
  }
  if (!is.numeric(a) || !is.numeric(b)) {
    stop("`a` and `b` must be numeric.", call. = FALSE)
  }
  a[is.na(a)] <- 0
  b[is.na(b)] <- 0
  sum(abs(a - b)) / 2
}

#' Pedersen volatility between consecutive elections of the same type
#'
#' @param shares Tibble with election_id, date, type, party, share and any
#'   extra `by` columns (e.g. unit).
#' @param by Additional grouping columns.
#' @return Tibble: by, type, election_id, previous_id, volatility.
pedersen_volatility <- function(shares, by = character()) {
  check_columns(
    shares, c(by, "election_id", "date", "type", "party", "share"), "shares"
  )
  ids <- shares |>
    dplyr::distinct(.data$election_id, .data$date, .data$type) |>
    dplyr::arrange(.data$type, .data$date) |>
    dplyr::group_by(.data$type) |>
    dplyr::mutate(previous_id = dplyr::lag(.data$election_id)) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(.data$previous_id))

  # Complete so a party missing in one election counts as a 0 share.
  all_parties <- unique(shares[["party"]])
  cur <- shares |>
    dplyr::select(dplyr::all_of(c(by, "election_id", "party", "share"))) |>
    tidyr::complete(
      tidyr::nesting(!!!rlang::syms(c(by, "election_id"))),
      party = all_parties,
      fill = list(share = 0)
    )
  prev <- cur |>
    dplyr::rename(previous_id = "election_id", share_prev = "share")

  ids |>
    dplyr::inner_join(cur, by = "election_id", relationship = "many-to-many") |>
    dplyr::inner_join(prev, by = c(by, "previous_id", "party")) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(by, "type", "election_id", "previous_id")
    ))) |>
    dplyr::summarise(
      volatility = dissimilarity_index(.data$share, .data$share_prev),
      .groups = "drop"
    )
}

#' Change in share relative to the previous election of the same type
#'
#' @param shares Tibble with election_id, date, type, party, share.
#' @param by Additional grouping columns.
#' @return `shares` with `share_prev` and `swing` (percentage points / 100).
add_swing <- function(shares, by = character()) {
  shares |>
    dplyr::arrange(.data$date) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "type", "party")))) |>
    dplyr::mutate(
      share_prev = dplyr::lag(.data$share),
      swing = .data$share - .data$share_prev
    ) |>
    dplyr::ungroup()
}

#' Division that returns NA instead of Inf/NaN when the denominator is zero
#'
#' @param num,den Numeric vectors.
safe_divide <- function(num, den) {
  out <- num / den
  out[is.na(den) | den == 0] <- NA_real_
  out
}

#' Vote share of each political bloc
#'
#' @param votes Long tibble with `party`, `party_raw`, `votes` and the `by`
#'   columns.
#' @param turnout Tibble with `valid_votes` and the `by` columns.
#' @param by Grouping columns.
#' @return Tibble: by, axis ("ideology"/"national"), bloc, votes, valid_votes,
#'   share. Every bloc appears in every group (zero when absent).
compute_bloc_shares <- function(votes, turnout, by) {
  check_columns(votes, c(by, "party", "party_raw", "votes"), "votes")
  check_columns(turnout, c(by, "valid_votes"), "turnout")
  valid <- turnout |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(valid_votes = sum(.data$valid_votes), .groups = "drop")
  blocs <- tibble::tibble(
    axis = c(rep("ideology", 2), rep("national", 3)),
    bloc = c(
      "Dreta", "Esquerra", "Sobiranistes", "Constitucionalistes", "Comuns"
    )
  )
  tagged <- dplyr::bind_cols(votes, party_blocs(votes$party, votes$party_raw))
  long <- tagged |>
    tidyr::pivot_longer(
      c("ideology", "national"),
      names_to = "axis", values_to = "bloc"
    ) |>
    dplyr::filter(!is.na(.data$bloc)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "axis", "bloc")))) |>
    dplyr::summarise(votes = sum(.data$votes), .groups = "drop")
  valid |>
    dplyr::select(dplyr::all_of(by)) |>
    tidyr::crossing(blocs) |>
    dplyr::left_join(long, by = c(by, "axis", "bloc")) |>
    dplyr::mutate(votes = dplyr::coalesce(.data$votes, 0L)) |>
    dplyr::inner_join(valid, by = by) |>
    dplyr::mutate(share = safe_divide(.data$votes, .data$valid_votes))
}

#' Pooled turnout of the n barris with the lowest turnout in each election
#'
#' Ties are broken by barri code, so exactly n barris are kept.
#'
#' @param turnout_barri Tibble with election_id, barri, barri_name, census,
#'   voters and turnout.
#' @param n Number of barris to pool.
#' @return Tibble: election_id, n_barris, census, voters, turnout, barris
#'   (names separated by "; ", lowest first).
low_turnout_barris <- function(turnout_barri, n = 5) {
  check_columns(
    turnout_barri,
    c("election_id", "barri", "barri_name", "census", "voters", "turnout"),
    "turnout_barri"
  )
  if (!is.numeric(n) || length(n) != 1 || n < 1) {
    stop("`n` must be a positive number.", call. = FALSE)
  }
  turnout_barri |>
    dplyr::arrange(.data$election_id, .data$turnout, .data$barri) |>
    dplyr::group_by(.data$election_id) |>
    dplyr::slice_head(n = n) |>
    dplyr::summarise(
      n_barris = dplyr::n(),
      census = sum(.data$census),
      voters = sum(.data$voters),
      barris = paste(.data$barri_name, collapse = "; "),
      .groups = "drop"
    ) |>
    dplyr::mutate(turnout = safe_divide(.data$voters, .data$census)) |>
    dplyr::relocate("barris", .after = "turnout")
}
