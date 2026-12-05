# 04 · Analysis tables ---------------------------------------------------------
#
# Builds every table used in the report:
#   * scope level: Part alta / Resta de Barcelona / Barcelona /
#                  Resta de Catalunya / Catalunya
#   * barri level: all 73 barris of Barcelona
#   * section level: sections of the study area
# Shares are over valid votes (candidacies + blank).

source(here::here("R", "00_setup.R"))

catalog <- readRDS(file.path(paths$processed, "election_catalog.rds"))
votes <- readRDS(file.path(paths$processed, "votes_section.rds"))
turnout <- readRDS(file.path(paths$processed, "turnout_section.rds"))
lookup <- readRDS(file.path(paths$processed, "section_lookup.rds"))

keys <- c("election_id", "district", "section")
bcn_code <- "08019"

# Attach layout, barri and study-area flag -------------------------------------

tag_sections <- function(d) {
  d |>
    left_join(select(catalog, election_id, layout), by = "election_id") |>
    left_join(
      select(lookup, layout, district, section, barri, barri_name, in_area),
      by = c("layout", "district", "section")
    ) |>
    mutate(
      is_bcn = muni_code == bcn_code,
      in_area = is_bcn & coalesce(in_area, FALSE)
    )
}

votes <- tag_sections(votes)
turnout <- tag_sections(turnout)

# Diagnostics: Barcelona sections without a barri ------------------------------
unmatched <- turnout |>
  filter(is_bcn, is.na(barri)) |>
  count(election_id, district, name = "n_sections")
message("Barcelona sections without barri (by election/district):")
print(unmatched)

unmatched_area <- unmatched |> filter(district %in% c(4L, 5L))
message(
  "Unmatched sections in districts 4-5: ",
  sum(unmatched_area$n_sections)
)

# Diagnostic: census stability of matched L2010 -> L2015 sections in the area.
census_check <- turnout |>
  filter(election_id %in% c("A20121", "A20151"), in_area) |>
  select(election_id, district, section, census) |>
  pivot_wider(names_from = election_id, values_from = census) |>
  mutate(ratio = A20151 / A20121)
message(
  "Census ratio A2015/A2012 per study-area section (L2010 -> L2015 match): ",
  paste(
    round(quantile(census_check$ratio, c(0, .05, .5, .95, 1), na.rm = TRUE), 2),
    collapse = " / "
  )
)

# Scope-level aggregates -------------------------------------------------------

scopes <- c(
  "Part alta", "Resta de Barcelona", "Barcelona",
  "Resta de Catalunya", "Catalunya"
)

expand_scopes <- function(d) {
  bind_rows(
    d |> filter(in_area) |> mutate(scope = "Part alta"),
    d |> filter(is_bcn, !in_area) |> mutate(scope = "Resta de Barcelona"),
    d |> filter(is_bcn) |> mutate(scope = "Barcelona"),
    d |> filter(!in_area) |> mutate(scope = "Resta de Catalunya"),
    d |> mutate(scope = "Catalunya")
  ) |>
    mutate(scope = factor(scope, levels = scopes))
}

info <- select(catalog, election_id, date, type, type_label, year, label)

shares_scope <- compute_shares(
  expand_scopes(votes), expand_scopes(turnout), c("election_id", "scope")
) |>
  left_join(info, by = "election_id") |>
  add_swing(by = "scope")

turnout_scope <- compute_turnout(
  expand_scopes(turnout), c("election_id", "scope")
) |>
  left_join(info, by = "election_id")

winners_scope <- find_winner(shares_scope, c("election_id", "scope")) |>
  left_join(info, by = "election_id")

# Right vs left and pro-sovereignty vs state-wide parties
blocs_scope <- compute_bloc_shares(
  expand_scopes(votes), expand_scopes(turnout), c("election_id", "scope")
) |>
  left_join(info, by = "election_id")

# Barri-level aggregates (all of Barcelona) ------------------------------------

barri_info <- lookup |>
  filter(layout == "L2015") |>
  distinct(barri, barri_name, barri_district, district_name) |>
  mutate(in_area = in_study_area(barri))

shares_barri <- compute_shares(
  filter(votes, is_bcn, !is.na(barri)),
  filter(turnout, is_bcn, !is.na(barri)),
  c("election_id", "barri")
) |>
  left_join(barri_info, by = "barri") |>
  left_join(info, by = "election_id") |>
  add_swing(by = "barri")

turnout_barri <- compute_turnout(
  filter(turnout, is_bcn, !is.na(barri)), c("election_id", "barri")
) |>
  left_join(barri_info, by = "barri") |>
  left_join(info, by = "election_id")

# The five barris with the lowest turnout in each election, pooled
turnout_low <- low_turnout_barris(turnout_barri, n = 5) |>
  left_join(info, by = "election_id")

winners_barri <- find_winner(shares_barri, c("election_id", "barri")) |>
  left_join(barri_info, by = "barri") |>
  left_join(info, by = "election_id")

# Section-level (study area only) ----------------------------------------------

sec_keys <- c("election_id", "layout", "district", "section")

shares_section <- compute_shares(
  filter(votes, in_area), filter(turnout, in_area), sec_keys
) |>
  left_join(select(lookup, layout, district, section, barri, barri_name),
    by = c("layout", "district", "section")
  ) |>
  left_join(info, by = "election_id")

winners_section <- find_winner(shares_section, sec_keys) |>
  left_join(info, by = "election_id")

turnout_section_area <- compute_turnout(filter(turnout, in_area), sec_keys) |>
  left_join(info, by = "election_id")

# Distinctiveness and volatility -----------------------------------------------

dissimilarity <- shares_scope |>
  filter(
    scope %in% c("Part alta", "Resta de Catalunya", "Resta de Barcelona")
  ) |>
  select(election_id, scope, party, share) |>
  pivot_wider(names_from = scope, values_from = share, values_fill = 0) |>
  group_by(election_id) |>
  summarise(
    vs_rest_catalonia = dissimilarity_index(`Part alta`, `Resta de Catalunya`),
    vs_rest_bcn = dissimilarity_index(`Part alta`, `Resta de Barcelona`),
    .groups = "drop"
  ) |>
  left_join(info, by = "election_id")

volatility_scope <- pedersen_volatility(
  shares_scope |> filter(scope %in% c("Part alta", "Catalunya")),
  by = "scope"
) |>
  left_join(select(info, election_id, date, label, type_label),
    by = "election_id"
  )

# What is inside "Altres" in the study area (top candidacies) ------------------

valid_area <- turnout |>
  filter(in_area) |>
  group_by(election_id) |>
  summarise(valid_votes = sum(valid_votes), .groups = "drop")

altres_detail <- votes |>
  filter(in_area, party == "Altres") |>
  group_by(election_id, party_raw) |>
  summarise(votes = sum(votes), .groups = "drop") |>
  inner_join(valid_area, by = "election_id") |>
  mutate(share = votes / valid_votes) |>
  group_by(election_id) |>
  slice_max(share, n = 3, with_ties = FALSE) |>
  ungroup() |>
  left_join(info, by = "election_id")

# Save -------------------------------------------------------------------------

tables <- list(
  shares_scope = shares_scope,
  turnout_scope = turnout_scope,
  winners_scope = winners_scope,
  blocs_scope = blocs_scope,
  shares_barri = shares_barri,
  turnout_barri = turnout_barri,
  turnout_low = turnout_low,
  winners_barri = winners_barri,
  shares_section = shares_section,
  winners_section = winners_section,
  turnout_section = turnout_section_area,
  dissimilarity = dissimilarity,
  volatility = volatility_scope,
  altres_detail = altres_detail,
  catalog = catalog
)

saveRDS(tables, file.path(paths$processed, "analysis_tables.rds"))

# Tidy CSV exports for reuse outside R
iwalk(
  tables[c(
    "shares_scope", "turnout_scope", "winners_scope", "blocs_scope",
    "turnout_low", "shares_barri",
    "winners_barri", "dissimilarity", "volatility"
  )],
  \(d, nm) write_csv(d, file.path(paths$tables, paste0(nm, ".csv")))
)

message("Analysis tables saved.")
print(
  winners_scope |>
    filter(scope %in% c("Part alta", "Catalunya")) |>
    select(label, scope, winner, winner_share) |>
    pivot_wider(names_from = scope, values_from = c(winner, winner_share)),
  n = 30
)
