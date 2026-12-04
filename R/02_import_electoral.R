# 02 · Import electoral results ------------------------------------------------
#
# Reads every election in data/raw/electoral into two long tables:
#   votes_section   : election x section x candidacy
#   turnout_section : election x section
# and adds the harmonised party family.

source(here::here("R", "00_setup.R"))

catalog <- election_catalog()

gencat_ids <- setdiff(catalog$election_id, "G20261")

gencat_path <- function(id, kind) {
  file.path(
    paths$raw_electoral, paste0(id, "_SE"),
    paste0(id, "-", kind, "-SE.csv")
  )
}

message("Reading gencat files...")
votes_gencat <- map(gencat_ids, \(id) {
  read_gencat_votes(gencat_path(id, "Vots"), id)
}) |>
  list_rbind()

turnout_gencat <- map(gencat_ids, \(id) {
  read_gencat_turnout(gencat_path(id, "Participació"), id)
}) |>
  list_rbind()

message("Reading Ministry files for G20261 (four Catalan provinces)...")
mir_files <- file.path(
  paths$raw_electoral, "G20261_SE",
  paste0(
    "mesas_escrutinio_2_", c("Barcelona", "Girona", "Lleida", "Tarragona"),
    ".csv"
  )
)
mir_parts <- map(mir_files, \(f) read_mir_mesas(f, "G20261"))
mir <- list(
  votes = list_rbind(map(mir_parts, "votes")),
  turnout = list_rbind(map(mir_parts, "turnout"))
)
stopifnot(setequal(
  unique(mir$turnout$province_code),
  c("08", "17", "25", "43")
))

votes_section <- bind_rows(votes_gencat, mir$votes) |>
  mutate(party = harmonize_party(party_raw)) |>
  select(
    election_id, muni_code, district, section,
    party_raw, party_name, party, votes
  )

turnout_section <- bind_rows(turnout_gencat, mir$turnout) |>
  select(
    election_id, muni_code, district, section,
    census, voters, null_votes, blank_votes, party_votes, valid_votes
  )

# Consistency checks -----------------------------------------------------------

# Votes per section must add up to the party votes in the turnout file.
check <- votes_section |>
  group_by(election_id, muni_code, district, section) |>
  summarise(sum_votes = sum(votes), .groups = "drop") |>
  inner_join(turnout_section,
    by = c("election_id", "muni_code", "district", "section")
  ) |>
  mutate(diff = sum_votes - party_votes)

bad <- check |> filter(abs(diff) > 0)
message(
  "Sections where candidacy votes != 'vots a candidatures': ", nrow(bad),
  " of ", nrow(check)
)
if (nrow(bad) > 0) {
  print(bad |> count(election_id, name = "n_sections"))
}

stopifnot(
  all(turnout_section$valid_votes >= turnout_section$party_votes, na.rm = TRUE),
  all(votes_section$votes >= 0)
)

saveRDS(votes_section, file.path(paths$processed, "votes_section.rds"))
saveRDS(turnout_section, file.path(paths$processed, "turnout_section.rds"))
saveRDS(catalog, file.path(paths$processed, "election_catalog.rds"))

message(
  "Saved ", nrow(votes_section), " vote rows and ",
  nrow(turnout_section), " section rows."
)
