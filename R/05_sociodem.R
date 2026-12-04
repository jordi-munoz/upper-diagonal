# 05 · Socio-economic profile --------------------------------------------------
#
# Source: INE, Atlas de Distribución de Renta de los Hogares (ADRH), tables
# 30824 (income) and 30832 (demography), Catalan rows only
# (data/raw/sociodem/ine_<table>_catalunya.csv). Latest year: 2024.
#
# Builds:
#   * profile_scope : Part alta / Resta de Barcelona / Barcelona /
#                     Resta de Catalunya / Catalunya, 2015-2024
#   * profile_barri : the 73 barris of Barcelona, 2024
#   * section_cat   : every Catalan section, 2024 indicators + G2026 shares
#   * section_area  : study-area sections, 2024 indicators (for maps)

source(here::here("R", "00_setup.R"))

paths$raw_sociodem <- file.path(root, "data", "raw", "sociodem")

lookup <- readRDS(file.path(paths$processed, "section_lookup.rds"))
votes <- readRDS(file.path(paths$processed, "votes_section.rds"))
turnout <- readRDS(file.path(paths$processed, "turnout_section.rds"))

profile_year <- 2024L
bcn_code <- "08019"

# Read and reshape -------------------------------------------------------------

message("Reading ADRH tables...")
adrh <- bind_rows(
  read_adrh(file.path(paths$raw_sociodem, "ine_30824_catalunya.csv")),
  read_adrh(file.path(paths$raw_sociodem, "ine_30832_catalunya.csv"))
)
stopifnot(all(substr(adrh$muni_code, 1, 2) %in% c("08", "17", "25", "43")))

sections <- adrh |>
  pivot_wider(names_from = indicator, values_from = value)

# Barcelona has kept the 2015 section layout (1,068 sections) since 2014.
sections <- sections |>
  left_join(
    lookup |>
      filter(layout == "L2015") |>
      select(district, section, barri, barri_name, in_area) |>
      mutate(muni_code = bcn_code),
    by = c("muni_code", "district", "section")
  ) |>
  mutate(
    is_bcn = muni_code == bcn_code,
    in_area = is_bcn & coalesce(in_area, FALSE)
  )

unmatched <- sections |>
  filter(is_bcn, is.na(barri)) |>
  count(year)
message("Barcelona ADRH sections without barri, by year:")
print(unmatched)
n_area <- sections |>
  filter(year == profile_year, in_area) |>
  nrow()
message("Study-area sections in ", profile_year, ": ", n_area)
stopifnot(n_area == 102)

# Scope profiles ---------------------------------------------------------------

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

profile_scope <- summarise_profile(expand_scopes(sections), c("year", "scope"))

profile_barri <- sections |>
  filter(year == profile_year, is_bcn, !is.na(barri)) |>
  summarise_profile(c("barri", "barri_name")) |>
  mutate(in_area = in_study_area(barri))

# Section level: Catalonia, with G2026 vote shares -----------------------------

g26_keys <- c("muni_code", "district", "section")
g26 <- compute_shares(
  filter(votes, election_id == "G20261"),
  filter(turnout, election_id == "G20261"),
  g26_keys
) |>
  select(all_of(g26_keys), party, share) |>
  pivot_wider(names_from = party, values_from = share, names_prefix = "g26_")

section_cat <- sections |>
  filter(year == profile_year) |>
  mutate(
    pct_foreign = 1 - pct_spanish,
    # Population-weighted percentile of income per person within Catalonia
    income_pctile = weighted_percentile(income_person, population)
  ) |>
  left_join(g26, by = g26_keys)

match_rate <- mean(!is.na(section_cat$g26_PP))
message(
  "ADRH sections matched to G2026 results: ", round(100 * match_rate, 1),
  " %"
)
stopifnot(all(!is.na(section_cat$g26_PP[section_cat$in_area])))

section_area <- section_cat |> filter(in_area)

# Save -------------------------------------------------------------------------

sociodem <- list(
  year = profile_year,
  profile_scope = profile_scope,
  profile_barri = profile_barri,
  section_cat = section_cat,
  section_area = section_area
)
saveRDS(sociodem, file.path(paths$processed, "sociodem.rds"))

write_csv(profile_scope, file.path(paths$tables, "profile_scope.csv"))
write_csv(profile_barri, file.path(paths$tables, "profile_barri.csv"))

message("Socio-economic profile saved.")
print(
  profile_scope |>
    filter(year == profile_year) |>
    select(
      scope, population, income_person, pct_foreign, age_mean,
      pct_65plus, household_size
    ),
  width = Inf
)
