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

# Birthplace (Ajuntament de Barcelona, padró 2026) -----------------------------

padro <- read_bcn_padro_continent(file.path(
  paths$raw_sociodem, "2026_pad_mdb_lloc-naix-continent_edat-q_sexe.csv"
)) |>
  mutate(in_area = in_study_area(barri))
stopifnot(n_distinct(padro$barri) == 73)

padro_units <- bind_rows(
  padro |> filter(in_area) |> mutate(unit = "Part alta"),
  padro |> filter(!in_area) |> mutate(unit = "Resta de Barcelona"),
  padro |> mutate(unit = "Barcelona")
) |>
  mutate(unit = factor(unit, levels = scopes[1:3]))

origin_scope <- summarise_origin(padro_units, "unit")
origin_barri <- summarise_origin(padro, c("barri", "barri_name", "in_area"))

# Age-sex structure of each origin group (for population pyramids)
origin_pyramid <- padro_units |>
  filter(unit != "Barcelona", !is.na(pop)) |>
  group_by(unit, continent, age_from, sex) |>
  summarise(pop = sum(pop), .groups = "drop") |>
  group_by(unit, continent) |>
  mutate(share = pop / sum(pop)) |>
  ungroup()

padro_suppressed <- padro |>
  group_by(in_area) |>
  summarise(cells = sum(confidential), .groups = "drop")
message("Suppressed padró cells (< threshold), study area: ",
        padro_suppressed$cells[padro_suppressed$in_area])

# Size: population (INE, 1-1-2026), area and density, city ranking ---------

size_year <- 2026L
sec_pop <- read_ine_population(
  file.path(paths$raw_sociodem, "ine_69129_bcn_seccions_2026.csv"),
  "Secciones", size_year
) |>
  mutate(
    district = as.integer(substr(code, 6, 7)),
    section = as.integer(substr(code, 8, 10))
  ) |>
  left_join(
    lookup |> filter(layout == "L2015") |> select(district, section, in_area),
    by = c("district", "section")
  )
stopifnot(nrow(sec_pop) == 1068, !anyNA(sec_pop$in_area))

munis <- read_ine_population(
  file.path(paths$raw_sociodem, "ine_68542_municipis_2026.csv"),
  "Municipios", size_year
)
# The section file and the municipal file must agree for Barcelona
stopifnot(sum(sec_pop$pop) == munis$pop[munis$code == bcn_code])

geo <- readRDS(file.path(paths$processed, "geo.rds"))
barri_km2 <- geo$barris |>
  mutate(km2 = as.numeric(st_area(geometry)) / 1e6) |>
  st_drop_geometry() |>
  transmute(barri, in_area = in_study_area(barri), km2)

area_pop <- sum(sec_pop$pop[sec_pop$in_area])
size <- list(
  year = size_year,
  pop_area = area_pop,
  pop_bcn = sum(sec_pop$pop),
  km2_area = sum(barri_km2$km2[barri_km2$in_area]),
  km2_bcn = sum(barri_km2$km2),
  rank_catalonia = rank_as_municipality(
    munis, area_pop, bcn_code, provinces = c("08", "17", "25", "43")
  ),
  rank_spain = rank_as_municipality(munis, area_pop, bcn_code),
  n_munis_spain = nrow(munis)
)
# The two Catalan municipalities just below the study area
size$next_catalonia <- munis |>
  filter(substr(code, 1, 2) %in% c("08", "17", "25", "43"),
         pop < area_pop) |>
  slice_max(pop, n = 2) |>
  pull(name)
size$density_area <- size$pop_area / size$km2_area
size$density_bcn <- size$pop_bcn / size$km2_bcn
message(
  "Study area ", size_year, ": ", size$pop_area, " inhabitants, ",
  round(size$km2_area, 2), " km2, ", round(size$density_area), " inh/km2; ",
  "rank ", size$rank_catalonia, " in Catalonia, ", size$rank_spain, " in Spain"
)

# Save -------------------------------------------------------------------------

sociodem <- list(
  year = profile_year,
  profile_scope = profile_scope,
  profile_barri = profile_barri,
  section_cat = section_cat,
  section_area = section_area,
  padro_year = 2026L,
  origin_scope = origin_scope,
  origin_barri = origin_barri,
  origin_pyramid = origin_pyramid,
  padro_suppressed = padro_suppressed,
  size = size
)
saveRDS(sociodem, file.path(paths$processed, "sociodem.rds"))

write_csv(profile_scope, file.path(paths$tables, "profile_scope.csv"))
write_csv(profile_barri, file.path(paths$tables, "profile_barri.csv"))
write_csv(origin_barri, file.path(paths$tables, "origin_barri.csv"))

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
