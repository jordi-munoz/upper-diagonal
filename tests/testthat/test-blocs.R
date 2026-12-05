test_that("party_blocs assigns the main families on both axes", {
  fam <- c("Junts", "PP", "Cs", "Vox", "PSC", "ERC", "Comuns", "CUP", "JxSí")
  b <- party_blocs(fam, fam)
  expect_named(b, c("ideology", "national"))
  expect_equal(
    b$ideology,
    c(rep("Dreta", 4), rep("Esquerra", 4), NA_character_)
  )
  expect_equal(
    b$national,
    c(
      "Sobiranistes", rep("Constitucionalistes", 4),
      "Sobiranistes", "Comuns", "Sobiranistes", "Sobiranistes"
    )
  )
})

test_that("party_blocs classifies the relevant minor candidacies", {
  raw <- c(
    "unio.cat", "PDeCAT-E-CiU", "ALIANÇA.CAT", "PxC", "VALENTS",
    "SALF", "UPyD", "FRONT REPUBLICÀ", "MÁS PAÍS", "SI", "RI.cat",
    "BCAP- PRIMÀRIES", "ALHORA", "PACMA"
  )
  b <- party_blocs(rep("Altres", length(raw)), raw)
  expect_equal(
    b$ideology,
    c(rep("Dreta", 7), "Esquerra", "Esquerra", rep(NA_character_, 5))
  )
  expect_equal(
    b$national,
    c(
      NA, "Sobiranistes", "Sobiranistes", NA, NA,
      "Constitucionalistes", "Constitucionalistes",
      "Sobiranistes", NA, "Sobiranistes", "Sobiranistes", "Sobiranistes",
      "Sobiranistes", NA
    )
  )
})

test_that("minor-party patterns only apply to candidacies in Altres", {
  # A main-family candidacy is never reclassified by its raw acronym
  b <- party_blocs("PSC", "SALF")
  expect_equal(b$ideology, "Esquerra")
  expect_equal(b$national, "Constitucionalistes")
})

test_that("party_blocs validates its inputs", {
  expect_error(party_blocs(1, "a"), "character")
  expect_error(party_blocs(c("PP", "PSC"), "PP"), "same length")
})

votes_bl <- tibble::tribble(
  ~election_id, ~unit, ~party, ~party_raw, ~votes,
  "E1", "a", "PP", "PP", 40L,
  "E1", "a", "PSC", "PSC", 30L,
  "E1", "a", "Comuns", "ECP", 10L,
  "E1", "a", "Altres", "PDeCAT", 5L,
  "E1", "a", "Altres", "PACMA", 5L,
  "E1", "b", "ERC", "ERC", 50L
)
turnout_bl <- tibble::tribble(
  ~election_id, ~unit, ~valid_votes,
  "E1", "a", 100L,
  "E1", "b", 60L
)

test_that("compute_bloc_shares sums blocs over valid votes", {
  s <- compute_bloc_shares(votes_bl, turnout_bl, c("election_id", "unit"))
  expect_named(
    s, c("election_id", "unit", "axis", "bloc", "votes", "valid_votes", "share")
  )
  a <- s |> filter(unit == "a")
  get <- \(d, bl) d$share[d$bloc == bl]
  expect_equal(get(a, "Dreta"), 0.45)
  expect_equal(get(a, "Esquerra"), 0.40)
  expect_equal(get(a, "Sobiranistes"), 0.05)
  expect_equal(get(a, "Constitucionalistes"), 0.70)
  expect_equal(get(a, "Comuns"), 0.10)
  # Every bloc is present in every unit, with zero when absent
  b <- s |> filter(unit == "b")
  expect_equal(nrow(b), 5)
  expect_equal(get(b, "Dreta"), 0)
  expect_equal(get(b, "Esquerra"), 50 / 60)
})

test_that("compute_bloc_shares errors on missing columns", {
  expect_error(
    compute_bloc_shares(
      select(votes_bl, -party_raw), turnout_bl, "election_id"
    ),
    "Missing columns"
  )
})

turnout_barri_fx <- tibble::tibble(
  election_id = rep(c("E1", "E2"), each = 4),
  barri = rep(1:4, 2),
  barri_name = rep(c("A", "B", "C", "D"), 2),
  census = rep(c(100L, 200L, 100L, 100L), 2),
  voters = c(50L, 80L, 90L, 70L, 60L, 60L, 30L, 95L)
) |>
  mutate(turnout = voters / census)

test_that("low_turnout_barris pools the n barris with the lowest turnout", {
  lo <- low_turnout_barris(turnout_barri_fx, n = 2)
  expect_equal(nrow(lo), 2)
  e1 <- lo |> filter(election_id == "E1")
  # E1: B (0.40) and A (0.50) -> (80 + 50) / (200 + 100)
  expect_equal(e1$turnout, 130 / 300)
  expect_equal(e1$barris, "B; A")
  expect_equal(e1$n_barris, 2L)
  e2 <- lo |> filter(election_id == "E2")
  # E2: B (0.30) and C (0.30) tie; both kept, order by barri code
  expect_equal(e2$barris, "B; C")
  expect_equal(e2$turnout, 90 / 300)
})

test_that("low_turnout_barris validates n", {
  expect_error(low_turnout_barris(turnout_barri_fx, n = 0), "positive")
  expect_error(
    low_turnout_barris(select(turnout_barri_fx, -census)),
    "Missing columns"
  )
})
