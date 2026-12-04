votes_fx <- tibble::tribble(
  ~election_id, ~unit, ~party, ~votes,
  "E1", "a", "PSC", 60L,
  "E1", "a", "PP", 30L,
  "E1", "a", "Altres", 5L,
  "E1", "b", "PSC", 10L,
  "E1", "b", "PP", 40L
)
turnout_fx <- tibble::tribble(
  ~election_id, ~unit, ~census, ~voters, ~null_votes, ~blank_votes,
  ~valid_votes,
  "E1", "a", 200L, 102L, 2L, 5L, 100L,
  "E1", "b", 100L, 51L, 1L, 0L, 50L
)

test_that("compute_shares divides by valid votes and completes parties", {
  s <- compute_shares(votes_fx, turnout_fx, c("election_id", "unit"))
  a <- s |> filter(unit == "a") |> arrange(party)
  expect_equal(a$share[a$party == "PSC"], 0.6)
  expect_equal(a$share[a$party == "PP"], 0.3)
  # party absent in unit b is completed with zero votes
  b_altres <- s |> filter(unit == "b", party == "Altres")
  expect_equal(b_altres$votes, 0L)
  expect_equal(b_altres$share, 0)
  expect_equal(nrow(s), 6)
})

test_that("compute_shares aggregates over units when not grouped by them", {
  s <- compute_shares(votes_fx, turnout_fx, "election_id")
  expect_equal(s$share[s$party == "PSC"], 70 / 150)
})

test_that("compute_shares errors on missing columns", {
  expect_error(
    compute_shares(select(votes_fx, -votes), turnout_fx, "election_id"),
    "Missing columns"
  )
})

test_that("compute_turnout computes turnout and blank share", {
  t <- compute_turnout(turnout_fx, "election_id")
  expect_equal(t$turnout, 153 / 300)
  expect_equal(t$blank_share, 5 / 150)
})

test_that("find_winner ignores 'Altres' and returns the margin", {
  s <- tibble::tribble(
    ~unit, ~party, ~share,
    "a", "Altres", 0.50,
    "a", "PSC", 0.30,
    "a", "PP", 0.20,
    "b", "PP", 0.45,
    "b", "PSC", 0.40
  )
  w <- find_winner(s, "unit")
  expect_equal(w$winner, c("PSC", "PP"))
  expect_equal(w$second, c("PP", "PSC"))
  expect_equal(w$margin, c(0.10, 0.05))
})

test_that("dissimilarity_index behaves as expected", {
  expect_equal(dissimilarity_index(c(0.5, 0.5), c(0.5, 0.5)), 0)
  expect_equal(dissimilarity_index(c(1, 0), c(0, 1)), 1)
  expect_equal(dissimilarity_index(c(0.6, 0.4), c(0.4, 0.6)), 0.2)
  expect_equal(dissimilarity_index(c(0.6, NA), c(0.6, 0)), 0)
  expect_error(dissimilarity_index(1:2, 1:3), "same length")
  expect_error(dissimilarity_index("a", "b"), "numeric")
})

test_that("pedersen_volatility compares consecutive elections of same type", {
  s <- tibble::tribble(
    ~election_id, ~date, ~type, ~party, ~share,
    "A1", as.Date("2010-01-01"), "A", "PSC", 0.6,
    "A1", as.Date("2010-01-01"), "A", "PP", 0.4,
    "G1", as.Date("2011-01-01"), "G", "PSC", 0.1,
    "G1", as.Date("2011-01-01"), "G", "PP", 0.9,
    "A2", as.Date("2012-01-01"), "A", "PSC", 0.5,
    "A2", as.Date("2012-01-01"), "A", "Vox", 0.5
  )
  v <- pedersen_volatility(s)
  expect_equal(nrow(v), 1)
  expect_equal(v$previous_id, "A1")
  # PSC -0.1, PP -0.4, Vox +0.5 -> (0.1 + 0.4 + 0.5) / 2
  expect_equal(v$volatility, 0.5)
})

test_that("add_swing returns the change versus previous same-type election", {
  s <- tibble::tribble(
    ~date, ~type, ~party, ~share,
    as.Date("2010-01-01"), "A", "PSC", 0.30,
    as.Date("2012-01-01"), "A", "PSC", 0.25,
    as.Date("2011-01-01"), "G", "PSC", 0.40
  )
  out <- add_swing(s) |> arrange(date)
  expect_equal(out$swing, c(NA, NA, -0.05))
})

test_that("safe_divide returns NA for zero or missing denominators", {
  expect_equal(safe_divide(c(1, 1, 1), c(2, 0, NA)), c(0.5, NA, NA))
})
