bom <- "﻿﻿"

write_fixture <- function(lines) {
  path <- tempfile(fileext = ".csv")
  con <- file(path, open = "w", encoding = "UTF-8")
  writeLines(lines, con)
  close(con)
  path
}

test_that("read_gencat_votes parses old and new layouts", {
  old <- write_fixture(c(
    paste0(bom, "Codi Província;Nom Província;Codi Comarca;Nom Comarca;",
           "Codi Municipi;Nom Municipi;Districte;Secció;Sigles Candidatura;",
           "Nom Candidatura;Vots"),
    "8;Barcelona;13;Barcelonès;08019;Barcelona;5;12;CiU        ;Convergència i Unió   ;58"
  ))
  new <- write_fixture(c(
    paste0(bom, "Codi Província;Nom Província;Codi Vegueria;Nom Vegueria;",
           "Codi Comarca;Nom Comarca;Codi Municipi;Nom Municipi;Districte;",
           "Secció;Sigles Candidatura;Nom Candidatura;Vots"),
    "8;Barcelona;1;Barcelona;13;Barcelonès;08019;Barcelona;05;012;PP;Partit Popular;40"
  ))
  a <- read_gencat_votes(old, "A20061")
  b <- read_gencat_votes(new, "A20241")
  expect_equal(a$party_raw, "CiU")
  expect_equal(a$party_name, "Convergència i Unió")
  expect_equal(c(a$district, a$section), c(5L, 12L))
  expect_equal(c(b$district, b$section), c(5L, 12L))
  expect_equal(a$muni_code, "08019")
  expect_equal(b$votes, 40L)
  expect_equal(b$election_id, "A20241")
})

test_that("read_gencat_turnout derives voters from valid + null", {
  p <- write_fixture(c(
    paste0(bom, "Codi Província;Nom Província;Codi Comarca;Nom Comarca;",
           "Codi Municipi;Nom Municipi;Districte;Secció;Població;Cens;",
           "Participació 13:00;Participació 18:00;Participació 20:00;",
           "Abstenció;Vots nuls;Vots en blanc;Vots a candidatures;Vots vàlids"),
    "8;Barcelona;13;Barcelonès;08019;Barcelona;5;1;;1000;300;500;700;300;10;20;670;690"
  ))
  t <- read_gencat_turnout(p, "A20061")
  expect_equal(t$census, 1000L)
  expect_equal(t$valid_votes, 690L)
  expect_equal(t$voters, 700L)
})

test_that("readers fail clearly on missing files or columns", {
  expect_error(read_gencat_votes("nope.csv", "X"), "File not found")
  bad <- write_fixture(c("a;b", "1;2"))
  expect_error(read_gencat_votes(bad, "X"), "Missing columns")
})

test_that("read_mir_mesas aggregates polling stations to sections", {
  block <- function(code, sig, v) {
    sprintf("%s;%-10s;%08d;00000", code, sig, v)
  }
  empty <- paste(rep("0000;          ;00000000;00000", 78), collapse = ";")
  row <- function(mesa, census, voters, blank, null, psc, pp) {
    paste(
      "2611300312;09;08;9;019;05;001", mesa, "0801905001X;99;99;00001",
      sprintf("%08d;%08d;10000;%08d;08000;00000000;00000", census, census,
              voters),
      sprintf("%08d;00000;%08d;00000", blank, null),
      block("0041", "PSC", psc), block("0046", "PP", pp), empty, "",
      sep = ";"
    )
  }
  p <- write_fixture(c(
    row("A", 500, 400, 4, 6, 150, 240),
    row("B", 300, 200, 2, 3, 100, 95)
  ))
  out <- read_mir_mesas(p, "G20261")
  expect_equal(nrow(out$turnout), 1)
  expect_equal(out$turnout$muni_code, "08019")
  expect_equal(out$turnout$census, 800L)
  expect_equal(out$turnout$voters, 600L)
  expect_equal(out$turnout$valid_votes, 591L)
  expect_equal(out$turnout$party_votes, 585L)
  v <- out$votes |> arrange(party_raw)
  expect_equal(v$party_raw, c("PP", "PSC"))
  expect_equal(v$votes, c(335L, 250L))
  expect_equal(sum(v$votes), out$turnout$party_votes)
})

test_that("read_mir_mesas rejects malformed files", {
  p <- write_fixture("1;2;3")
  expect_error(read_mir_mesas(p, "G"), "Unexpected MIR layout")
  expect_error(read_mir_mesas("nope.csv", "G"), "File not found")
})

test_that("clean_gencat_names strips BOMs", {
  expect_equal(clean_gencat_names(c("﻿﻿Codi Municipi", "Vots")),
               c("muni_code", "votes"))
})
