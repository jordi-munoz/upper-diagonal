test_that("harmonize_party maps the main acronyms across elections", {
  input <- c(
    "CiU", "DL", "CDC", "JUNTSxCAT", "JxCat", "JxCAT-JUNTS", "CAT-JUNTS+",
    "TriasxBCN-CM", "JUNTS"
  )
  expect_equal(harmonize_party(input), rep("Junts", length(input)))

  expect_equal(
    harmonize_party(c("PSC-CpC", "PSC-PM", "PSC-CP", "PSC")),
    rep("PSC", 4)
  )
  expect_equal(
    harmonize_party(c("ERC", "ERC-Cat Sí", "ERC-SOBIRANISTES", "ERC-AM",
                      "UpB-ERC-Ri.Cat-Dcat", "ERC + BCN - NOVA - AM")),
    rep("ERC", 6)
  )
  expect_equal(
    harmonize_party(c("ICV-EUiA", "EN COMÚ", "ECP", "CatSíqueesPot",
                      "CatComú-Podem", "ECP-PEC", "SUMAR - ECP",
                      "COMUNS SUMAR", "BARCELONA EN COMÚ-E",
                      "COMUNS-FRONT AMPLI")),
    rep("Comuns", 10)
  )
  expect_equal(harmonize_party(c("Cs", "BCN Canvi-Cs")), c("Cs", "Cs"))
  expect_equal(harmonize_party(c("PP", "VOX", "VOX-PFYV")),
               c("PP", "Vox", "Vox"))
  expect_equal(
    harmonize_party(c("CUP", "CUP-Alt.Esq.", "C.U.P.", "CUP - DT",
                      "Capgirem BCN - AMUNT")),
    rep("CUP", 5)
  )
})

test_that("specific rules take precedence over broad ones", {
  expect_equal(harmonize_party("JxSí"), "JxSí")
  expect_equal(harmonize_party("PDeCAT-E-CiU"), "Altres")
  expect_equal(harmonize_party("unio.cat"), "Altres")
  expect_equal(harmonize_party("ALIANÇA.CAT"), "Altres")
  expect_equal(harmonize_party("FRONT REPUBLICÀ"), "Altres")
  expect_equal(harmonize_party("VALENTS"), "Altres")
})

test_that("harmonize_party does not over-match similar strings", {
  expect_equal(harmonize_party("RECORTES CERO"), "Altres")
  expect_equal(harmonize_party("PCPC"), "Altres")
  expect_equal(harmonize_party("PACMA"), "Altres")
  expect_equal(harmonize_party("UPyD"), "Altres")
})

test_that("harmonize_party handles whitespace, case and empty input", {
  expect_equal(harmonize_party("  psc  "), "PSC")
  expect_equal(harmonize_party(character()), character())
  expect_equal(harmonize_party(NA_character_), "Altres")
})

test_that("harmonize_party validates input type", {
  expect_error(harmonize_party(1:3), "character")
})

test_that("palette covers every family in order", {
  expect_setequal(names(party_colors()), party_levels())
  expect_setequal(names(party_long_names()), party_levels())
  expect_true(all(grepl("^#[0-9A-F]{6}$", party_colors())))
  expect_equal(levels(as_party_factor("PSC")), party_levels())
})
