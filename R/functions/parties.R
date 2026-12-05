# Party harmonisation ---------------------------------------------------------
#
# Candidacy acronyms change from one election to the next (CiU -> DL -> CDC ->
# JxCat -> Junts+; ICV-EUiA -> ECP -> Comuns Sumar; ...). We map them onto
# stable political families. Rules are evaluated in order: the first match
# wins, so more specific patterns go first.

#' Ordered rules mapping acronyms (regex, case-insensitive) to families
#'
#' @return Tibble with columns `pattern` and `family`.
party_rules <- function() {
  tibble::tribble(
    ~pattern, ~family,
    # Coalitions / splinters that must be caught before broader patterns
    "^JXS[IÍ]", "JxSí",
    "PDECAT|^UNIO\\.CAT|^UNIÓ", "Altres",
    "FRONT REPUBLIC", "Altres",
    "ALIAN[CÇ]A", "Altres",
    "VALENTS", "Altres",
    "M[ÁA]S PA[IÍ]S", "Altres",
    # Main families
    "^PSC", "PSC",
    "^CIU$|^CIU[ -]|^DL$|^CDC$|JUNTS|^JXCAT|^CM$|TRIASXBCN|^CAT-JUNTS", "Junts",
    "^ERC|(^|[- +])ERC([- +]|$)|ESQUERRA REPUBLICANA", "ERC",
    "^PP$|^PP[ -]|^P\\.P\\.", "PP",
    "(^|[- ])CS$|^C'S$|^C'S[ -]|CIUTADANS", "Cs",
    "^VOX", "Vox",
    paste0(
      "ICV|EUIA|EN COM[UÚ]|^ECP|CATS[IÍ]QUEESPOT|CATCOM[UÚ]|COMUNS|",
      "BARCELONA EN COM|SUMAR|PODEM"
    ), "Comuns",
    "CUP|^C\\.U\\.P\\.|CAPGIREM", "CUP"
  )
}

#' Map raw candidacy acronyms to political families
#'
#' @param party_raw Character vector of acronyms as they appear in the data.
#' @return Character vector of families; unmatched acronyms become "Altres".
harmonize_party <- function(party_raw) {
  if (!is.character(party_raw)) {
    stop("`party_raw` must be a character vector.", call. = FALSE)
  }
  x <- toupper(squish(party_raw))
  out <- rep(NA_character_, length(x))
  rules <- party_rules()
  for (i in seq_len(nrow(rules))) {
    hit <- is.na(out) & grepl(rules$pattern[i], x, perl = TRUE)
    out[hit] <- rules$family[i]
  }
  out[is.na(out)] <- "Altres"
  out
}

#' Family order used everywhere (legend, stacking, palette assignment)
#'
#' The order is chosen so that adjacent colours remain distinguishable under
#' colour-vision deficiency (validated with the dataviz palette checker).
party_levels <- function() {
  c("Junts", "JxSí", "PSC", "ERC", "PP", "Cs", "Comuns", "Vox", "CUP", "Altres")
}

#' Conventional party colours
#'
#' @return Named character vector of hex colours.
party_colors <- function() {
  c(
    "Junts" = "#00968C",
    "JxSí" = "#005A54",
    "PSC" = "#D7191C",
    "ERC" = "#D99A00",
    "PP" = "#1F6FC0",
    "Cs" = "#F06A1E",
    "Comuns" = "#7B2D8E",
    "Vox" = "#4E9A2A",
    "CUP" = "#C9B800",
    "Altres" = "#A6A6A6"
  )
}

#' Long display names for families (used in tables and captions)
party_long_names <- function() {
  c(
    "Junts" = "CiU / Junts",
    "JxSí" = "Junts pel Sí",
    "PSC" = "PSC",
    "ERC" = "ERC",
    "PP" = "PP",
    "Cs" = "Ciutadans",
    "Comuns" = "ICV / Comuns",
    "Vox" = "Vox",
    "CUP" = "CUP",
    "Altres" = "Altres"
  )
}

#' Factor with the canonical family order
#'
#' @param x Character vector of families.
as_party_factor <- function(x) {
  factor(x, levels = party_levels())
}

# Political blocs --------------------------------------------------------------
#
# Two axes. Ideology: right (Junts, PP, Cs, Vox) vs left (PSC, ERC, Comuns,
# CUP). National: pro-sovereignty (Junts, ERC, CUP, JxSí) vs state-wide parties
# (PSC, PP, Cs, Vox; labelled "Constitucionalistes"), with Comuns on their
# own. JxSí has no ideology bloc because it joined CDC and ERC. Minor
# candidacies in "Altres" are added when
# they are relevant in some election (Unió, PDeCAT, Aliança, Front Republicà).

#' Regex patterns (on upper-case acronyms) for minor candidacies in each bloc
bloc_minor_patterns <- function() {
  c(
    Dreta = "^UNI[OÓ]|PDECAT|ALIAN[CÇ]A|^PXC$|^VALENTS|^SALF$|^UPYD$",
    Esquerra = "FRONT REPUBLIC|M[AÁ]S PA[IÍ]S",
    Sobiranistes = paste0(
      "^SI$|^RI[.]CAT$|PDECAT|FRONT REPUBLIC|PRIM[AÀ]RIES|ALIAN[CÇ]A|",
      "^ALHORA$"
    ),
    Constitucionalistes = "^SALF$|^UPYD$"
  )
}

#' Assign candidacies to ideological and national blocs
#'
#' @param party Character vector of families (output of harmonize_party()).
#' @param party_raw Character vector of raw acronyms, same length.
#' @return Tibble with columns `ideology` ("Dreta", "Esquerra" or NA) and
#'   `national` ("Sobiranistes", "Constitucionalistes", "Comuns" or NA).
party_blocs <- function(party, party_raw) {
  if (!is.character(party) || !is.character(party_raw)) {
    stop("`party` and `party_raw` must be character vectors.", call. = FALSE)
  }
  if (length(party) != length(party_raw)) {
    stop("`party` and `party_raw` must have the same length.", call. = FALSE)
  }
  raw <- toupper(squish(party_raw))
  pat <- bloc_minor_patterns()
  minor <- \(bl) party == "Altres" & grepl(pat[[bl]], raw, perl = TRUE)
  tibble::tibble(
    ideology = dplyr::case_when(
      party %in% c("Junts", "PP", "Cs", "Vox") | minor("Dreta") ~ "Dreta",
      party %in% c("PSC", "ERC", "Comuns", "CUP") | minor("Esquerra") ~
        "Esquerra",
      .default = NA_character_
    ),
    national = dplyr::case_when(
      party %in% c("Junts", "ERC", "CUP", "JxSí") | minor("Sobiranistes") ~
        "Sobiranistes",
      party %in% c("PSC", "PP", "Cs", "Vox") | minor("Constitucionalistes") ~
        "Constitucionalistes",
      party == "Comuns" ~ "Comuns",
      .default = NA_character_
    )
  )
}
