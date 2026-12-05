# Plot helpers ----------------------------------------------------------------
#
# A single visual system for the report: recessive grid and axes, text in
# neutral inks (never in series colours), conventional party colours.

ink <- list(
  text = "#1F2328",
  muted = "#5B6470",
  grid = "#E6E8EB",
  surface = "#FFFFFF",
  area = "#8C1D40",
  area_soft = "#F3E3E9",
  context = "#D5D8DC"
)

base_family <- "Segoe UI"

#' ggplot2 theme for the report
#'
#' @param base_size Base font size.
#' @param grid Which major grid lines to show: "y", "x", "xy" or "none".
theme_ud <- function(base_size = 11, grid = "y") {
  t <- ggplot2::theme_minimal(
    base_size = base_size, base_family = base_family
  ) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ink$text),
      plot.title = ggplot2::element_text(
        face = "bold", size = ggplot2::rel(1.2), margin = ggplot2::margin(b = 4)
      ),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(
        colour = ink$muted, margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        colour = ink$muted, size = ggplot2::rel(0.75), hjust = 0
      ),
      plot.caption.position = "plot",
      axis.text = ggplot2::element_text(colour = ink$muted),
      axis.title = ggplot2::element_text(
        colour = ink$muted,
        size = ggplot2::rel(0.85)
      ),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(
        colour = ink$grid,
        linewidth = 0.3
      ),
      strip.text = ggplot2::element_text(
        face = "bold", hjust = 0,
        colour = ink$text
      ),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      legend.key.size = ggplot2::unit(0.8, "lines"),
      plot.margin = ggplot2::margin(8, 12, 8, 8)
    )
  if (!grepl("x", grid)) {
    t <- t + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  }
  if (!grepl("y", grid)) {
    t <- t + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }
  t
}

#' Map theme: no axes, no grid
theme_map <- function(base_size = 10) {
  theme_ud(base_size = base_size, grid = "none") +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      # theme_ud() sets panel.grid.major explicitly, so blank it explicitly
      panel.grid = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank()
    )
}

#' Party colour scales restricted to the families present
#'
#' @param ... Passed to the ggplot2 manual scale.
scale_fill_party <- function(...) {
  ggplot2::scale_fill_manual(
    values = party_colors(), breaks = party_levels(), drop = TRUE, ...
  )
}

#' @rdname scale_fill_party
scale_colour_party <- function(...) {
  ggplot2::scale_colour_manual(
    values = party_colors(), breaks = party_levels(), drop = TRUE, ...
  )
}

#' Percentage label in Catalan style ("27,3 %")
#'
#' @param x Proportion (0-1).
#' @param accuracy Rounding accuracy.
pct <- function(x, accuracy = 0.1) {
  scales::percent(x, accuracy = accuracy, decimal.mark = ",", suffix = " %")
}

#' Percentage points with sign ("+4,2 pp")
#'
#' @param x Difference in proportions.
#' @param accuracy Rounding accuracy.
pp <- function(x, accuracy = 0.1) {
  out <- scales::number(
    100 * x,
    accuracy = accuracy, decimal.mark = ",", style_positive = "plus",
    suffix = " pp"
  )
  gsub("-", "−", out, fixed = TRUE)
}

#' Euro amount in Catalan style ("32.430 €")
#'
#' @param x Amounts.
#' @param scale Multiplier applied before formatting (e.g. 1e-3 for k€).
#' @param suffix Unit suffix.
eur <- function(x, scale = 1, suffix = " €") {
  out <- scales::number(x,
    accuracy = 1, scale = scale, big.mark = ".",
    decimal.mark = ",", suffix = suffix
  )
  out[is.na(x)] <- NA_character_
  out
}

#' Pick black or white text for a given fill colour
#'
#' @param fill Hex colours.
text_on <- function(fill) {
  rgb <- grDevices::col2rgb(fill) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ]
  # 0.179 is where contrast against black and white is equal (WCAG).
  unname(ifelse(lum > 0.179, ink$text, "#FFFFFF"))
}

#' Short barri names for plot labels
#'
#' @param x Official barri names.
short_barri <- function(x) {
  dplyr::recode(
    x,
    "Vallvidrera, el Tibidabo i les Planes" = "Vallvidrera-Tibidabo-Planes",
    "Sant Gervasi - la Bonanova" = "St. Gervasi-Bonanova",
    "Sant Gervasi - Galvany" = "St. Gervasi-Galvany",
    "el Putxet i el Farró" = "Putxet i el Farró",
    "les Tres Torres" = "Tres Torres"
  )
}

#' Export a figure as an editable vector PDF plus the data behind it
#'
#' The PDF is written with the Cairo device, which embeds the report fonts and
#' keeps text as text (editable in Illustrator, Inkscape, etc.). The data is
#' written as UTF-8 CSV with a byte-order mark so that Excel reads accents.
#'
#' @param plot A ggplot object.
#' @param data Data frame with the data shown in the figure (sf geometry is
#'   dropped).
#' @param name File name without extension.
#' @param width,height Size in inches.
#' @param dir Output directory (created if needed).
#' @return Invisibly, a named character vector with the `pdf` and `csv` paths.
export_figure <- function(plot, data, name, width, height,
                          dir = here::here("output", "figures", "fig-export")) {
  if (!inherits(plot, "ggplot")) {
    stop("`plot` must be a ggplot object.", call. = FALSE)
  }
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  out <- c(
    pdf = file.path(dir, paste0(name, ".pdf")),
    csv = file.path(dir, paste0(name, ".csv"))
  )
  ggplot2::ggsave(
    out[["pdf"]], plot,
    width = width, height = height, device = grDevices::cairo_pdf
  )
  if (inherits(data, "sf")) data <- sf::st_drop_geometry(data)
  readr::write_excel_csv(data, out[["csv"]], na = "")
  invisible(out)
}
