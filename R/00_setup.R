# Setup: packages, paths and project functions ----------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(sf)
})

root <- here::here()

paths <- list(
  raw_electoral = file.path(root, "data", "raw", "electoral"),
  raw_geo = file.path(root, "data", "raw", "geo"),
  processed = file.path(root, "data", "processed"),
  tables = file.path(root, "output", "tables"),
  figures = file.path(root, "output", "figures")
)

invisible(lapply(paths, dir.create, recursive = TRUE, showWarnings = FALSE))

for (f in list.files(file.path(root, "R", "functions"), "\\.R$",
                     full.names = TRUE)) {
  source(f, encoding = "UTF-8")
}
