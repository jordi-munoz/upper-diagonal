# Load project functions (this is an analysis project, not a package).
suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
})
for (f in list.files(here::here("R", "functions"), "\\.R$", full.names = TRUE)) {
  source(f, encoding = "UTF-8")
}
