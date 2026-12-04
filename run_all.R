# Run the full pipeline and render the report --------------------------------
#
# Usage (from the project root):  Rscript run_all.R
# Set SKIP_IMPORT=1 to reuse data/processed/*.rds and only rebuild tables.

steps <- c(
  "R/01_download_geo.R",
  if (Sys.getenv("SKIP_IMPORT") != "1") "R/02_import_electoral.R",
  "R/03_geography.R",
  "R/04_build_tables.R",
  "R/05_sociodem.R"
)

for (s in steps) {
  message("\n== ", s)
  source(here::here(s), local = new.env(), encoding = "UTF-8")
}

message("\n== Tests")
testthat::test_dir(here::here("tests", "testthat"), reporter = "summary")

message("\n== Rendering report")
quarto_bin <- Sys.which("quarto")
if (!nzchar(quarto_bin)) stop("Quarto CLI not found on PATH.", call. = FALSE)
report <- here::here("reports", "informe.qmd")
status <- system2(quarto_bin, c("render", shQuote(report)))
if (status != 0) stop("Quarto render failed.", call. = FALSE)
message("Done: reports/informe.html")
