# Write lines to a temporary UTF-8 file and return its path
write_fixture <- function(lines) {
  path <- tempfile(fileext = ".csv")
  con <- file(path, open = "w", encoding = "UTF-8")
  writeLines(lines, con)
  close(con)
  path
}
