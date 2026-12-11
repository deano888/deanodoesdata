# ---------------------------------------------------------------------------
# download.R  -  fetch season CSVs from football-data.co.uk into data/raw/
# Files are cached: completed seasons never change, so existing files are skipped.
# ---------------------------------------------------------------------------

download_league <- function(league, seasons, overwrite = FALSE) {
  dir <- file.path(DIR_RAW, league)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  for (s in seasons) {
    dest <- file.path(dir, paste0(s, ".csv"))
    if (file.exists(dest) && !overwrite) next
    url <- sprintf("%s/%s/%s.csv", BASE_URL, s, league)
    message("  downloading ", url)
    ok <- tryCatch({
      utils::download.file(url, dest, quiet = TRUE, mode = "wb")
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) {
      if (file.exists(dest)) file.remove(dest)
      warning("Could not download ", url, call. = FALSE)
    }
    Sys.sleep(0.5)   # be polite to the site
  }
  invisible(list.files(dir, pattern = "\\.csv$", full.names = TRUE))
}
