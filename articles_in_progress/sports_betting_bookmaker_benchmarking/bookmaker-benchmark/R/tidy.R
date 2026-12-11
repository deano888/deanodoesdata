# ---------------------------------------------------------------------------
# tidy.R  -  read raw CSVs, harmonise column names across seasons, and reshape
# to one row per match x market x timing x bookmaker.
#
# Output columns:
#   league, season, match_id, date, home, away, hg, ag, ftr,
#   market ("1X2" | "OU25"), timing ("pre" | "close"), book,
#   o1, o2, o3   (1X2: home/draw/away; OU25: over/under, o3 = NA)
# ---------------------------------------------------------------------------

read_fd <- function(path) {
  # football-data files often end with short blank rows; their parse warnings are harmless
  x <- suppressWarnings(readr::read_csv(path, col_types = readr::cols(.default = "c"),
                       locale = readr::locale(encoding = "latin1"),
                       name_repair = "minimal", show_col_types = FALSE,
                       progress = FALSE))
  keep <- !is.na(names(x)) & names(x) != "" & !duplicated(names(x))
  x <- x[, keep, drop = FALSE]
  x[!is.na(x$HomeTeam) & x$HomeTeam != "", , drop = FALSE]
}

# Column names change over the years. Map old spellings to one scheme:
#   Pinnacle 1X2  PH/PD/PA        -> PSH/PSD/PSA   (and closing PCH -> PSCH)
#   Pinnacle O/U  P>2.5 / PC>2.5  -> PS>2.5 / PSC>2.5
#   Betbrain      BbMxH / BbAv>2.5 -> MaxH / Avg>2.5 (pre-2019/20 market max/avg)
harmonise_names <- function(x) {
  nm <- names(x)
  ren <- function(from, to) {
    for (i in seq_along(from)) {
      if (from[i] %in% nm && !(to[i] %in% nm)) nm[nm == from[i]] <<- to[i]
    }
  }
  ren(c("PH", "PD", "PA"),       c("PSH", "PSD", "PSA"))
  ren(c("PCH", "PCD", "PCA"),    c("PSCH", "PSCD", "PSCA"))
  ren(c("P>2.5", "P<2.5"),       c("PS>2.5", "PS<2.5"))
  ren(c("PC>2.5", "PC<2.5"),     c("PSC>2.5", "PSC<2.5"))
  ren(c("BbMxH", "BbMxD", "BbMxA", "BbAvH", "BbAvD", "BbAvA"),
      c("MaxH", "MaxD", "MaxA", "AvgH", "AvgD", "AvgA"))
  ren(c("BbMx>2.5", "BbMx<2.5", "BbAv>2.5", "BbAv<2.5"),
      c("Max>2.5", "Max<2.5", "Avg>2.5", "Avg<2.5"))
  names(x) <- nm
  x
}

parse_fd_date <- function(d) {
  out <- as.Date(d, format = "%d/%m/%Y")
  short <- !is.na(d) & nchar(d) == 8
  out[short] <- as.Date(d[short], format = "%d/%m/%y")
  out
}

num <- function(v) suppressWarnings(as.numeric(v))

tidy_season <- function(path, league) {
  season <- tools::file_path_sans_ext(basename(path))
  x <- harmonise_names(read_fd(path))

  base <- tibble::tibble(
    league = league, season = season, match_id = seq_len(nrow(x)),
    date = parse_fd_date(x$Date), home = x$HomeTeam, away = x$AwayTeam,
    hg = as.integer(x$FTHG), ag = as.integer(x$FTAG), ftr = x$FTR
  )

  books <- c(names(BOOKMAKERS), names(MARKET_SUMMARY))
  specs <- tidyr::expand_grid(book = books, timing = c("pre", "close"),
                              market = c("1X2", "OU25"))

  pieces <- purrr::pmap(specs, function(book, timing, market) {
    tag  <- if (timing == "close") "C" else ""
    sufx <- if (market == "1X2") c("H", "D", "A") else c(">2.5", "<2.5")
    cols <- paste0(book, tag, sufx)
    if (!all(cols %in% names(x))) return(NULL)
    out <- base
    out$market <- market; out$timing <- timing; out$book <- book
    out$o1 <- num(x[[cols[1]]]); out$o2 <- num(x[[cols[2]]])
    out$o3 <- if (market == "1X2") num(x[[cols[3]]]) else NA_real_
    out
  })
  dplyr::bind_rows(pieces)
}

tidy_league <- function(league, seasons) {
  files <- file.path(DIR_RAW, league, paste0(seasons, ".csv"))
  missing <- files[!file.exists(files)]
  if (length(missing)) warning("Missing raw files: ", paste(missing, collapse = ", "))
  files <- files[file.exists(files)]
  odds <- purrr::map_dfr(files, tidy_season, league = league)

  # keep only rows with a full, valid set of prices
  odds |>
    dplyr::filter(!is.na(hg), !is.na(ag), o1 > 1, o2 > 1,
                  market == "OU25" | o3 > 1)
}
