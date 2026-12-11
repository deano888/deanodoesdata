# ---------------------------------------------------------------------------
# config.R  -  every setting you are likely to change lives here
# ---------------------------------------------------------------------------

# Leagues to process (football-data.co.uk division codes).
# Start with the Premier League; add codes to extend, e.g. c("E0", "E1", "SP1").
LEAGUES <- c("E0")

LEAGUE_NAMES <- c(
  E0 = "Premier League",  E1 = "Championship",   E2 = "League One",
  E3 = "League Two",      EC = "National League", SC0 = "Scottish Premiership",
  SP1 = "La Liga",        D1 = "Bundesliga",     I1 = "Serie A",
  F1 = "Ligue 1",         N1 = "Eredivisie",     P1 = "Primeira Liga",
  B1 = "Belgian Pro League", T1 = "Super Lig",   G1 = "Super League Greece"
)

# Season window -------------------------------------------------------------
N_SEASONS   <- 10    # seasons to download, ending with the last COMPLETE season
MIN_SEASONS <- 5     # shortest window we will accept for the bookmaker panel
MIN_BOOKS   <- 3     # prefer the longest window with at least this many complete books
LAST_SEASON_END_YEAR <- NULL   # NULL = work it out from today's date (e.g. 2026 -> 2025/26)

# A bookmaker counts as "present" in a season if it prices at least this share
# of that season's matches. It must be present in EVERY season of the window.
COVERAGE_MIN <- 0.97

# Bookmaker codes as used in football-data column names -> display names.
# Order here = fixed colour order in the charts (colour follows the bookmaker).
BOOKMAKERS <- c(
  PS   = "Pinnacle",       B365 = "Bet365",        BW  = "Bet&Win (bwin)",
  WH   = "William Hill",   IW   = "Interwetten",   LB  = "Ladbrokes",
  VC   = "VC Bet",         BV   = "BetVictor",     BFD = "Betfred",
  BMGM = "BetMGM",         CL   = "Coral",         `1XB` = "1xBet",
  BF   = "Betfair Sportsbook", SK = "Sky Bet",      PP  = "Paddy Power",
  BFE  = "Betfair Exchange"
)
MARKET_SUMMARY <- c(Max = "Market best price", Avg = "Market average")

# Never part of the ranked bookmaker panel (exchange prices are pre-commission).
EXCLUDE_FROM_PANEL <- c("BFE")

# Paths -----------------------------------------------------------------------
BASE_URL <- "https://www.football-data.co.uk/mmz4281"
DIR_RAW  <- "data/raw"
DIR_OUT  <- "data/processed"
DIR_FIG  <- "output/figures"

# Helpers ---------------------------------------------------------------------
last_complete_season_end <- function(today = Sys.Date()) {
  y <- as.integer(format(today, "%Y")); m <- as.integer(format(today, "%m"))
  if (m >= 6) y else y - 1L          # seasons finish by late May
}

season_codes <- function(n = N_SEASONS, end_year = LAST_SEASON_END_YEAR) {
  if (is.null(end_year)) end_year <- last_complete_season_end()
  ends <- seq(end_year - n + 1L, end_year)
  sprintf("%02d%02d", (ends - 1L) %% 100L, ends %% 100L)
}

season_label <- function(code) {      # "2526" -> "2025/26"
  paste0("20", substr(code, 1, 2), "/", substr(code, 3, 4))
}
