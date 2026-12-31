# Spain's electricity, updated daily
# -----------------------------------------------------------------------------
# Collect -> check -> store. Works the same on your PC and on GitHub Actions.
#
#   First run:   downloads every day since START_DATE (about 2 minutes)
#   Later runs:  re-reads the last 14 days (figures get corrected) and fills gaps
#
# Run it from the project folder:  source("pipeline/update_electricity.R")
# Data: Red Electrica (REData API), https://www.ree.es/en/apidatos
# -----------------------------------------------------------------------------

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop('Please run install.packages("jsonlite") once, then try again.')
}

START_DATE   <- as.Date("2023-01-01")
REFRESH_DAYS <- 14     # re-read this many recent days
MAX_AGE_DAYS <- 5      # stop with an error if the newest day is older than this
OUT_FILE     <- "energy/electricity-today/electricity_daily.csv"
API          <- Sys.getenv("REDATA_API", "https://apidatos.ree.es")

if (!dir.exists(dirname(OUT_FILE))) {
  stop("Can't find ", dirname(OUT_FILE), ". Open deanodoesdata.Rproj first, ",
       "so R is working in the project folder.")
}

yesterday <- as.Date(format(Sys.time(), tz = "Europe/Madrid", "%Y-%m-%d")) - 1

# ---- 1. Collect --------------------------------------------------------------

download_json <- function(url, tries = 3) {
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))
  for (i in seq_len(tries)) {
    result <- tryCatch({
      status <- suppressWarnings(download.file(url, tmp, mode = "wb", quiet = TRUE))
      if (status != 0) stop("download failed")
      jsonlite::fromJSON(tmp, simplifyVector = FALSE)
    }, error = function(e) e)
    if (!inherits(result, "error")) return(result)
    message("  Attempt ", i, " failed: ", conditionMessage(result))
    if (i < tries) Sys.sleep(5 * i)
  }
  stop("Red Electrica did not answer after ", tries, " attempts: ", url)
}

# One tidy table: one row per day and technology
fetch_days <- function(from, to) {
  message("Downloading ", from, " to ", to)
  url <- paste0(API, "/en/datos/generacion/estructura-generacion",
                "?start_date=", from, "T00:00&end_date=", to, "T23:59&time_trunc=day")
  series <- download_json(url)$included
  if (length(series) == 0) stop("The answer from Red Electrica was empty.")

  tidy <- do.call(rbind, lapply(series, function(s) {
    v <- s$attributes$values
    if (length(v) == 0) return(NULL)
    data.frame(
      date   = substr(vapply(v, function(x) x$datetime, ""), 1, 10),
      source = s$attributes$title,
      type   = s$attributes$type,
      mwh    = vapply(v, function(x) as.numeric(x$value), 0)
    )
  }))

  # Red Electrica sometimes sends extra days we didn't ask for, and only for some
  # technologies. Keep the days we asked for, or those days would look incomplete.
  tidy <- tidy[tidy$date >= as.character(from) & tidy$date <= as.character(to), ]
  if (NROW(tidy) == 0) stop("No figures for the days we asked for.")
  tidy
}

# Group the 16 technologies into a few names everyone knows
to_group <- function(source, type) {
  renewable <- type %in% c("Renovable", "Renewable")
  ifelse(source == "Total generation",                       "total",
  ifelse(source == "Wind",                                   "wind",
  ifelse(source %in% c("Solar photovoltaic", "Thermal solar"), "solar",
  ifelse(source == "Hydro",                                  "hydro",
  ifelse(source == "Nuclear",                                "nuclear",
  ifelse(source == "Combined cycle",                         "gas",
  ifelse(renewable, "other_renewable", "other_nonrenewable")))))))
}

GROUPS <- c("wind", "solar", "hydro", "other_renewable",
            "nuclear", "gas", "other_nonrenewable", "total")

to_daily <- function(tidy) {
  tidy$group <- factor(to_group(tidy$source, tidy$type), levels = GROUPS)
  wide <- tapply(tidy$mwh, list(tidy$date, tidy$group), sum)
  wide[is.na(wide)] <- 0
  data.frame(date = rownames(wide), round(wide, 1), row.names = NULL)
}

old <- if (file.exists(OUT_FILE)) read.csv(OUT_FILE) else NULL

all_days <- seq(START_DATE, yesterday, by = "day")
needed   <- all_days[!(as.character(all_days) %in% old$date) |
                       all_days > yesterday - REFRESH_DAYS]

# Ask for 30 days at a time, newest first. An old stretch that fails is skipped
# and tried again next time; without the newest stretch there is no point going on.
stretch <- cumsum(c(TRUE, diff(needed) > 1))
block   <- ave(seq_along(needed), stretch, FUN = function(i) ceiling(rev(seq_along(i)) / 30))
chunks  <- split(needed, paste(stretch, block))
chunks  <- chunks[order(vapply(chunks, function(d) -as.numeric(max(d)), 0))]

new <- to_daily(fetch_days(min(chunks[[1]]), max(chunks[[1]])))
for (d in chunks[-1]) {
  Sys.sleep(1)
  got <- tryCatch(to_daily(fetch_days(min(d), max(d))), error = function(e) {
    message("  Skipped for now: ", conditionMessage(e))
    NULL
  })
  new <- rbind(new, got)
}
new <- new[new$date <= as.character(yesterday), ]

# New figures replace old ones for the same day
daily <- rbind(old[!(old$date %in% new$date), ], new)
daily <- daily[order(daily$date), ]

# ---- 2. Check ----------------------------------------------------------------
# If anything looks wrong we stop here, and yesterday's file stays as it was.

problems <- character()
parts <- rowSums(daily[setdiff(GROUPS, "total")])

checks <- list(
  "Repeated day"                    = duplicated(daily$date),
  "Parts don't add up to the total" = abs(parts - daily$total) > 0.005 * daily$total,
  "Total outside the possible range" = daily$total < 200000 | daily$total > 1300000
)
bad    <- Reduce(`|`, checks)
recent <- daily$date > as.character(yesterday - REFRESH_DAYS)

for (reason in names(checks)) {
  days <- daily$date[checks[[reason]]]
  if (length(days) > 0) {
    message("Check: ", reason, ": ", length(days), " day(s): ", paste(head(days, 10), collapse = ", "))
  }
}
# A few odd days long ago are left out. Odd days now, or a lot of them, stop everything.
if (any(bad & recent)) {
  problems <- c(problems, paste("Something is wrong with recent days:",
                                paste(daily$date[bad & recent], collapse = ", ")))
} else if (sum(bad) > 20) {
  problems <- c(problems, paste(sum(bad), "days failed the checks"))
} else {
  daily <- daily[!bad, ]
}

newest <- as.Date(max(daily$date))
if (yesterday - newest > MAX_AGE_DAYS) {
  problems <- c(problems, paste("No new data since", newest))
}
if (length(problems) > 0) {
  stop("Checks failed, nothing was saved.\n- ", paste(problems, collapse = "\n- "))
}

gaps <- setdiff(as.character(seq(START_DATE, newest, by = "day")), daily$date)
if (length(gaps) > 0) {
  message("Note: ", length(gaps), " missing day(s), will try again next time: ",
          paste(head(gaps, 5), collapse = ", "))
}

# ---- 3. Store ----------------------------------------------------------------

con <- file(OUT_FILE, open = "wb")   # same line endings on Windows and Linux
write.csv(daily, con, row.names = FALSE, quote = FALSE, eol = "\n")
close(con)

last  <- daily[nrow(daily), ]
share <- 100 * (last$wind + last$solar + last$hydro + last$other_renewable) / last$total
message("Done: ", nrow(daily), " days saved. Newest is ", last$date, ", with ",
        round(share, 1), "% renewable.")
