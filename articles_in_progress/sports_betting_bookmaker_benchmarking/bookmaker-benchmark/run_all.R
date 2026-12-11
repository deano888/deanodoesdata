# ---------------------------------------------------------------------------
# run_all.R  -  bookmaker margin benchmark (football-data.co.uk)
#
#   Rscript run_all.R            # or source("run_all.R") from RStudio
#
# Set the working directory to this project folder first.
# Packages: dplyr, tidyr, readr, purrr, ggplot2, scales
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr); library(ggplot2)
})
`%||%` <- function(a, b) if (is.null(a)) b else a

for (f in c("config.R", "download.R", "tidy.R", "metrics.R", "plots.R")) {
  source(file.path("R", f))
}
source("articles_in_progress/sports_betting_bookmaker_benchmarking/bookmaker-benchmark/R/metrics.R")
source("articles_in_progress/sports_betting_bookmaker_benchmarking/bookmaker-benchmark/R/config.R")
source("articles_in_progress/sports_betting_bookmaker_benchmarking/bookmaker-benchmark/R/download.R")
source("articles_in_progress/sports_betting_bookmaker_benchmarking/bookmaker-benchmark/R/tidy.R")
source("articles_in_progress/sports_betting_bookmaker_benchmarking/bookmaker-benchmark/R/plots.R")

seasons <- season_codes()
message("Seasons: ", season_label(seasons[1]), " to ", season_label(tail(seasons, 1)))
dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)

results <- list()
for (lg in LEAGUES) {
  message("\n== ", lg, " (", LEAGUE_NAMES[[lg]] %||% lg, ")")
  download_league(lg, seasons)
  odds <- tidy_league(lg, seasons)
  write_csv(odds, file.path(DIR_OUT, sprintf("odds_tidy_%s.csv", lg)))

  for (mk in c("1X2", "OU25")) {
    res <- benchmark_market(odds, mk)
    for (nm in names(res)) results[[nm]] <- bind_rows(results[[nm]], res[[nm]])
    p <- res$panel
    message(sprintf("  %-4s panel: %s to %s (%d seasons), %d books [%s], %d common matches",
                    mk, p$first_season, p$last_season, p$n_seasons, p$n_books,
                    p$books, p$n_common_matches))
  }
}

# one CSV per table, all leagues stacked (league column)
for (nm in names(results)) {
  write_csv(results[[nm]], file.path(DIR_OUT, paste0(nm, ".csv")))
}

for (lg in LEAGUES) plot_league(results, lg)

# quick console summary: average margin over the panel window
summary_tbl <- results$margin_by_season |>
  filter(sample == "panel (common matches)") |>
  group_by(league, market, book, timing) |>
  summarise(mean_margin = weighted.mean(mean_margin, n), .groups = "drop") |>
  arrange(league, market, mean_margin) |>
  mutate(bookmaker = book_name(book, timing),
         mean_margin = sprintf("%.2f%%", 100 * mean_margin)) |>
  select(league, market, bookmaker, mean_margin)
print(summary_tbl, n = Inf)
message("\nTables in ", DIR_OUT, "/, charts in ", DIR_FIG, "/")

books.by.year <- odds |> 
  group_by(season, book) |> 
  summarise(n = n() )

ps1617 <- odds |> 
            filter(season == 1617 & book == "PS")

close <- odds |> 
  filter(timing == "close")
