# ---------------------------------------------------------------------------
# metrics.R  -  bookmaker panel selection and benchmarking metrics
#
# Margin (overround): sum(1 / odds) - 1. Lower = better value for punters.
# Fair probabilities: proportional (multiplicative) removal of the margin.
# Accuracy: log loss and Brier score of those fair probabilities vs results.
# Value vs the sharp close: EV of a 1-unit bet at the bookmaker's pre-match price,
#   using Pinnacle's margin-free CLOSING price as the "true" probability.
# ---------------------------------------------------------------------------

library(dplyr)

add_probs <- function(d) {
  d |>
    mutate(
      ir     = 1 / o1 + 1 / o2 + coalesce(1 / o3, 0),
      margin = ir - 1,
      y = case_when(
        market == "1X2"  & ftr == "H" ~ 1L,
        market == "1X2"  & ftr == "D" ~ 2L,
        market == "1X2"  & ftr == "A" ~ 3L,
        market == "OU25" & hg + ag > 2 ~ 1L,
        market == "OU25" ~ 2L
      ),
      p1 = (1 / o1) / ir, p2 = (1 / o2) / ir, p3 = (1 / o3) / ir,
      p_win   = case_when(y == 1 ~ p1, y == 2 ~ p2, y == 3 ~ p3),
      logloss = -log(p_win),
      brier   = (p1 - (y == 1))^2 + (p2 - (y == 2))^2 +
                coalesce((p3 - (y == 3))^2, 0)
    )
}

# --- which bookmakers priced (nearly) every match, season by season ----------
coverage_table <- function(odds, mk) {
  pre <- filter(odds, market == mk, timing == "pre")
  n_matches <- odds |> distinct(league, season, match_id) |>
    count(league, season, name = "n_matches")
  pre |>
    filter(book %in% names(BOOKMAKERS)) |>
    count(league, season, book, name = "n_priced") |>
    tidyr::complete(league, season = unique(n_matches$season), book,
                    fill = list(n_priced = 0L)) |>
    left_join(n_matches, by = c("league", "season")) |>
    mutate(market = mk, share = n_priced / n_matches,
           present = share >= COVERAGE_MIN)
}

# Longest recent window (>= MIN_SEASONS) in which at least MIN_BOOKS bookmakers
# are present every season. If no window reaches MIN_BOOKS, take the window with
# the most complete bookmakers (longest on ties).
choose_panel <- function(cov) {
  seasons <- sort(unique(cov$season))
  cand <- lapply(seq(length(seasons), min(MIN_SEASONS, length(seasons))), function(k) {
    win <- tail(seasons, k)
    books <- cov |>
      filter(season %in% win, !book %in% EXCLUDE_FROM_PANEL) |>
      group_by(book) |>
      summarise(all_present = all(present) && n() == k, .groups = "drop") |>
      filter(all_present) |> pull(book)
    books <- intersect(names(BOOKMAKERS), books)       # keep config order
    list(seasons = win, books = books, k = k, n = length(books))
  })
  ok <- Filter(function(z) z$n >= MIN_BOOKS, cand)
  pick <- if (length(ok)) ok[[1]] else {
    n <- vapply(cand, `[[`, 0L, "n")
    cand[[which(n == max(n))[1]]]
  }
  pick
}

# --- all metrics for one league x market -------------------------------------
benchmark_market <- function(odds, mk) {
  league <- unique(odds$league)
  cov    <- coverage_table(odds, mk)
  panel  <- choose_panel(cov)
  d      <- odds |> filter(market == mk) |> add_probs()

  # matches in the window priced by every panel bookmaker -> like-for-like sample
  common <- d |>
    filter(timing == "pre", season %in% panel$seasons, book %in% panel$books) |>
    count(season, match_id) |>
    filter(n == length(panel$books)) |>
    select(season, match_id)
  dc <- semi_join(d, common, by = c("season", "match_id"))

  pre_panel <- filter(dc, timing == "pre", book %in% panel$books)
  ps_close  <- filter(dc, timing == "close", book == "PS")

  # 1. margin by season: panel books + Pinnacle close (common sample),
  #    plus market average / best price over ALL seasons (market-level series)
  margin_panel <- bind_rows(pre_panel, ps_close) |>
    group_by(season, book, timing) |>
    summarise(n = n(), mean_margin = mean(margin), median_margin = median(margin),
              .groups = "drop") |>
    mutate(sample = "panel (common matches)")
  margin_market <- d |>
    filter(timing == "pre", book %in% names(MARKET_SUMMARY)) |>
    group_by(season, book, timing) |>
    summarise(n = n(), mean_margin = mean(margin), median_margin = median(margin),
              .groups = "drop") |>
    mutate(sample = "market (all matches)")
  margin_by_season <- bind_rows(margin_panel, margin_market)

  # 2. best price across the panel, and how often each book holds it
  long_prices <- pre_panel |>
    select(season, match_id, book, o1, o2, o3) |>
    tidyr::pivot_longer(c(o1, o2, o3), names_to = "outcome", values_to = "odds") |>
    filter(!is.na(odds))

  best <- long_prices |>
    group_by(season, match_id, outcome) |>
    mutate(best = odds == max(odds), n_best = sum(best)) |>
    ungroup()

  best_price <- best |>
    group_by(season, match_id, outcome) |>
    summarise(best_odds = max(odds), .groups = "drop") |>
    group_by(season, match_id) |>
    summarise(ir = sum(1 / best_odds), .groups = "drop") |>
    group_by(season) |>
    summarise(n = n(), mean_margin_best_of_panel = mean(ir - 1),
              share_arb = mean(ir < 1), .groups = "drop")

  top_price_share <- best |>
    group_by(season, book) |>
    summarise(share_top = sum(best / n_best) / n_distinct(paste(match_id, outcome)),
              share_top_incl_ties = mean(best), .groups = "drop")

  # 3. accuracy of margin-free probabilities (same matches for every book)
  acc_rows <- bind_rows(pre_panel, ps_close)
  accuracy_by_season <- acc_rows |>
    group_by(season, book, timing) |>
    summarise(n = n(), logloss = mean(logloss), brier = mean(brier), .groups = "drop")
  accuracy_overall <- acc_rows |>
    group_by(book, timing) |>
    summarise(n = n(), logloss = mean(logloss), brier = mean(brier), .groups = "drop")

  # 4. value of each pre-match price vs Pinnacle's margin-free closing price
  fair <- ps_close |>
    select(season, match_id, f1 = p1, f2 = p2, f3 = p3)
  ev_long <- pre_panel |>
    inner_join(fair, by = c("season", "match_id")) |>
    transmute(season, match_id, book,
              o_1 = o1, o_2 = o2, o_3 = o3, f_1 = f1, f_2 = f2, f_3 = f3) |>
    tidyr::pivot_longer(-c(season, match_id, book),
                        names_to = c(".value", "outcome"), names_sep = "_") |>
    filter(!is.na(o)) |>
    mutate(ev = f * o - 1,
           outcome = outcome_label(mk, outcome))
  ev_vs_close <- ev_long |>
    group_by(season, book, outcome) |>
    summarise(n = n(), mean_ev = mean(ev), share_positive_ev = mean(ev > 0),
              .groups = "drop")

  tag <- function(df) mutate(df, league = league, market = mk, .before = 1)
  list(
    panel = tibble::tibble(league = league, market = mk,
                           first_season = season_label(min(panel$seasons)),
                           last_season  = season_label(max(panel$seasons)),
                           n_seasons = panel$k, books = paste(panel$books, collapse = ", "),
                           n_books = panel$n, n_common_matches = nrow(common)),
    coverage           = cov |> relocate(market, .after = league),
    margin_by_season   = tag(margin_by_season),
    best_price         = tag(best_price),
    top_price_share    = tag(top_price_share),
    accuracy_by_season = tag(accuracy_by_season),
    accuracy_overall   = tag(accuracy_overall),
    ev_vs_close        = tag(ev_vs_close)
  )
}

outcome_label <- function(mk, idx) {
  lab <- if (mk == "1X2") c(`1` = "Home", `2` = "Draw", `3` = "Away")
         else c(`1` = "Over 2.5", `2` = "Under 2.5")
  unname(lab[idx])
}

# Short helper used in the run summary
book_name <- function(code, timing = "pre") {
  nm <- unname(c(BOOKMAKERS, MARKET_SUMMARY)[code])
  timing <- rep_len(timing, length(code))
  ifelse(timing == "close", paste(nm, "(close)"), nm)
}
