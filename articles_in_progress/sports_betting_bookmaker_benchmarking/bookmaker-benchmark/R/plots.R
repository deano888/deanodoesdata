# ---------------------------------------------------------------------------
# plots.R  -  quick-look ggplot charts per league (PNG, for checking the numbers;
# the website version can be made interactive later)
# ---------------------------------------------------------------------------

library(ggplot2)

# Colour follows the bookmaker, never its rank: fixed slots in config order.
SLOTS <- c("#257de0", "#f47230", "#00b894", "#f2a600",
           "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
book_colours <- function() {
  codes <- names(BOOKMAKERS)
  cols  <- c(SLOTS, rep("#8c8c8c", max(0, length(codes) - length(SLOTS))))
  pal   <- setNames(cols[seq_along(codes)], BOOKMAKERS[codes])
  c(pal, "Pinnacle (close)" = "#191919",
    "Market average" = "#8c8c8c", "Market best price" = "#8c8c8c")
}

theme_bench <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.3),
          axis.text = element_text(colour = "#666666"),
          plot.title = element_text(face = "bold", colour = "#191919"),
          plot.subtitle = element_text(colour = "#666666"),
          plot.caption = element_text(colour = "#666666", hjust = 0),
          legend.position = "top", legend.title = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0))
}

market_lab <- c("1X2" = "Match result (1X2)", "OU25" = "Over/Under 2.5 goals")
CAPTION <- "Data: football-data.co.uk. Pre-match odds collected Friday (weekend) / Tuesday (midweek) afternoons."

save_plot <- function(p, league, name, w = 8, h = 5) {
  dir.create(DIR_FIG, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(DIR_FIG, sprintf("%s_%s.png", league, name))
  ggsave(f, p, width = w, height = h, dpi = 150, bg = "white")
  f
}

plot_league <- function(res, league) {
  lname <- LEAGUE_NAMES[[league]] %||% league
  pal   <- book_colours()

  # 1. margin by season ------------------------------------------------------
  m <- res$margin_by_season |>
    filter(league == !!league) |>
    mutate(label = book_name(book, timing),
           season = season_label(season),
           market = market_lab[market],
           kind = ifelse(book %in% names(MARKET_SUMMARY), "market", "book")) |>
    filter(label != "Market best price")
  p1 <- ggplot(m, aes(season, mean_margin, colour = label, group = label)) +
    geom_line(aes(linetype = kind), linewidth = 0.8) +
    geom_point(size = 2) +
    scale_linetype_manual(values = c(book = "solid", market = "22"), guide = "none") +
    scale_colour_manual(values = pal) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
    facet_wrap(~market, ncol = 1, scales = "free_y") +
    labs(title = paste(lname, "- average bookmaker margin by season"),
         subtitle = "Bookmakers that priced every season in the window, on the same matches.\nDashed = market average (all bookmakers football-data records).",
         x = NULL, y = "Mean margin (overround - 1)", caption = CAPTION) +
    theme_bench()

  # 2. best available price -------------------------------------------------
  b <- bind_rows(
    res$best_price |> filter(league == !!league) |>
      transmute(market, season, value = mean_margin_best_of_panel, src = "Best of panel"),
    res$margin_by_season |> filter(league == !!league, book == "Max") |>
      transmute(market, season, value = mean_margin, src = "Market best price")
  ) |> mutate(season = season_label(season), market = market_lab[market])
  p2 <- ggplot(b, aes(season, value, colour = src, group = src)) +
    geom_hline(yintercept = 0, colour = "#999999", linewidth = 0.4) +
    geom_line(linewidth = 0.8) + geom_point(size = 2) +
    scale_colour_manual(values = c("Best of panel" = SLOTS[1], "Market best price" = "#8c8c8c")) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
    facet_wrap(~market, ncol = 1, scales = "free_y") +
    labs(title = paste(lname, "- margin if you always take the best price"),
         subtitle = "Below zero = arbitrage available.\nMarket best-price source changed in 2019/20 (Betbrain to football-data's own).",
         x = NULL, y = "Mean margin at best price", caption = CAPTION) +
    theme_bench()

  # 3. accuracy vs Pinnacle close --------------------------------------------
  a <- res$accuracy_overall |> filter(league == !!league)
  ref <- a |> filter(book == "PS", timing == "close") |> select(market, ref = logloss)
  a <- a |> inner_join(ref, by = "market") |>
    mutate(label = book_name(book, timing), diff = (logloss - ref) * 1000,
           market = market_lab[market]) |>
    filter(!(book == "PS" & timing == "close"))
  p3 <- ggplot(a, aes(diff, reorder(label, -diff), fill = label)) +
    geom_col(width = 0.6) +
    geom_vline(xintercept = 0, colour = "#191919", linewidth = 0.4) +
    scale_fill_manual(values = pal, guide = "none") +
    facet_wrap(~market, ncol = 1, scales = "free_y") +
    labs(title = paste(lname, "- forecast accuracy vs Pinnacle's closing line"),
         subtitle = "Extra log loss (x1000) of margin-free pre-match probabilities, same matches for every book.\n0 = as accurate as Pinnacle's close; lower is better.",
         x = "Log loss minus Pinnacle close (x1000)", y = NULL, caption = CAPTION) +
    theme_bench()

  # 4. value by outcome vs Pinnacle close ------------------------------------
  e <- res$ev_vs_close |> filter(league == !!league) |>
    group_by(market, book, outcome) |>
    summarise(mean_ev = weighted.mean(mean_ev, n), .groups = "drop") |>
    mutate(label = book_name(book), market = market_lab[market])
  p4 <- ggplot(e, aes(outcome, mean_ev, fill = label)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    geom_hline(yintercept = 0, colour = "#191919", linewidth = 0.4) +
    scale_fill_manual(values = pal) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
    facet_wrap(~market, scales = "free_x") +
    labs(title = paste(lname, "- expected return by outcome vs Pinnacle's closing line"),
         subtitle = "Mean EV of a pre-match bet, treating Pinnacle's margin-free close as the true probability.\nShows where each book loads its margin.",
         x = NULL, y = "Mean expected return", caption = CAPTION) +
    theme_bench()

  # 5. how often each book has the best price --------------------------------
  t <- res$top_price_share |> filter(league == !!league) |>
    group_by(market, book) |>
    summarise(share = mean(share_top), .groups = "drop") |>
    mutate(label = book_name(book), market = market_lab[market])
  p5 <- ggplot(t, aes(share, reorder(label, share), fill = label)) +
    geom_col(width = 0.6) +
    scale_fill_manual(values = pal, guide = "none") +
    scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
    facet_wrap(~market, ncol = 1, scales = "free_y") +
    labs(title = paste(lname, "- share of prices where each book is top"),
         subtitle = "Within the panel; ties shared equally.",
         x = "Share of best prices", y = NULL, caption = CAPTION) +
    theme_bench()

  c(save_plot(p1, league, "1_margin_by_season", h = 6.5),
    save_plot(p2, league, "2_best_price", h = 6.5),
    save_plot(p3, league, "3_accuracy_vs_close", h = 5.5),
    save_plot(p4, league, "4_ev_by_outcome"),
    save_plot(p5, league, "5_top_price_share", h = 5.5))
}
