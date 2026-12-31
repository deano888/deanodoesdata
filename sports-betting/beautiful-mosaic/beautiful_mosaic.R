# The Beautiful Mosaic
# All the code behind the article, in one script:
#   Part 1: pre-match expected goals for every match, from betting odds
#   Part 2: the two bubble plots
#
# 6 leagues, last 5 completed seasons. Data: https://football-data.co.uk

library(dplyr)
library(purrr)
library(readr)
library(tidyr)
library(ggplot2)

# ==== Part 1: expected goals ==================================================
#
# For each match we look for the two numbers (home and away expected goals)
# whose Poisson probabilities best match what the odds say about:
#   home win, draw, away win, and over 2.5 goals

# ---- Settings ----------------------------------------------------------------

fd_url  <- "https://football-data.co.uk/mmz4281"
seasons <- c("2122", "2223", "2324", "2425", "2526")

leagues <- tribble(
  ~league,                  ~country,  ~tier, ~code,
  "Germany Bundesliga",     "Germany", 1,     "D1",
  "England Premier League", "England", 1,     "E0",
  "Spain Primera",          "Spain",   1,     "SP1",
  "Germany 2. Bundesliga",  "Germany", 2,     "D2",
  "England Championship",   "England", 2,     "E1",
  "Spain Segunda",          "Spain",   2,     "SP2"
)

# ---- 1. Fetch results and market-average odds --------------------------------

fetch_season <- function(league, country, tier, code, season) {
  read_csv(
    paste0(fd_url, "/", season, "/", code, ".csv"),
    col_select     = c(Date, HomeTeam, AwayTeam, FTHG, FTAG,
                       AvgH, AvgD, AvgA, `Avg>2.5`, `Avg<2.5`),
    col_types      = cols(.default = col_character()),
    locale         = locale(encoding = "latin1"),
    show_col_types = FALSE
  ) |>
    transmute(
      league, country, tier, season,
      date       = as.Date(Date, format = "%d/%m/%Y"),
      home       = HomeTeam,
      away       = AwayTeam,
      home_goals = as.integer(FTHG),
      away_goals = as.integer(FTAG),
      odds_h     = as.numeric(AvgH),
      odds_d     = as.numeric(AvgD),
      odds_a     = as.numeric(AvgA),
      odds_over  = as.numeric(`Avg>2.5`),
      odds_under = as.numeric(`Avg<2.5`)
    )
}

matches <- crossing(leagues, season = seasons) |>
  pmap(fetch_season) |>
  list_rbind() |>
  drop_na(home_goals, away_goals, odds_h, odds_d, odds_a, odds_over, odds_under)

# ---- 2. Odds to probabilities ------------------------------------------------
# 1 / odds adds up to more than 100% because of the bookmakers' margin.
# Dividing by the total removes it.

matches <- matches |>
  mutate(
    total_1x2 = 1 / odds_h + 1 / odds_d + 1 / odds_a,
    p_home    = 1 / odds_h / total_1x2,
    p_draw    = 1 / odds_d / total_1x2,
    p_away    = 1 / odds_a / total_1x2,
    p_over    = (1 / odds_over) / (1 / odds_over + 1 / odds_under)
  )

# ---- 3. Probabilities to expected goals --------------------------------------

# Home, draw, away and over 2.5 probabilities for a pair of expected goals
model_probs <- function(home_xg, away_xg, max_goals = 15) {
  h    <- dpois(0:max_goals, home_xg)
  a    <- dpois(0:max_goals, away_xg)
  win  <- sum(h[-1] * cumsum(a)[-(max_goals + 1)])   # home scores more
  draw <- sum(h * a)
  c(win, draw, 1 - win - draw, 1 - ppois(2, home_xg + away_xg))
}

# Find the pair that gets closest to the market (smallest squared error).
# Working with logs keeps expected goals above zero.
solve_xg <- function(p_home, p_draw, p_away, p_over) {
  target <- c(p_home, p_draw, p_away, p_over)
  error  <- function(x) sum((model_probs(exp(x[1]), exp(x[2])) - target)^2)
  fit    <- optim(c(0.3, 0.1), error, method = "BFGS",
                  control = list(reltol = 1e-12))
  tibble(home_xg = exp(fit$par[1]), away_xg = exp(fit$par[2]),
         fit_error = sqrt(fit$value / 4))
}

message("Solving ", nrow(matches), " matches. This can take a minute or two...")

xg <- matches |>
  select(p_home, p_draw, p_away, p_over) |>
  pmap(solve_xg) |>
  list_rbind()

matches <- bind_cols(matches, xg) |>
  mutate(
    exp_supremacy = home_xg - away_xg,
    exp_goals     = home_xg + away_xg,
    supremacy     = home_goals - away_goals,
    goals         = home_goals + away_goals
  ) |>
  select(-total_1x2)

write_csv(matches, "match_expected_goals.csv")

# ---- 4. Check: do expected goals match real goals on average? ----------------

matches |>
  group_by(league) |>
  summarise(
    matches      = n(),
    home_xg      = mean(home_xg),
    home_goals   = mean(home_goals),
    away_xg      = mean(away_xg),
    away_goals   = mean(away_goals),
    pct_close    = 100 * mean(abs(exp_supremacy) < 0.5),
    pct_big_fav  = 100 * mean(abs(exp_supremacy) > 1.5)   # home or away
  ) |>
  mutate(across(where(is.double), \(x) round(x, 2))) |>
  as.data.frame() |>
  print()

# ==== Part 2: bubble plots ====================================================

# ---- Look --------------------------------------------------------------------

bg    <- "#140B2E"
band  <- "#21164A"
ink   <- "#FFFFFF"
muted <- "#B4A9D1"
grid  <- "#2C2150"

# Top divisions first, then second divisions, one column per country
league_levels <- c("Germany Bundesliga", "England Premier League", "Spain Primera",
                   "Germany 2. Bundesliga", "England Championship", "Spain Segunda")

country_colours <- c(Germany = "#FFCE00", England = "#FFFFFF", Spain = "#FF4438")

# Uses Bitter if it is installed on this computer, otherwise the default font
has_bitter <- requireNamespace("ragg", quietly = TRUE) &&
  requireNamespace("systemfonts", quietly = TRUE) &&
  "Bitter" %in% systemfonts::system_fonts()$family
font <- if (has_bitter) "Bitter" else ""

theme_bubbles <- theme_minimal(base_size = 13, base_family = font) +
  theme(
    plot.background  = element_rect(fill = bg, colour = NA),
    panel.background = element_rect(fill = bg, colour = NA),
    panel.grid.major = element_line(colour = grid, linewidth = 0.35),
    panel.grid.minor = element_blank(),
    panel.spacing    = unit(20, "pt"),
    text             = element_text(colour = ink),
    axis.text        = element_text(colour = muted),
    axis.title       = element_text(colour = muted),
    axis.title.x     = element_text(margin = margin(t = 10)),
    axis.title.y     = element_text(margin = margin(r = 10)),
    strip.text       = element_text(colour = ink, face = "bold", size = 14),
    plot.title       = element_text(hjust = 0.5, face = "bold", size = 24),
    plot.subtitle    = element_text(hjust = 0.5, colour = muted, size = 13,
                                    lineheight = 1.25, margin = margin(t = 4, b = 14)),
    plot.caption     = element_text(hjust = 0.5, colour = muted, size = 10,
                                    margin = margin(t = 14)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    legend.position  = "none",
    plot.margin      = margin(20, 24, 14, 24)
  )

# ---- Data --------------------------------------------------------------------

matches <- read_csv("match_expected_goals.csv", show_col_types = FALSE) |>
  mutate(league = factor(league, levels = league_levels))

# Bubble size = share of that league's matches, so leagues with more
# matches do not get bigger bubbles
to_bubbles <- function(data, x, y) {
  data |>
    transmute(league, country, x = {{ x }}, y = {{ y }}) |>
    count(league, country, x, y) |>
    group_by(league) |>
    mutate(share = n / sum(n)) |>
    ungroup() |>
    arrange(desc(share))
}

# Expected values are decimals, so similar matches are grouped into one bubble:
# supremacy to the nearest 0.5 goals, total to the nearest 0.25.
# Bigger steps = fewer, bigger bubbles. Try 0.2 and 0.1 for a finer picture
# (with max_size = 8 in plot_expected).
step_x <- 0.5
step_y <- 0.25

expected <- matches |>
  to_bubbles(round(exp_supremacy / step_x) * step_x,
             round(exp_goals / step_y) * step_y)

actual <- matches |> to_bubbles(supremacy, goals)

balance <- matches |>
  group_by(league, country) |>
  summarise(close = 100 * mean(abs(exp_supremacy) < 0.5), .groups = "drop") |>
  mutate(label = sprintf("%.0f%% close", close))

source_note <- function(leagues) {
  n <- sum(matches$league %in% leagues)
  paste0("Data: football-data.co.uk. ", format(n, big.mark = ","),
         " matches, 2021/22 to 2025/26.")
}

# ---- Plot 1: expected --------------------------------------------------------

plot_expected <- function(leagues = league_levels, max_size = 23) {
  ggplot(filter(expected, league %in% leagues), aes(x, y, colour = country)) +
    annotate("rect", xmin = -0.5, xmax = 0.5, ymin = -Inf, ymax = 4.88, fill = band) +
    annotate("segment", x = 0, xend = 0, y = -Inf, yend = 4.88,
             colour = muted, linewidth = 0.4, linetype = "dashed") +
    geom_point(aes(size = share * 3), alpha = 0.10) +          # soft glow
    geom_point(aes(size = share), alpha = 0.82) +
    geom_text(data = filter(balance, league %in% leagues),
              aes(x = 0, y = 5.05, label = label), colour = ink,
              size = 3.9, family = font) +
    facet_wrap(~ league, ncol = min(3, length(leagues))) +
    scale_colour_manual(values = country_colours) +
    scale_size_area(max_size = max_size, limits = c(0, 3.01 * max(expected$share))) +
    scale_x_continuous(breaks = -3:3, limits = c(-3.8, 3.8),
                       labels = \(x) ifelse(x > 0, paste0("+", x), x)) +
    scale_y_continuous(breaks = seq(1.5, 4.5, 0.5), limits = c(1.5, 5.15),
                       labels = \(y) sprintf("%.1f", y)) +
    labs(x = "\u2190 away team stronger     Expected supremacy (home minus away)     home team stronger \u2192",
         y = "Expected goals in the match", caption = source_note(leagues)) +
    theme_bubbles
}

p_expected <- plot_expected() +
  labs(title    = "The personality of a league",
       subtitle = paste0(
         "Every match before kick-off: who is stronger, and how many goals to expect.\n",
         "Each bubble groups similar matches. Bigger bubble = more matches. ",
         "Close: gap under 0.5 goals (shaded)."))

# ---- Plot 2: actual ----------------------------------------------------------
# Every bubble is one exact score: 2-1 has supremacy +1 and 3 goals

plot_actual <- function(leagues = league_levels, max_size = 15, label_from = 0.045) {
  data <- filter(actual, league %in% leagues)
  ggplot(data, aes(x, y, colour = country)) +
    geom_vline(xintercept = 0, colour = muted, linewidth = 0.4, linetype = "dashed") +
    geom_point(aes(size = share * 1.7), alpha = 0.12) +
    geom_point(aes(size = share), alpha = 0.90) +
    geom_text(data = filter(data, share >= label_from),
              aes(label = paste0((y + x) / 2, "-", (y - x) / 2)),
              colour = bg, fontface = "bold", size = 2.9, family = font) +
    facet_wrap(~ league, ncol = min(3, length(leagues))) +
    scale_colour_manual(values = country_colours) +
    scale_size_area(max_size = max_size, limits = c(0, 1.71 * max(actual$share))) +
    scale_x_continuous(breaks = seq(-8, 8, 2), limits = c(-9.5, 9.5),
                       labels = \(x) ifelse(x > 0, paste0("+", x), x)) +
    scale_y_continuous(breaks = seq(0, 10, 2), limits = c(-0.5, 11.3)) +
    labs(x = "\u2190 away win     Actual supremacy (home minus away goals)     home win \u2192",
         y = "Actual goals in the match", caption = source_note(leagues)) +
    theme_bubbles
}

p_actual <- plot_actual() +
  labs(title = "What actually happened") +
  theme(plot.title = element_text(margin = margin(b = 14)))

# ---- Save --------------------------------------------------------------------

ggsave("bubbles_expected.png", p_expected, width = 14, height = 10, dpi = 180, bg = bg)
ggsave("bubbles_actual.png",   p_actual,   width = 14, height = 10, dpi = 180, bg = bg)
