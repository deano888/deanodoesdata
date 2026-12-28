# Benchmarking Sports: Football
# All the code behind the article, in one script:
#   1. the table: 8 leagues, last 5 completed seasons
#   2. the graph: 3 leagues since 1950
#
# Sources
#   football-data.co.uk
#   engsoccerdata by James Curley: https://github.com/jalapic/engsoccerdata

library(dplyr)
library(purrr)
library(readr)
library(tidyr)
library(knitr)
library(ggplot2)

fd_url      <- "https://football-data.co.uk/mmz4281"
package_url <- "https://github.com/jalapic/engsoccerdata/raw/master/data"

# Seasons are named by the year they start: 2025 = 2025/26
last_season <- 2025

# Total goals in every match of one league season, from football-data.co.uk
fetch_season <- function(league, code, season) {
  folder <- sprintf("%02d%02d", season %% 100, (season + 1) %% 100)
  read_csv(
    paste0(fd_url, "/", folder, "/", code, ".csv"),
    col_select     = c(FTHG, FTAG),
    col_types      = cols(.default = col_character()),
    locale         = locale(encoding = "latin1"),
    show_col_types = FALSE
  ) |>
    transmute(league = league, season = season,
              goals = as.integer(FTHG) + as.integer(FTAG)) |>
    filter(!is.na(goals))
}

# ==== 1. The table ============================================================

table_leagues <- tribble(
  ~league,                  ~code,
  "Germany Bundesliga",     "D1",
  "Netherlands Eredivisie", "N1",
  "England Premier League", "E0",
  "France Ligue 1",         "F1",
  "Italy Serie A",          "I1",
  "Spain Primera",          "SP1",
  "England Championship",   "E1",
  "Spain Segunda",          "SP2"
)

goals_table <- table_leagues |>
  crossing(season = (last_season - 4):last_season) |>
  pmap(fetch_season) |>
  list_rbind() |>
  group_by(league) |>
  summarise(
    matches   = n(),
    avg_goals = mean(goals),
    pct_0     = 100 * mean(goals == 0),
    pct_1_3   = 100 * mean(between(goals, 1, 3)),
    pct_4plus = 100 * mean(goals >= 4)
  ) |>
  arrange(desc(avg_goals))

goals_table |>
  select(-matches) |>
  kable(
    digits    = c(0, 2, 1, 1, 1),
    align     = "lcccc",
    col.names = c("League", "Average goals", "% 0 goals",
                  "% 1-3 goals", "% 4+ goals")
  ) |>
  print()

write_csv(goals_table, "football_goals_benchmark.csv")

# ==== 2. The graph ============================================================

# ---- Data --------------------------------------------------------------------

first_season <- 1950

# start = first season the league can appear (the Bundesliga began in 1963/64)
graph_leagues <- tribble(
  ~league,                  ~dataset,  ~code, ~start,
  "Germany Bundesliga",     "germany", "D1",  1963,
  "England Premier League", "england", "E0",  first_season,
  "Spain Primera",          "spain",   "SP1", first_season
)

# engsoccerdata files are read straight from GitHub: no package to install.
# tier 1 = top division (England: First Division until 1991/92)
load_history <- function(league, dataset, ...) {
  env <- new.env()
  tmp <- tempfile(fileext = ".rda")
  download.file(paste0(package_url, "/", dataset, ".rda"), tmp,
                mode = "wb", quiet = TRUE)
  load(tmp, envir = env)

  env[[dataset]] |>
    as_tibble() |>
    filter(tier == 1, between(Season, first_season, last_season)) |>
    transmute(league = league, season = as.integer(Season),
              goals = hgoal + vgoal)
}

history <- pmap(graph_leagues, load_history) |> list_rbind()

# Any season missing from engsoccerdata comes from football-data.co.uk
recent <- graph_leagues |>
  mutate(season = map(start, \(s) as.integer(seq(s, last_season)))) |>
  unnest(season) |>
  anti_join(history, by = c("league", "season")) |>
  select(league, code, season) |>
  pmap(fetch_season) |>
  list_rbind()

# ---- Look --------------------------------------------------------------------

bg    <- "#140B2E"   # dark violet
ink   <- "#FFFFFF"
muted <- "#B4A9D1"
grid  <- "#2C2150"

league_levels  <- c("Germany Bundesliga", "England Premier League", "Spain Primera")
league_colours <- c(
  "Germany Bundesliga"     = "#FFCE00",  # gold from the flag
  "England Premier League" = "#FFFFFF",  # white of the England shirt
  "Spain Primera"          = "#FF4438"   # red from the flag
)

# Uses Bitter if it is installed on this computer, otherwise the default font
has_bitter <- requireNamespace("ragg", quietly = TRUE) &&
  requireNamespace("systemfonts", quietly = TRUE) &&
  "Bitter" %in% systemfonts::system_fonts()$family
font <- if (has_bitter) "Bitter" else ""

goals <- bind_rows(history, recent) |>
  group_by(league, season) |>
  summarise(matches = n(), avg_goals = mean(goals), .groups = "drop") |>
  mutate(league = factor(league, levels = league_levels)) |>
  arrange(league, season)

write_csv(goals, "goals_since_1950.csv")

fmt <- function(x) sprintf("%.2f", x)

# ---- Plot --------------------------------------------------------------------

# A soft glow: the same line drawn wide and faint, then narrower and brighter
glow_line <- function(data) {
  list(
    geom_line(data = data, aes(y = avg_goals), linewidth = 4.6, alpha = 0.08, lineend = "round", linejoin = "round"),
    geom_line(data = data, aes(y = avg_goals), linewidth = 2.6, alpha = 0.16, lineend = "round", linejoin = "round"),
    geom_line(data = data, aes(y = avg_goals), linewidth = 1.1, lineend = "round", linejoin = "round")
  )
}

theme_dark_goals <- theme_minimal(base_size = 13, base_family = font) +
  theme(
    plot.background    = element_rect(fill = bg, colour = NA),
    panel.background   = element_rect(fill = bg, colour = NA),
    panel.grid.major.y = element_line(colour = grid, linewidth = 0.4),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    text               = element_text(colour = ink),
    axis.text          = element_text(colour = muted),
    axis.title         = element_text(colour = muted),
    plot.title         = element_text(hjust = 0.5, face = "bold", size = 23),
    plot.subtitle      = element_text(hjust = 0.5, colour = muted, size = 12.5,
                                      lineheight = 1.2, margin = margin(t = 4, b = 14)),
    plot.caption       = element_text(hjust = 0.5, colour = muted, size = 9.5,
                                      lineheight = 1.2, margin = margin(t = 14)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    legend.position    = "none",
    plot.margin        = margin(20, 24, 14, 24)
  )

source_note <- paste0(
  "Data: engsoccerdata (James Curley) and football-data.co.uk. ",
  "England is the First Division before 1992/93."
)

first_points <- goals |> group_by(league) |> slice_min(season) |> ungroup()
last_points  <- goals |> group_by(league) |> slice_max(season) |> ungroup()

# Name and value at each end of the lines. "nudge" keeps labels apart.
left_labels <- first_points |>
  filter(season == 1950) |>
  mutate(label = paste0(sub(" ", "\n", league), "\n", fmt(avg_goals)))

right_labels <- last_points |>
  mutate(
    label = paste0(sub(" ", "\n", league), "\n", fmt(avg_goals)),
    nudge = case_match(as.character(league),
                       "England Premier League" ~  0.09,
                       "Spain Primera"          ~ -0.21,
                       .default = 0)
  )

bundesliga_start <- filter(first_points, league == "Germany Bundesliga")

p_all <- ggplot(goals, aes(season, colour = league)) +
  glow_line(goals) +
  geom_point(data = bind_rows(first_points, last_points),
             aes(y = avg_goals), size = 2.8) +
  geom_text(data = left_labels, aes(y = avg_goals, label = label),
            x = 1948.6, hjust = 1, size = 3.7, lineheight = 0.95,
            fontface = "bold", family = font) +
  geom_text(data = right_labels, aes(y = avg_goals + nudge, label = label),
            x = 2026.4, hjust = 0, size = 3.7, lineheight = 0.95,
            fontface = "bold", family = font) +
  geom_text(data = bundesliga_start,
            aes(y = avg_goals + 0.32,
                label = paste0("Bundesliga begins\n1963/64: ", fmt(avg_goals))),
            size = 3.5, lineheight = 0.95, fontface = "bold", family = font) +
  scale_colour_manual(values = league_colours) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), limits = c(1950, 2025),
                     expand = expansion(add = 13), oob = scales::oob_keep) +
  scale_y_continuous(breaks = seq(2, 4.5, 0.5), limits = c(2, 4.5),
                     labels = \(x) sprintf("%.1f", x)) +
  labs(
    title    = "Goals per game since 1950",
    subtitle = "Top-division average for each season, 1950/51 to 2025/26",
    x = "Season starting", y = "Average goals per game",
    caption  = source_note
  ) +
  theme_dark_goals

# Open the PNG to see the result: the RStudio plot pane may not show the font
ggsave("goals_since_1950_dark_seasons.png", p_all,
       width = 11, height = 6.8, dpi = 200, bg = bg)
