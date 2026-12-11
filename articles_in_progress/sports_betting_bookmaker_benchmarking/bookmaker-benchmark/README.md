# Bookmaker margin benchmark (football-data.co.uk)

How competitive have bookmakers been over the last 10 completed seasons, in the
match result (1X2) and Over/Under 2.5 goals markets?

## Run

```r
setwd("path/to/bookmaker-benchmark")
source("run_all.R")
```

Packages: `dplyr`, `tidyr`, `readr`, `purrr`, `ggplot2`, `scales`.

The first run downloads the CSVs into `data/raw/<league>/<season>.csv`. After that
they're cached, because completed seasons don't change.

## Add leagues

Edit `LEAGUES` in `R/config.R`, e.g. `LEAGUES <- c("E0", "E1", "SP1", "D1")`.
Every output table has a `league` column, and charts are produced per league.

## How bookmakers are chosen (the "panel")

For each league and market, separately:

1. A bookmaker is **present** in a season if it priced at least 97% of matches
   (`COVERAGE_MIN`).
2. The script takes the **longest recent window** (10 seasons down to 5) in which
   at least `MIN_BOOKS` (3) bookmakers are present every season. If no window
   reaches 3, it takes the window with the most complete bookmakers.
3. Metrics are calculated only on **matches priced by every panel bookmaker**, so
   the comparison is like-for-like.

`data/processed/panel.csv` records the window and bookmakers chosen.
`coverage.csv` shows the full bookmaker x season coverage grid.

Note: football-data only has per-bookmaker Over/Under odds (Bet365, Pinnacle)
from 2019/20 onwards. Before that there are only Betbrain market max/average
figures, so the O/U panel is shorter. The market average series still covers all
10 seasons.

## Outputs (`data/processed/`)

| File | What it holds |
|---|---|
| `odds_tidy_<league>.csv` | One row per match x market x pre/close x bookmaker |
| `panel.csv` | Chosen window, bookmakers, number of common matches |
| `coverage.csv` | Share of matches each bookmaker priced, per season |
| `margin_by_season.csv` | Mean and median margin per bookmaker per season (panel + Pinnacle close + market avg/max) |
| `best_price.csv` | Margin when taking the best panel price per outcome; share of matches with an arbitrage |
| `top_price_share.csv` | How often each bookmaker offers the best price (ties split) |
| `accuracy_by_season.csv`, `accuracy_overall.csv` | Log loss and Brier score of margin-free probabilities |
| `ev_vs_close.csv` | Mean EV of pre-match prices by outcome, using Pinnacle's margin-free close as the true probability |

Charts go to `output/figures/`.

## Definitions

- **Margin** = sum(1/odds) - 1.
- **Fair probabilities**: proportional removal of the margin (simple and transparent;
  Shin or power methods could be added later).
- **Accuracy**: lower log loss = sharper prices. This is compared with Pinnacle's
  closing line, the usual benchmark for an efficient price.
- **EV vs close**: `p_fair_close x odds - 1`. Negative everywhere is normal; the
  differences between outcomes show where each bookmaker loads its margin (e.g. on the draw).

## Caveats

- Pre-match odds are snapshots (Friday afternoon for weekend games, Tuesday for
  midweek), not true opening prices.
- Which bookmakers football-data records has changed over the years, which is why
  a fixed panel is used.
- The market max/average source changed in 2019/20 (Betbrain to football-data's own).
