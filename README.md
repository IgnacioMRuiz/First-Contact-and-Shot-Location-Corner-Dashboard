# Leverkusen's corners, for and against

Prepares the data behind a dashboard on the corners of Bayer Leverkusen's 2023/24 Bundesliga season: who takes each one, where it
goes, who gets to it first and how the shot ends. September 2024.

**See the dashboard:** https://ignaciomolina.pages.dev/corners, or [on Tableau Public](https://public.tableau.com/views/CornerAnalysis-B042324/ShotLocation)

## What the script does

`Script.R` goes from raw events to the four tables the dashboard reads:

| Table | One row for each | What it holds |
|---|---|---|
| `contacts_processed.csv` | corner | Taker, side, foot, short or long, zone aimed at, who touches it first and with what, players of each team in the box, and how the move ends |
| `possessions_w_shot.csv` | corner that ends in a shot | The last shot: who, from where, with what, where it went and its expected goals |
| `data_360.csv` | player seen at the moment of the corner | Position and side, from StatsBomb 360 |
| `matches_processed.csv` | match | Result and how strong the opponent was, in three tiers by points per match |

A Leverkusen taker counts as regular when they are among the two who took the most corners from that side.

## Running it

1. Get the matches, events and 360 data of Leverkusen's 2023/24 season from
   [StatsBomb's open data](https://github.com/statsbomb/open-data) and save them as flat CSV files: `matches.csv`, `events.csv`
   and `data_360.csv`, with nested fields joined by a dot (`pass.end_location.x`).
2. Make `Opponent_caliber.csv` by hand, with `Team.Name`, `Games`, `Points` and `Points.Per.Match`.
3. Change the `.../Data/` paths in the script to your folder.

Packages: `dplyr`, `tidyr`, `purrr`, `jsonlite`, `stringr`.

## Data

StatsBomb open data.

<img src="images/statsbomb.png" alt="StatsBomb" width="220">
