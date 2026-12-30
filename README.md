# GavinStuffGrades

Honest pitch quality grades for every MLB pitch, from two XGBoost models I built:

| Grade | What the model sees | Honest counterpart to |
|---|---|---|
| **Stuff** | velocity, movement, spin, release, extension, arm angle, differences from the pitcher's fastball, pitch type, count, batter side. **No location.** | FanGraphs' Stuff+ |
| **Pitching** | all of that, plus approach angles and where the pitch crossed the plate | FanGraphs' Pitching+ |

The base is one table of pitch-by-pitch grades. You can condense it to any **grouping** (pitcher, pitcher × pitch type, team, or single pitches) over any **timeframe** (season, month, week, game, any date range, or rolling windows), and browse it as a sortable leaderboard page.

## What "honest" means here

A pitcher's release point, extension and movement are nearly unique to him. If a model has trained on his pitches, it can recognize him and hand back how he actually did, instead of judging the pitch. So:

Every pitch, in every season, is graded by models that **never saw that pitcher**. Pitchers are split into 20 fixed groups, one set of models is trained per group with that group left out, and each pitcher is graded only by his group's models. That holds for the seasons the models were trained on too, so the models can be retrained every week during the season without any pitcher's grade leaking.

2015–2019 have their own models (trained only on 2015–2019), because arm angle wasn't recorded before 2020 and spin axis wasn't recorded in 2015–2016.

<!-- Numbers below are from the version 1 models. Re-check them against the v2 lab runs and rewrite in my own words. -->

Graded this way, my Stuff grade predicts a pitcher's next-season ERA at **.319**, against **.383** for Stuff+. When I let my model cheat (train on the pitchers it grades), it reaches **.385** and matches Stuff+ on five different tests. Tuning, deeper trees and a rule that stops any leaf from being learned from one pitcher all landed within .005 of each other, so the honest model is at its ceiling. The full investigation, with every experiment and run log, is in the lab repo: [gdrod12/pitch-model-lab](https://github.com/gdrod12/pitch-model-lab).

## Install

```r
# install.packages("remotes")
remotes::install_github("gdrod12/GavinStuffGrades")
```

Needs xgboost 3.0 or newer.

## Set up (once)

```r
library(GavinStuffGrades)

# 1. Where your data lives (Statcast downloads, the pitch table). Nothing big is in the package.
gsg_set_home("~/R Projects/GavinStuffGrades-data")

# 2. The honest grades already made in the lab (its v2 and 2015-2019 era runs)
lab <- "~/R Projects/Pitch Quality Model/pitch_lab"
import_lab_history(lab, seasons = 2015:2026)

# 3. The production models: 20 pitcher groups x 2 grades x 5 components, per era.
#    Several hours each. The models stay on your computer.
seasons_at <- c(file.path(gsg_home(), "statcast"), file.path(lab, "data"))
extras <- "~/R Projects/Pitch Quality Model/data_download/statcast_extra"
train_production_models("modern", season_folder = seasons_at, extra_folder = extras)
train_production_models("early",  season_folder = seasons_at, extra_folder = extras)

# 4. Optional: your own FanGraphs export, for side-by-side columns (kept on your computer)
gsg_set_fangraphs("~/R Projects/Pitch Quality Model/pitch_lab/extra_data/fangraphs_data.csv")

# 5. During the season (macOS): grade new pitches every morning, retrain every Monday night
schedule_daily_update(hour = 8, minute = 17)
schedule_weekly_retrain(weekday = 1, hour = 1, minute = 23,
                        season_folder = seasons_at, extra_folder = extras)
```

Any season can be graded with the package's own models: `grade_season(2024, season_folder = seasons_at, extra_folder = extras, overwrite = TRUE)`.

## Use it

```r
grades()                                              # every pitcher-season
grades(by = "pitch_type", seasons = 2026)             # every pitch a pitcher threw
grades(by = "team", seasons = 2026)                   # pitching staffs
grades(period = "month", pitcher = "Skenes")          # one pitcher, month by month
grades(period = "game", pitcher = "Skenes")           # start by start
grades(period = "all", from = "2026-06-01", to = "2026-06-30")   # any window
grades(by = "pitch", pitcher = "Skenes", seasons = 2026)         # single pitches

rolling_grades(pitcher = "Skenes", window = 30)                  # last 30 days, each day
rolling_grades(pitcher = "Skenes", window = 500, unit = "pitches")
plot_rolling("Skenes")                                           # the same, charted on fixed axes

pitches(seasons = 2026)          # the raw pitch-by-pitch table

build_leaderboard()                                   # sortable page, every season
build_leaderboard(seasons = 2026, period = "month")   # by month
```

On the leaderboard page, click any pitcher, pitch or team row to see every pitch behind it (a team row shows every pitch its staff threw). Each pitch shows its own Stuff and Pitching grade (100 = the average pitch of that type that season), velocity, count and result, with a **Savant** button that opens the pitch's video on Baseball Savant.

### Reading a grade

- **`stuff_grade`, `pitching_grade`:** 100 = average, 10 points = one standard deviation. Every timeframe is scaled against the **full season**, so a one-game or last-30-days grade reads like a season grade, just noisier.
- **`*_runs`:** expected runs saved per 100 pitches compared with an average pitch.
- **`actual_runs`:** what really happened on those pitches.
- **Pitch-type rows** compare each pitch with pitches of the same type: 100 = an average slider, for sliders. Pitch types are grouped the way FanGraphs groups them (sweepers and slurves count as sliders).
- **`*_grade_mix`** (pitcher rows) grades each pitch against its own type, so a pitch mix by itself doesn't count.
- **`*_x_*`** columns are the models' expected swing, called strike, whiff, in-play and contact-quality rates. **`*_rate`** columns are what actually happened.

## How a grade is built

Each grade is a chain of five models (swing; called strike on a take; whiff on a swing; ball in play on contact; xwOBA on a ball in play). They're combined with run values for the pitch's count and base-out state (outs and runners) into each pitch's expected run value (xRV). Each pitch's differences from the pitcher's fastball use his main fastball so far that season (last season's for his first outing). Training settings: learning rate 0.05, depth 6, early stopping judged on held-out pitchers, and the pitcher rule (no pitcher counts for more than 7,000 pitches, and every leaf needs two pitchers' worth of them).

## Data

- **Statcast** comes from Baseball Savant, downloaded by `download_statcast()` / `update_grades()` into your data home. It isn't redistributed here.
- **FanGraphs and PitchingBot** numbers are FanGraphs' data. They're never in this repo. If you point `gsg_set_fangraphs()` at your own export, pages you build on your computer show those columns.

## Repo layout

```
R/home.R          where your data lives
R/statcast.R      downloading and cleaning Statcast
R/features.R      what each model sees
R/models.R        the five-model chain, run values, training the production models
R/pitches.R       the pitch table: importing the lab's history, grading new seasons
R/grades.R        condensing pitches into grades for any grouping and timeframe
R/leaderboard.R   the sortable HTML page
R/update.R        daily downloads and grading, weekly retraining
```

Copyright Gavin Rodriguez. All rights reserved: use only with permission (see LICENSE). Copies released earlier under the MIT License keep that license.
