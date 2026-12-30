# ============================================================================
# THE PITCH TABLE: every pitch with both models' grades
# ============================================================================
# The base of everything: one row per pitch, saved one season per file in
# <home>/pitches/pitches_<year>.rds. grades() condenses it to any grouping
# and timeframe.
#
# Where each season's grades come from (the grade_source column). Either
# way, no pitch is graded by a model that saw the pitcher who threw it:
#   "out_of_fold"            the lab's 20-fold runs (import_lab_history())
#   "modern_2027-05-03" etc. the package's own 20 pitcher-group models
#                            (train_production_models(), grade_season())

base_columns <- c("pitch_id", "game_pk", "game_date", "game_year", "pitcher", "player_name",
                  "team", "batter", "at_bat_number", "pitch_number", "pitch_type", "p_throws",
                  "stand", "balls", "strikes", "description", "swing", "whiff",
                  "called_strike", "in_play", "contact", "xwoba", "delta_run_exp",
                  "release_speed")

grade_columns <- function(model) paste0(model, "_", c(names(components), "xrv"))

pitch_file <- function(year) home_path("pitches", paste0("pitches_", year, ".rds"))

pitch_cache <- new.env()

#' Seasons in the pitch table
#'
#' @return A tibble: season, pitches, where the grades came from, last date.
#' @export
pitch_seasons <- function() {
  files <- list.files(file.path(gsg_home(), "pitches"), pattern = "^pitches_[0-9]{4}\\.rds$",
                      full.names = TRUE)
  if (length(files) == 0) return(tibble::tibble(season = integer(), pitches = integer(),
                                                grade_source = character(), through = as.Date(character())))
  purrr::map(files, function(f) {
    p <- read_season(as.integer(stringr::str_extract(basename(f), "[0-9]{4}")))
    tibble::tibble(season = p$game_year[1], pitches = nrow(p),
                   grade_source = paste(unique(p$grade_source), collapse = ", "),
                   through = max(p$game_date))
  }) |> dplyr::bind_rows()
}

read_season <- function(year) {
  key <- as.character(year)
  file <- pitch_file(year)
  if (!file.exists(file)) stop("No pitch table for ", year, ". See pitch_seasons().", call. = FALSE)
  stamp <- file.mtime(file)
  cached <- pitch_cache[[key]]
  if (is.null(cached) || !identical(attr(cached, "stamp"), stamp)) {
    cached <- readRDS(file)
    attr(cached, "stamp") <- stamp
    pitch_cache[[key]] <- cached
  }
  cached
}

write_season <- function(pitches, year) {
  saveRDS(pitches, pitch_file(year))
  rm(list = intersect(as.character(year), ls(pitch_cache)), envir = pitch_cache)
  invisible(pitches)
}

#' Every pitch with its grades
#'
#' The pitch-by-pitch table. `stuff_xrv` and `pitching_xrv` are each pitch's
#' expected run value under each model (batter's side: lower is better for the
#' pitcher); the other `stuff_*` / `pitching_*` columns are the five
#' predicted probabilities (and expected xwOBA on contact).
#'
#' @param seasons Seasons to read (default: all).
#' @param from,to Dates to keep (inclusive), as "YYYY-MM-DD" or Date.
#' @param pitcher Optional MLBAM IDs or (part of) names to keep.
#' @return A tibble, one row per pitch.
#' @export
pitches <- function(seasons = NULL, from = NULL, to = NULL, pitcher = NULL) {
  if (is.null(seasons)) seasons <- pitch_seasons()$season
  if (!is.null(from)) seasons <- seasons[seasons >= as.integer(format(as.Date(from), "%Y"))]
  if (!is.null(to))   seasons <- seasons[seasons <= as.integer(format(as.Date(to), "%Y"))]
  out <- dplyr::bind_rows(purrr::map(seasons, read_season))
  if (!is.null(from)) out <- dplyr::filter(out, .data$game_date >= as.Date(from))
  if (!is.null(to))   out <- dplyr::filter(out, .data$game_date <= as.Date(to))
  if (!is.null(pitcher)) {
    if (is.numeric(pitcher)) {
      out <- dplyr::filter(out, .data$pitcher %in% !!pitcher)
    } else {
      pattern <- paste(pitcher, collapse = "|")
      out <- dplyr::filter(out, stringr::str_detect(stringr::str_to_lower(display_name(.data$player_name)),
                                                    stringr::str_to_lower(pattern)))
    }
  }
  attr(out, "stamp") <- NULL
  out
}

# Statcast names are "Last, First"
display_name <- function(x) {
  dplyr::if_else(stringr::str_detect(x, ", "), stringr::str_replace(x, "^(.*), (.*)$", "\\2 \\1"), x)
}


# ---- Which team each pitcher was pitching for ----------------------------------
# New downloads have inning_topbot (top of the inning = home team pitching).
# Older day files don't, so it's worked out from the batters: a pitcher's
# teammates face the same opposing batters. The pitcher who threw the game's
# first pitch (top of the 1st) is on the home team; anyone who faced a batter
# he faced is too, and so on. Away pitchers get their team from their nearest
# home game.
add_team <- function(df) {
  if (!"inning_topbot" %in% names(df)) df$inning_topbot <- NA_character_
  if (!"away_team" %in% names(df)) df$away_team <- NA_character_

  known <- !is.na(df$inning_topbot)
  side <- dplyr::if_else(df$inning_topbot == "Top", "home", "away")

  if (any(!known)) {
    unknown <- df[!known, c("game_pk", "pitcher", "batter", "at_bat_number")]
    faced <- dplyr::distinct(unknown, .data$game_pk, .data$pitcher, .data$batter)
    first <- unknown |>
      dplyr::slice_min(.data$at_bat_number, n = 1, by = "game_pk", with_ties = FALSE) |>
      dplyr::select("game_pk", "pitcher")
    home_pitchers <- first
    for (round in 1:3) {
      away_batters  <- dplyr::semi_join(faced, home_pitchers, by = c("game_pk", "pitcher")) |>
        dplyr::distinct(.data$game_pk, .data$batter)
      home_pitchers <- dplyr::semi_join(faced, away_batters, by = c("game_pk", "batter")) |>
        dplyr::distinct(.data$game_pk, .data$pitcher)
    }
    is_home <- paste(df$game_pk, df$pitcher) %in% paste(home_pitchers$game_pk, home_pitchers$pitcher)
    side[!known] <- dplyr::if_else(is_home[!known], "home", "away")
  }

  df$team <- dplyr::case_when(side == "home" ~ df$home_team,
                              side == "away" ~ df$away_team)

  # Away games with no away_team recorded: the team of his nearest home game
  missing <- is.na(df$team)
  if (any(missing)) {
    home_games <- df |>
      dplyr::filter(side == "home") |>
      dplyr::distinct(.data$pitcher, .data$game_date, .data$team)
    need <- dplyr::distinct(df[missing, ], .data$pitcher, .data$game_date)
    nearest <- dplyr::left_join(need, home_games, by = "pitcher", suffix = c("", "_home"),
                                relationship = "many-to-many") |>
      dplyr::mutate(gap = abs(as.numeric(.data$game_date - .data$game_date_home))) |>
      dplyr::slice_min(.data$gap, n = 1, by = c("pitcher", "game_date"), with_ties = FALSE) |>
      dplyr::select("pitcher", "game_date", nearest_team = "team")
    df <- df |>
      dplyr::left_join(nearest, by = c("pitcher", "game_date")) |>
      dplyr::mutate(team = dplyr::coalesce(.data$team, .data$nearest_team)) |>
      dplyr::select(-"nearest_team")
  }
  df
}


# ---- Filling the table ---------------------------------------------------------

#' Bring in the lab's honest grades
#'
#' Reads the out-of-fold predictions from the lab's 20-fold runs (every pitch
#' graded by models that never saw that pitcher) and writes them into the
#' pitch table, one season per file. 2020 on comes from the v2 runs
#' (`all_seasons_20_folds_v2`, `all_seasons_20_folds_blind_v2`), 2015-2019 from
#' the era runs (`era_2015_2019_20_folds_v2`, `era_2015_2019_20_folds_blind_v2`),
#' newest full-mode run of each. Needs the lab's season files to add batters,
#' teams and velocity.
#'
#' @param lab_folder The lab folder (the one with `runs/` and `data/`).
#' @param seasons Seasons to bring in.
#' @param runs Optional: run IDs to use instead, as
#'   `list(modern = c(stuff = "...", pitching = "..."), early = c(...))`.
#' @return The seasons written, invisibly.
#' @export
import_lab_history <- function(lab_folder, seasons = 2020:2026, runs = NULL) {
  experiment_names <- list(
    modern = c(stuff = "all_seasons_20_folds_blind_v2", pitching = "all_seasons_20_folds_v2"),
    early  = c(stuff = "era_2015_2019_20_folds_blind_v2", pitching = "era_2015_2019_20_folds_v2"))
  newest_run <- function(experiment) {
    ids <- list.files(file.path(lab_folder, "runs"), pattern = paste0("^", experiment, "__full__"))
    ids <- ids[file.exists(file.path(lab_folder, "runs", ids, "info.rds"))]
    if (length(ids) == 0) stop("No finished full-mode run of ", experiment, " in ", lab_folder,
                               ". Run it in the lab first.", call. = FALSE)
    times <- file.mtime(file.path(lab_folder, "runs", ids, "info.rds"))
    ids[which.max(times)]
  }
  read_run <- function(run, model, years) {
    message("Reading ", run, " ...")
    p <- readRDS(file.path(lab_folder, "runs", run, "predictions.rds"))
    p <- p[p$game_year %in% years, c("pitch_id", "pitcher", paste0("pred_", names(components)), "xrv")]
    names(p) <- c("pitch_id", paste0(model, "_check_pitcher"), grade_columns(model))
    p
  }

  for (era in unique(era_of(seasons))) {
    years <- seasons[era_of(seasons) == era]
    ids <- if (!is.null(runs[[era]])) runs[[era]] else vapply(experiment_names[[era]], newest_run, "")
    stuff    <- read_run(ids[["stuff"]], "stuff", years)
    pitching <- read_run(ids[["pitching"]], "pitching", years)
    for (year in years) {
      message(year, " ...")
      raw <- readRDS(file.path(lab_folder, "data", paste0("statcast_", year, ".rds")))
      season <- prepare_pitches(raw) |>
        dplyr::inner_join(stuff, by = "pitch_id") |>
        dplyr::inner_join(pitching, by = "pitch_id")
      mismatched <- sum(season$pitcher != season$stuff_check_pitcher |
                        season$pitcher != season$pitching_check_pitcher)
      if (mismatched > 0) {
        stop(year, ": ", mismatched, " pitches don't line up with the runs' predictions. ",
             "Was the season file rebuilt after the runs?", call. = FALSE)
      }
      season <- add_team(season) |>
        dplyr::mutate(pitch_type = as.character(.data$pitch_type), grade_source = "out_of_fold") |>
        dplyr::select(dplyr::all_of(c(base_columns, grade_columns("stuff"), grade_columns("pitching"),
                                      "grade_source")))
      write_season(season, year)
      message("  ", format(nrow(season), big.mark = ","), " pitches")
    }
  }
  invisible(seasons)
}

#' Grade a season with the production models
#'
#' Grades every pitch of a season with the newest production models of its
#' era, each pitcher by his own group's models (so no pitch is graded by a
#' model that saw its pitcher), and writes it to the pitch table. Works for any
#' season, including the ones the models were trained on.
#'
#' The season comes from its downloaded days if there are any, otherwise from
#' a season file in `season_folder` (e.g. the lab's `data/`).
#'
#' @param year Season to grade.
#' @param version Model set (default: the newest of the season's era).
#' @inheritParams download_statcast
#' @inheritParams train_production_models
#' @param overwrite Replace grades brought in from the lab ([import_lab_history()]).
#' @return The graded season, invisibly.
#' @export
grade_season <- function(year, version = NULL, days_folder = home_path("statcast_days"),
                         season_folder = home_path("statcast"), extra_folder = NULL,
                         overwrite = FALSE) {
  models <- load_models(version, era_of(year))
  if (!overwrite && file.exists(pitch_file(year)) && any(read_season(year)$grade_source == "out_of_fold")) {
    stop(year, " has the lab's out-of-fold grades. Use overwrite = TRUE to replace them.", call. = FALSE)
  }
  has_days <- length(list.files(file.path(days_folder, year), pattern = "\\.rds$")) > 0
  raw <- if (has_days) {
    build_season(year, days_folder, season_folder)
  } else {
    f <- find_season_file(year, season_folder)
    if (is.na(f)) stop("No downloaded days or season file for ", year, ".", call. = FALSE)
    s <- readRDS(f)
    if (!"base_out" %in% names(s)) s$base_out <- NA_character_
    last_file <- find_season_file(year - 1, season_folder)
    add_fastball_diffs(s, if (!is.na(last_file)) readRDS(last_file) else NULL)
  }
  if (is.null(raw)) return(invisible(NULL))
  if (!is.null(extra_folder) && any(is.na(raw$base_out))) raw <- add_base_out(raw, extra_folder)
  season <- grade_with(prepare_pitches(raw), models)
  season <- add_team(season) |>
    dplyr::mutate(pitch_type = as.character(.data$pitch_type), grade_source = models$version) |>
    dplyr::select(dplyr::all_of(c(base_columns, grade_columns("stuff"), grade_columns("pitching"),
                                  "grade_source")))
  write_season(season, year)
  message(year, ": graded ", format(nrow(season), big.mark = ","), " pitches with ", models$version)
  invisible(season)
}
