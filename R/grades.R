# ============================================================================
# GRADES: condense the pitch table to any grouping and timeframe
# ============================================================================
# Every grade starts from the same pitch-by-pitch numbers:
#   runs saved per 100 pitches = -100 x average of (xRV - the season's average xRV)
# and is put on the 100 scale against the FULL season:
#   grade = 100 + 10 x (runs - average) / SD, where the average and SD are of
#   full-season grades of the same kind (pitchers with 200+ pitches; a pitch
#   type's pitchers with 50+ of it; teams).
# So a one-game or last-7-days grade means the same thing as a season grade,
# just with more noise. Pitch-type rows are measured against pitches of the
# same type (100 = an average slider, for sliders).

season_reference_cache <- new.env()

# The season's averages and the spread of its full-season grades
season_reference <- function(year) {
  p <- read_season(year)
  key <- paste(year, attr(p, "stamp"))
  if (!is.null(season_reference_cache[[key]])) return(season_reference_cache[[key]])

  p$fg_type <- fangraphs_pitch_type(p$pitch_type)
  models <- c("stuff", "pitching")
  league <- c(list(actual = mean(p$delta_run_exp, na.rm = TRUE)),
              purrr::set_names(purrr::map(models, function(m) mean(p[[paste0(m, "_xrv")]])), models))
  by_type <- p |>
    dplyr::filter(!is.na(.data$fg_type)) |>
    dplyr::summarise(actual = mean(.data$delta_run_exp, na.rm = TRUE),
                     stuff = mean(.data$stuff_xrv), pitching = mean(.data$pitching_xrv),
                     .by = "fg_type")

  spread <- function(groups, center, min_pitches) {
    out <- list()
    for (m in models) {
      x <- p[[paste0(m, "_xrv")]] - center[[m]]
      g <- dplyr::tibble(!!!p[groups], x = x) |>
        dplyr::summarise(n = dplyr::n(), runs = -100 * mean(.data$x, na.rm = TRUE), .by = dplyr::all_of(groups)) |>
        dplyr::filter(.data$n >= min_pitches)
      by <- setdiff(groups, c("pitcher", "team"))
      out[[m]] <- g |>
        dplyr::summarise(mu = mean(.data$runs), sd = stats::sd(.data$runs), .by = dplyr::all_of(by))
    }
    out
  }
  type_center <- by_type[match(p$fg_type, by_type$fg_type), ]
  ref <- list(
    league  = league,
    by_type = by_type,
    pitcher = spread("pitcher", league, 200),
    pitcher_mix = spread("pitcher", list(stuff = type_center$stuff, pitching = type_center$pitching), 200),
    pitch_type = {
      keep <- !is.na(p$fg_type)
      pp <- p[keep, ]
      tc <- type_center[keep, ]
      out <- list()
      for (m in models) {
        out[[m]] <- dplyr::tibble(pitcher = pp$pitcher, fg_type = pp$fg_type,
                                  x = pp[[paste0(m, "_xrv")]] - tc[[m]]) |>
          dplyr::summarise(n = dplyr::n(), runs = -100 * mean(.data$x), .by = c("pitcher", "fg_type")) |>
          dplyr::filter(.data$n >= 50) |>
          dplyr::summarise(mu = mean(.data$runs), sd = stats::sd(.data$runs), .by = "fg_type")
      }
      out
    },
    team = spread("team", league, 0)
  )
  season_reference_cache[[key]] <- ref
  ref
}

period_key <- function(p, period) {
  switch(period,
    season = as.character(p$game_year),
    month  = format(p$game_date, "%Y-%m"),
    week   = as.character(p$game_date - as.integer(format(p$game_date, "%u")) + 1L),
    game   = paste(p$game_date, p$game_pk),
    all    = "all",
    stop("period must be season, month, week, game or all", call. = FALSE))
}

# Add the centred, per-pitch numbers every grade is built from
center_pitches <- function(p, by) {
  p$fg_type <- fangraphs_pitch_type(p$pitch_type)
  if (by == "pitch_type") p <- p[!is.na(p$fg_type), ]
  years <- sort(unique(p$game_year))
  for (m in c("stuff", "pitching", "actual")) {
    p[[paste0(".d_", m)]]   <- NA_real_
    p[[paste0(".mix_", m)]] <- NA_real_
  }
  for (y in years) {
    ref <- season_reference(y)
    rows <- which(p$game_year == y)
    tc <- ref$by_type[match(p$fg_type[rows], ref$by_type$fg_type), ]
    for (m in c("stuff", "pitching")) {
      x <- p[[paste0(m, "_xrv")]][rows]
      p[[paste0(".d_", m)]][rows]   <- x - ref$league[[m]]
      p[[paste0(".mix_", m)]][rows] <- x - tc[[m]]
    }
    a <- p$delta_run_exp[rows]
    p$.d_actual[rows]   <- a - ref$league$actual
    p$.mix_actual[rows] <- a - tc$actual
  }
  if (by == "pitch_type") {
    # pitch-type rows compare with the same pitch type
    for (m in c("stuff", "pitching", "actual")) p[[paste0(".d_", m)]] <- p[[paste0(".mix_", m)]]
  }
  p$.is_take <- p$swing == 0 & p$description %in% c("called_strike", "ball", "blocked_ball")
  p
}

# Put runs saved on the 100 scale against the season(s) it came from
to_scale <- function(runs, years, types, kind, model) {
  out <- rep(NA_real_, length(runs))
  for (y in unique(years)) {
    ref <- season_reference(y)
    rows <- which(years == y)
    if (kind == "pitch_type") {
      r <- ref$pitch_type[[model]]
      i <- match(types[rows], r$fg_type)
      mu <- r$mu[i]; sd <- r$sd[i]
    } else {
      r <- ref[[kind]][[model]]
      mu <- r$mu; sd <- r$sd
    }
    out[rows] <- 100 + 10 * (runs[rows] - mu) / sd
  }
  round(out)
}

summarise_grades <- function(p, groups) {
  model_stats <- function(m) {
    rlang::list2(
      "{m}_runs"            := rlang::expr(-100 * mean(.data[[!!paste0(".d_", m)]])),
      "{m}_runs_mix"        := rlang::expr(-100 * mean(.data[[!!paste0(".mix_", m)]], na.rm = TRUE)),
      "{m}_x_swing"         := rlang::expr(mean(.data[[!!paste0(m, "_swing")]])),
      "{m}_x_called_strike" := rlang::expr(mean(.data[[!!paste0(m, "_called_strike")]][.data$.is_take])),
      "{m}_x_whiff"         := rlang::expr(mean(.data[[!!paste0(m, "_whiff")]][.data$swing == 1])),
      "{m}_x_in_play"       := rlang::expr(mean(.data[[!!paste0(m, "_in_play")]][.data$contact == 1])),
      "{m}_x_xwoba"         := rlang::expr(mean(.data[[!!paste0(m, "_xwoba")]][.data$in_play == 1]))
    )
  }
  exprs <- c(
    rlang::exprs(
      pitches = dplyr::n(),
      season_for_scale = max(.data$game_year),
      first_date = min(.data$game_date),
      last_date  = max(.data$game_date),
      actual_runs = -100 * mean(.data$.d_actual, na.rm = TRUE),
      swing_rate  = mean(.data$swing),
      called_strike_rate = mean(.data$called_strike[.data$.is_take]),
      whiff_rate  = mean(.data$whiff[.data$swing == 1]),
      in_play_rate = mean(.data$in_play[.data$contact == 1]),
      xwoba_on_contact = mean(.data$xwoba[.data$in_play == 1], na.rm = TRUE)
    ),
    model_stats("stuff"), model_stats("pitching")
  )
  dplyr::summarise(p, !!!exprs, .by = dplyr::all_of(groups))
}

#' Condense the pitch table into grades
#'
#' Any grouping, any timeframe. Grades are on the 100 scale against the full
#' season (see the top of this file), so short windows are comparable to
#' season grades, just noisier.
#'
#' @param by What a row is: `"pitcher"`, `"pitch_type"` (pitcher and pitch
#'   type, grouped the way FanGraphs groups them), `"team"`, or `"pitch"`
#'   (single pitches, with each pitch's runs saved).
#' @param period How to cut time: `"season"`, `"month"`, `"week"`, `"game"`,
#'   or `"all"` (the whole `from`-`to` window as one).
#' @param seasons,from,to Which pitches to use.
#' @param pitcher Optional IDs or (part of) names to keep.
#' @param min_pitches Drop rows with fewer pitches.
#' @param fangraphs Add FanGraphs/PitchingBot columns at the season level, if
#'   you've pointed [gsg_set_fangraphs()] at your export.
#' @return A tibble. Key columns: `stuff_grade` (no-location model),
#'   `pitching_grade` (full model), `*_runs` (expected runs saved per 100
#'   pitches), `actual_runs` (what really happened), `*_x_*` expected rates and
#'   `*_rate` actual rates. Pitcher rows also have `*_grade_mix`: graded
#'   against each pitch's own type, so a pitch mix doesn't count.
#' @examples
#' \dontrun{
#' grades()                                             # every pitcher-season
#' grades(by = "pitch_type", seasons = 2026)            # every pitch
#' grades(period = "month", pitcher = "Skenes")         # one pitcher by month
#' grades(by = "team", from = "2026-06-01", to = "2026-06-30", period = "all")
#' grades(period = "game", pitcher = "Skenes")          # start by start
#' }
#' @export
grades <- function(by = "pitcher", period = "season", seasons = NULL, from = NULL, to = NULL,
                   pitcher = NULL, min_pitches = 0, fangraphs = TRUE) {
  by <- match.arg(by, c("pitcher", "pitch_type", "team", "pitch"))
  p <- pitches(seasons, from, to, pitcher)
  if (nrow(p) == 0) stop("No pitches in that window.", call. = FALSE)
  p <- center_pitches(p, by)

  if (by == "pitch") {
    return(p |>
      dplyr::transmute(
        .data$game_date, .data$game_pk, .data$at_bat_number, .data$pitch_number,
        .data$pitcher, name = display_name(.data$player_name), .data$team, .data$pitch_type,
        .data$balls, .data$strikes, .data$release_speed, .data$description,
        stuff_runs    = round(-100 * .data$.d_stuff, 2),
        pitching_runs = round(-100 * .data$.d_pitching, 2),
        actual_runs   = round(-100 * .data$.d_actual, 2),
        stuff_x_whiff = round(.data$stuff_whiff, 3), pitching_x_whiff = round(.data$pitching_whiff, 3),
        stuff_x_swing = round(.data$stuff_swing, 3), pitching_x_swing = round(.data$pitching_swing, 3)
      ) |>
      dplyr::arrange(.data$game_date, .data$game_pk, .data$at_bat_number, .data$pitch_number))
  }

  p$.period <- period_key(p, period)
  groups <- switch(by,
    pitcher    = c(".period", "pitcher"),
    pitch_type = c(".period", "pitcher", "fg_type"),
    team       = c(".period", "team"))
  out <- summarise_grades(p, groups)

  # Who: name and team(s) for pitcher rows
  if (by != "team") {
    who <- p |>
      dplyr::summarise(name = display_name(dplyr::last(.data$player_name)),
                       team = paste(unique(stats::na.omit(.data$team)), collapse = "/"),
                       .by = dplyr::all_of(c(".period", "pitcher")))
    out <- dplyr::left_join(out, who, by = c(".period", "pitcher"))
  }
  if (by == "pitch_type") {
    totals <- dplyr::count(p, .data$.period, .data$pitcher, name = ".total")
    out <- out |>
      dplyr::left_join(totals, by = c(".period", "pitcher")) |>
      dplyr::mutate(usage = round(100 * .data$pitches / .data$.total, 1), .total = NULL) |>
      dplyr::rename(pitch_type = "fg_type")
  }

  kind <- switch(by, pitcher = "pitcher", pitch_type = "pitch_type", team = "team")
  types <- if (by == "pitch_type") out$pitch_type else NULL
  for (m in c("stuff", "pitching")) {
    out[[paste0(m, "_grade")]] <- to_scale(out[[paste0(m, "_runs")]], out$season_for_scale, types, kind, m)
    if (by == "pitcher") {
      out[[paste0(m, "_grade_mix")]] <- to_scale(out[[paste0(m, "_runs_mix")]], out$season_for_scale,
                                                 NULL, "pitcher_mix", m)
    }
  }
  out <- dplyr::select(out, -dplyr::any_of(c("stuff_runs_mix", "pitching_runs_mix")))

  out <- out |>
    dplyr::rename(period = ".period") |>
    dplyr::mutate(season = .data$season_for_scale, .after = "period") |>
    dplyr::select(-"season_for_scale") |>
    dplyr::mutate(dplyr::across(dplyr::ends_with("_runs"), function(x) round(x, 2)),
                  dplyr::across(dplyr::matches("_x_|_rate$|xwoba_on_contact"), function(x) round(x, 3)))

  if (fangraphs && period == "season" && by %in% c("pitcher", "pitch_type") && !is.null(fangraphs_file())) {
    fg <- read_fangraphs()
    if (by == "pitcher") {
      out <- dplyr::left_join(out, fg$season, by = c("season", "pitcher"))
    } else {
      out <- dplyr::left_join(out, fg$pitch, by = c("season", "pitcher", "pitch_type"))
    }
  }

  out |>
    dplyr::filter(.data$pitches >= min_pitches) |>
    dplyr::relocate(dplyr::any_of(c("period", "season", "pitcher", "name", "team", "pitch_type",
                                    "pitches", "usage", "stuff_grade", "pitching_grade",
                                    "stuff_grade_mix", "pitching_grade_mix",
                                    "stuff_runs", "pitching_runs", "actual_runs"))) |>
    dplyr::arrange(.data$period, dplyr::desc(.data$stuff_grade))
}

#' Rolling grades: how a pitcher (or pitch, or team) trends
#'
#' One row per group per game date: the grade over the trailing window ending
#' that day.
#'
#' @inheritParams grades
#' @param by `"pitcher"`, `"pitch_type"` or `"team"`.
#' @param window Window length.
#' @param unit `"days"` (calendar days ending that day) or `"pitches"` (his
#'   last `window` pitches through that day).
#' @examples
#' \dontrun{
#' rolling_grades(pitcher = "Skenes", window = 30)                  # last 30 days
#' rolling_grades(pitcher = "Skenes", window = 500, unit = "pitches")
#' }
#' @export
rolling_grades <- function(by = "pitcher", window = 30, unit = "days", seasons = NULL,
                           from = NULL, to = NULL, pitcher = NULL, min_pitches = 0) {
  by <- match.arg(by, c("pitcher", "pitch_type", "team"))
  unit <- match.arg(unit, c("days", "pitches"))
  p <- pitches(seasons, from, to, pitcher)
  if (nrow(p) == 0) stop("No pitches in that window.", call. = FALSE)
  p <- center_pitches(p, by)
  groups <- switch(by, pitcher = "pitcher", pitch_type = c("pitcher", "fg_type"), team = "team")
  p <- dplyr::arrange(p, !!!rlang::syms(groups), .data$game_date, .data$game_pk,
                      .data$at_bat_number, .data$pitch_number)
  p$.g <- do.call(paste, c(unname(as.list(p[groups])), sep = "|"))

  value_cols <- c(".d_stuff", ".d_pitching", ".d_actual")
  p$.d_actual[is.na(p$.d_actual)] <- 0
  pieces <- split(seq_len(nrow(p)), p$.g)
  out <- purrr::map(pieces, function(i) {
    g <- p[i, ]
    ends <- which(!duplicated(g$game_date, fromLast = TRUE))    # last pitch of each day
    cs <- rbind(0, apply(as.matrix(g[value_cols]), 2, cumsum))
    if (unit == "pitches") {
      start <- pmax(0, ends - window)
    } else {
      start <- findInterval(g$game_date[ends] - window, g$game_date)
    }
    n <- ends - start
    sums <- cs[ends + 1, , drop = FALSE] - cs[start + 1, , drop = FALSE]
    tibble::tibble(game_date = g$game_date[ends], season = g$game_year[ends],
                   group = g$.g[1], pitches = n,
                   stuff_runs = -100 * sums[, 1] / n, pitching_runs = -100 * sums[, 2] / n,
                   actual_runs = -100 * sums[, 3] / n,
                   name = if (by != "team") display_name(dplyr::last(g$player_name)) else NA_character_,
                   team = dplyr::last(g$team),
                   pitch_type = if (by == "pitch_type") g$fg_type[1] else NA_character_,
                   pitcher = if (by != "team") g$pitcher[1] else NA_integer_)
  }) |> dplyr::bind_rows()

  kind <- switch(by, pitcher = "pitcher", pitch_type = "pitch_type", team = "team")
  for (m in c("stuff", "pitching")) {
    out[[paste0(m, "_grade")]] <- to_scale(out[[paste0(m, "_runs")]], out$season, out$pitch_type, kind, m)
  }
  out |>
    dplyr::mutate(dplyr::across(dplyr::ends_with("_runs"), function(x) round(x, 2))) |>
    dplyr::filter(.data$pitches >= min_pitches) |>
    dplyr::select(dplyr::any_of(c("game_date", "season", "pitcher", "name", "team", "pitch_type",
                                  "pitches", "stuff_grade", "pitching_grade",
                                  "stuff_runs", "pitching_runs", "actual_runs"))) |>
    dplyr::select(-dplyr::any_of(if (by == "team") c("pitcher", "name") else character())) |>
    dplyr::select(-dplyr::any_of(if (by != "pitch_type") "pitch_type" else character())) |>
    dplyr::arrange(dplyr::across(dplyr::any_of(c("team", "pitcher", "pitch_type"))), .data$game_date)
}
