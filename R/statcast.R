# ============================================================================
# STATCAST: download days from Baseball Savant and build season files
# ============================================================================
# Each day is saved to its own small file as soon as it's downloaded, so a
# download can stop at any time and pick up where it left off. Connection
# problems (wifi, Savant busy) wait and retry the same day; data problems
# (Savant sent something broken) skip the day and try it again next time.

statcast_cols <- function() {
  readr::cols_only(
    game_pk = readr::col_integer(), game_date = readr::col_date(), game_year = readr::col_integer(),
    game_type = readr::col_character(), pitcher = readr::col_integer(),
    player_name = readr::col_character(), batter = readr::col_integer(),
    at_bat_number = readr::col_integer(), pitch_number = readr::col_integer(),
    pitch_type = readr::col_character(), p_throws = readr::col_character(),
    stand = readr::col_character(), home_team = readr::col_character(),
    away_team = readr::col_character(), inning_topbot = readr::col_character(),
    release_speed = readr::col_double(), release_spin_rate = readr::col_double(),
    spin_axis = readr::col_double(), pfx_x = readr::col_double(), pfx_z = readr::col_double(),
    release_pos_x = readr::col_double(), release_pos_z = readr::col_double(),
    release_extension = readr::col_double(), arm_angle = readr::col_double(),
    vx0 = readr::col_double(), vy0 = readr::col_double(), vz0 = readr::col_double(),
    ax = readr::col_double(), ay = readr::col_double(), az = readr::col_double(),
    plate_x = readr::col_double(), plate_z = readr::col_double(),
    sz_top = readr::col_double(), sz_bot = readr::col_double(),
    balls = readr::col_integer(), strikes = readr::col_integer(),
    outs_when_up = readr::col_integer(), on_1b = readr::col_integer(),
    on_2b = readr::col_integer(), on_3b = readr::col_integer(),
    n_thruorder_pitcher = readr::col_integer(),
    description = readr::col_character(), delta_run_exp = readr::col_double(),
    estimated_woba_using_speedangle = readr::col_double()
  )
}

# Columns kept in a cleaned day, in order
kept_columns <- c(
  "game_pk", "game_date", "game_year", "pitcher", "player_name", "batter",
  "at_bat_number", "pitch_number", "pitch_type", "pitch_group",
  "p_throws", "stand", "home_team", "away_team", "inning_topbot",
  "release_speed", "ivb", "hb", "release_spin_rate", "spin_axis",
  "spin_per_mph", "release_pos_x", "release_pos_z", "release_extension",
  "arm_angle", "vaa", "haa",
  "plate_x", "plate_z", "plate_z_norm", "sz_top", "sz_bot",
  "balls", "strikes", "base_out", "n_thruorder_pitcher",
  "description", "swing", "whiff", "called_strike", "in_play",
  "delta_run_exp", "estimated_woba_using_speedangle"
)

# The regular-season dates to look at for a season (to yesterday, if it's ongoing)
season_dates <- function(year, today = Sys.Date()) {
  start <- as.Date(paste0(year, "-03-15"))
  end   <- as.Date(paste0(year, "-10-10"))
  if (year == 2020) start <- as.Date("2020-07-20")
  end <- min(end, today - 1)
  if (end < start) return(as.Date(character()))
  seq(start, end, by = "day")
}

day_file <- function(date, days_folder = home_path("statcast_days")) {
  file.path(days_folder, format(date, "%Y"), paste0(date, ".rds"))
}

savant_url <- function(date) {
  paste0("https://baseballsavant.mlb.com/statcast_search/csv?",
         "all=true&type=details&player_type=pitcher",
         "&game_date_gt=", date, "&game_date_lt=", date)
}

# Clean one day: regular season only, approach angles, movement in inches,
# lefties mirrored so one model covers both arms, outcome flags
clean_day <- function(day) {
  missing <- setdiff(names(statcast_cols()$cols), names(day))
  day[missing] <- NA
  day |>
    dplyr::filter(.data$game_type == "R", !is.na(.data$release_speed),
                  !is.na(.data$pfx_x), !is.na(.data$plate_x)) |>
    dplyr::mutate(
      pitch_group = dplyr::case_when(
        pitch_type %in% c("FF", "SI", "FC")                   ~ "fastball",
        pitch_type %in% c("SL", "ST", "SV", "CU", "KC", "CS") ~ "breaking",
        pitch_type %in% c("CH", "FS", "FO", "SC")             ~ "offspeed",
        .default = NA_character_
      ),
      vy_f = -sqrt(vy0^2 - 2 * ay * (50 - 17 / 12)),
      t_f  = (vy_f - vy0) / ay,
      vaa  = -atan((vz0 + az * t_f) / vy_f) * 180 / pi,
      haa  = -atan((vx0 + ax * t_f) / vy_f) * 180 / pi,
      hb   = pfx_x * 12,
      ivb  = pfx_z * 12,
      is_lhp        = p_throws == "L",
      release_pos_x = dplyr::if_else(is_lhp, -release_pos_x, release_pos_x),
      hb            = dplyr::if_else(is_lhp, -hb, hb),
      haa           = dplyr::if_else(is_lhp, -haa, haa),
      spin_axis     = dplyr::if_else(is_lhp, 360 - spin_axis, spin_axis),
      spin_per_mph  = release_spin_rate / release_speed,
      plate_z_norm  = (plate_z - sz_bot) / (sz_top - sz_bot),
      # outs and runners, e.g. "1_x2x" = 1 out, runner on second
      base_out = dplyr::if_else(is.na(outs_when_up), NA_character_,
                                paste0(outs_when_up, "_", dplyr::if_else(is.na(on_1b), "x", "1"),
                                       dplyr::if_else(is.na(on_2b), "x", "2"),
                                       dplyr::if_else(is.na(on_3b), "x", "3"))),
      swing = description %in% c("swinging_strike", "swinging_strike_blocked",
                                 "foul", "foul_tip", "hit_into_play"),
      whiff = description %in% c("swinging_strike", "swinging_strike_blocked"),
      called_strike = description == "called_strike",
      in_play       = description == "hit_into_play"
    ) |>
    dplyr::filter(!is.na(.data$pitch_group)) |>
    dplyr::select(dplyr::all_of(kept_columns))
}

# One attempt at one day. status: ok, no_games, connection_problem, data_problem
try_one_day <- function(date) {
  result <- function(status, data = NULL, message = "") list(status = status, data = data, message = message)
  response <- tryCatch(
    curl::curl_fetch_memory(savant_url(date),
                            handle = curl::new_handle(connecttimeout = 30, timeout = 300)),
    error = function(e) NULL
  )
  if (is.null(response)) {
    why <- if (curl::has_internet()) "Baseball Savant isn't responding" else "the internet connection is down"
    return(result("connection_problem", message = why))
  }
  code <- response$status_code
  if (code == 429 || code >= 500) return(result("connection_problem", message = paste("Savant busy, code", code)))
  if (code != 200) return(result("data_problem", message = paste("Savant refused, code", code)))

  temp <- tempfile(fileext = ".csv")
  writeBin(response$content, temp)
  if (file.size(temp) == 0) return(result("no_games", data = tibble::tibble()))
  if (!stringr::str_detect(readr::read_lines(temp, n_max = 1), "pitch_type")) {
    return(result("data_problem", message = "Savant sent something that isn't a Statcast file"))
  }
  pitches <- tryCatch({
    raw <- suppressWarnings(readr::read_csv(temp, col_types = statcast_cols(), progress = FALSE))
    if (nrow(readr::problems(raw)) > 0) stop(nrow(readr::problems(raw)), " values could not be read")
    clean_day(raw)
  }, error = function(e) conditionMessage(e))
  if (is.character(pitches)) return(result("data_problem", message = pitches))
  result(if (nrow(pitches) == 0) "no_games" else "ok", data = pitches)
}

get_day_patiently <- function(date, first_wait = 30, longest_wait = 600, max_tries = 12) {
  wait <- first_wait
  for (attempt in seq_len(max_tries)) {
    r <- try_one_day(date)
    if (r$status != "connection_problem") return(r)
    message(sprintf("  %s: %s. Waiting %d s...", date, r$message, wait))
    Sys.sleep(wait)
    wait <- min(wait * 2, longest_wait)
  }
  r
}

#' Download Statcast days that aren't saved yet
#'
#' Goes day by day through a season's regular-season dates (up to yesterday)
#' and saves each day to `<home>/statcast_days/<year>/`. Days already saved
#' are skipped, so it's safe to run again any time.
#'
#' @param year Season to download.
#' @param days_folder Where day files live. Point it at an existing folder of
#'   day files (e.g. the lab's `data_download/statcast_days`) to reuse them.
#' @param pause Seconds between downloads, to be polite to Savant.
#' @return The number of new days saved, invisibly.
#' @export
download_statcast <- function(year, days_folder = home_path("statcast_days"), pause = 1) {
  dates <- season_dates(year)
  dir.create(file.path(days_folder, year), recursive = TRUE, showWarnings = FALSE)
  todo <- dates[!file.exists(day_file(dates, days_folder))]
  saved <- 0
  for (i in seq_along(todo)) {
    date <- todo[i]
    r <- get_day_patiently(date)
    if (r$status %in% c("ok", "no_games")) {
      saveRDS(r$data, day_file(date, days_folder))
      saved <- saved + 1
      message(sprintf("[%d/%d] %s: %d pitches", i, length(todo), date, nrow(r$data)))
    } else {
      message(sprintf("[%d/%d] %s: skipped (%s)", i, length(todo), date, r$message))
    }
    Sys.sleep(pause)
  }
  invisible(saved)
}

# ---- Fastball comparisons, from the season SO FAR --------------------------------
# Each pitch is compared with the pitcher's main fastball (his most-thrown
# fastball type) over his earlier days that season, through the day before.
# A season's first outing uses last season's main fastball; a pitcher with no
# fastball yet has blank comparisons. Same rule as the lab's
# fastball_baseline = "so_far".
#
# `previous` (optional): last season's pitches, for the first-outing fallback.
# Seasons inside `pitches` serve as each other's "last season" too.

fastball_sums <- function(fb, by) {
  fb |>
    dplyr::mutate(sa = sin(.data$spin_axis * pi / 180), ca = cos(.data$spin_axis * pi / 180)) |>
    dplyr::summarise(
      n = dplyr::n(),
      v = sum(.data$release_speed, na.rm = TRUE), nv = sum(!is.na(.data$release_speed)),
      h = sum(.data$hb, na.rm = TRUE), nh = sum(!is.na(.data$hb)),
      i = sum(.data$ivb, na.rm = TRUE), ni = sum(!is.na(.data$ivb)),
      s = sum(.data$sa, na.rm = TRUE), co = sum(.data$ca, na.rm = TRUE), na = sum(!is.na(.data$sa)),
      .by = dplyr::all_of(by))
}

fastball_means <- function(x) {
  dplyr::mutate(x,
    fb_velo = dplyr::if_else(.data$nv > 0, .data$v / .data$nv, NA_real_),
    fb_hb   = dplyr::if_else(.data$nh > 0, .data$h / .data$nh, NA_real_),
    fb_ivb  = dplyr::if_else(.data$ni > 0, .data$i / .data$ni, NA_real_),
    fb_axis = dplyr::if_else(.data$na > 0, (atan2(.data$s, .data$co) * 180 / pi) %% 360, NA_real_))
}

add_fastball_diffs <- function(pitches, previous = NULL) {
  fb <- dplyr::filter(pitches, .data$pitch_group == "fastball")
  sums <- c("n", "v", "nv", "h", "nh", "i", "ni", "s", "co", "na")
  daily <- fastball_sums(fb, c("pitcher", "game_year", "game_date", "pitch_type")) |>
    dplyr::arrange(.data$pitcher, .data$game_year, .data$pitch_type, .data$game_date) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(sums), cumsum),
                  .by = c("pitcher", "game_year", "pitch_type")) |>
    dplyr::rename(fb_date = "game_date")
  days  <- dplyr::distinct(pitches, .data$pitcher, .data$game_year, .data$game_date)
  types <- dplyr::distinct(daily, .data$pitcher, .data$game_year, .data$pitch_type)
  so_far <- days |>
    dplyr::inner_join(types, by = c("pitcher", "game_year"), relationship = "many-to-many") |>
    dplyr::inner_join(daily, by = dplyr::join_by("pitcher", "game_year", "pitch_type",
                                                 dplyr::closest("game_date" > "fb_date"))) |>
    dplyr::slice_max(.data$n, n = 1, by = c("pitcher", "game_year", "game_date"), with_ties = FALSE) |>
    fastball_means() |>
    dplyr::select("pitcher", "game_year", "game_date", "fb_velo", "fb_hb", "fb_ivb", "fb_axis")

  # Last season's main fastball, for each season's first outing(s)
  all_fb <- dplyr::bind_rows(fb, if (!is.null(previous)) dplyr::filter(previous, .data$pitch_group == "fastball"))
  last <- fastball_sums(all_fb, c("pitcher", "game_year", "pitch_type")) |>
    dplyr::slice_max(.data$n, n = 1, by = c("pitcher", "game_year"), with_ties = FALSE) |>
    fastball_means() |>
    dplyr::transmute(.data$pitcher, game_year = .data$game_year + 1L, ls_velo = .data$fb_velo,
                     ls_hb = .data$fb_hb, ls_ivb = .data$fb_ivb, ls_axis = .data$fb_axis)

  pitches |>
    dplyr::select(-dplyr::any_of(c("velo_diff", "hb_diff", "ivb_diff", "axis_diff"))) |>
    dplyr::left_join(so_far, by = c("pitcher", "game_year", "game_date")) |>
    dplyr::left_join(last, by = c("pitcher", "game_year")) |>
    dplyr::mutate(fb_velo = dplyr::coalesce(.data$fb_velo, .data$ls_velo),
                  fb_hb   = dplyr::coalesce(.data$fb_hb, .data$ls_hb),
                  fb_ivb  = dplyr::coalesce(.data$fb_ivb, .data$ls_ivb),
                  fb_axis = dplyr::coalesce(.data$fb_axis, .data$ls_axis),
                  velo_diff = .data$release_speed - .data$fb_velo,
                  hb_diff   = .data$hb - .data$fb_hb,
                  ivb_diff  = .data$ivb - .data$fb_ivb,
                  axis_diff = ((.data$spin_axis - .data$fb_axis + 180) %% 360) - 180) |>
    dplyr::select(-dplyr::any_of(c("fb_velo", "fb_hb", "fb_ivb", "fb_axis",
                                   "ls_velo", "ls_hb", "ls_ivb", "ls_axis")))
}

# ---- Base-out state for season files that don't have it ---------------------------
# Day files downloaded by version 0.2.0 on keep outs and runners. Older season
# files (and the lab's) don't; this joins them from the lab's extra Statcast
# download (data_download/statcast_extra/<year>/*.rds).
add_base_out <- function(pitches, extra_folder) {
  years <- unique(pitches$game_year)
  states <- dplyr::bind_rows(purrr::map(years, function(y) {
    files <- list.files(file.path(extra_folder, y), pattern = "^[0-9-]+\\.rds$", full.names = TRUE)
    if (length(files) == 0) {
      message("  no base-out data for ", y, " in ", extra_folder, "; count-only run values there")
      return(NULL)
    }
    dplyr::bind_rows(purrr::map(files, readRDS)) |>
      dplyr::distinct(.data$game_pk, .data$at_bat_number, .data$pitch_number, .keep_all = TRUE) |>
      dplyr::transmute(.data$game_pk, .data$at_bat_number, .data$pitch_number,
                       base_out_extra = paste0(.data$outs_when_up, "_",
                                               dplyr::if_else(is.na(.data$on_1b), "x", "1"),
                                               dplyr::if_else(is.na(.data$on_2b), "x", "2"),
                                               dplyr::if_else(is.na(.data$on_3b), "x", "3")))
  }))
  if (!"base_out" %in% names(pitches)) pitches$base_out <- NA_character_
  if (nrow(states) == 0) return(pitches)
  pitches |>
    dplyr::left_join(states, by = c("game_pk", "at_bat_number", "pitch_number")) |>
    dplyr::mutate(base_out = dplyr::coalesce(.data$base_out, .data$base_out_extra)) |>
    dplyr::select(-"base_out_extra")
}

# Read a season file from the first folder that has it
find_season_file <- function(year, season_folder) {
  hits <- file.path(season_folder, paste0("statcast_", year, ".rds"))
  hits <- hits[file.exists(hits)]
  if (length(hits) == 0) NA_character_ else hits[1]
}

#' Stack a season's saved days into one season file
#'
#' Adds each pitcher's fastball comparisons (from the season so far, with last
#' season's main fastball for his first outing) and saves
#' `<home>/statcast/statcast_<year>.rds`.
#'
#' @inheritParams download_statcast
#' @param season_folder Folders to look in for last season's file (for the
#'   first-outing fallback), in order.
#' @return The season's pitches, invisibly.
#' @export
build_season <- function(year, days_folder = home_path("statcast_days"),
                         season_folder = home_path("statcast")) {
  files <- day_file(season_dates(year), days_folder)
  files <- files[file.exists(files)]
  days  <- purrr::keep(purrr::map(files, readRDS), function(d) nrow(d) > 0)
  if (length(days) == 0) {
    message(year, ": no pitches downloaded yet")
    return(invisible(NULL))
  }
  # Day files from before away_team / inning_topbot were kept just lack them
  days <- purrr::map(days, function(d) {
    for (col in c("away_team", "inning_topbot", "base_out")) if (!col %in% names(d)) d[[col]] <- NA_character_
    d
  })
  last_file <- find_season_file(year - 1, season_folder)
  previous <- if (!is.na(last_file)) readRDS(last_file) else NULL
  season <- add_fastball_diffs(dplyr::bind_rows(days), previous)
  saveRDS(season, home_path("statcast", paste0("statcast_", year, ".rds")))
  message(year, ": ", format(nrow(season), big.mark = ","), " pitches")
  invisible(season)
}
