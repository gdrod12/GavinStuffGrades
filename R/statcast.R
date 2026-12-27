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
  "balls", "strikes", "n_thruorder_pitcher",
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

# Each pitcher's most-thrown fastball that season, and how every pitch differs from it
add_fastball_diffs <- function(pitches) {
  primary <- pitches |>
    dplyr::filter(.data$pitch_group == "fastball") |>
    dplyr::count(.data$pitcher, .data$game_year, .data$pitch_type) |>
    dplyr::slice_max(.data$n, n = 1, by = c("pitcher", "game_year"), with_ties = FALSE) |>
    dplyr::select("pitcher", "game_year", fb_type = "pitch_type")
  averages <- pitches |>
    dplyr::semi_join(primary, by = dplyr::join_by("pitcher", "game_year", "pitch_type" == "fb_type")) |>
    dplyr::summarise(fb_velo = mean(.data$release_speed, na.rm = TRUE),
                     fb_hb   = mean(.data$hb, na.rm = TRUE),
                     fb_ivb  = mean(.data$ivb, na.rm = TRUE),
                     fb_axis = mean(.data$spin_axis, na.rm = TRUE),
                     .by = c("pitcher", "game_year"))
  pitches |>
    dplyr::select(-dplyr::any_of(c("velo_diff", "hb_diff", "ivb_diff", "axis_diff"))) |>
    dplyr::left_join(averages, by = c("pitcher", "game_year")) |>
    dplyr::mutate(velo_diff = .data$release_speed - .data$fb_velo,
                  hb_diff   = .data$hb - .data$fb_hb,
                  ivb_diff  = .data$ivb - .data$fb_ivb,
                  axis_diff = ((.data$spin_axis - .data$fb_axis + 180) %% 360) - 180) |>
    dplyr::select(-"fb_velo", -"fb_hb", -"fb_ivb", -"fb_axis")
}

#' Stack a season's saved days into one season file
#'
#' Adds each pitcher's fastball comparisons (from the season so far) and saves
#' `<home>/statcast/statcast_<year>.rds`.
#'
#' @inheritParams download_statcast
#' @return The season's pitches, invisibly.
#' @export
build_season <- function(year, days_folder = home_path("statcast_days")) {
  files <- day_file(season_dates(year), days_folder)
  files <- files[file.exists(files)]
  days  <- purrr::keep(purrr::map(files, readRDS), function(d) nrow(d) > 0)
  if (length(days) == 0) {
    message(year, ": no pitches downloaded yet")
    return(invisible(NULL))
  }
  # Day files from before away_team / inning_topbot were kept just lack them
  days <- purrr::map(days, function(d) {
    for (col in c("away_team", "inning_topbot")) if (!col %in% names(d)) d[[col]] <- NA_character_
    d
  })
  season <- add_fastball_diffs(dplyr::bind_rows(days))
  saveRDS(season, home_path("statcast", paste0("statcast_", year, ".rds")))
  message(year, ": ", format(nrow(season), big.mark = ","), " pitches")
  invisible(season)
}
