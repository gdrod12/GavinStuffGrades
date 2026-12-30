# ============================================================================
# LEADERBOARD: a sortable HTML page of grades for any timeframe
# ============================================================================

#' Build a sortable leaderboard page
#'
#' One self-contained HTML file with three splits (whole pitcher, by pitch,
#' by team), sortable columns, search and filters. Uses [grades()], so any
#' timeframe works. FanGraphs/PitchingBot columns appear for season pages
#' if you've set [gsg_set_fangraphs()]; they're read from your own file and
#' the page stays on your computer.
#'
#' @inheritParams grades
#' @param file Where to write the page (default: `<home>/leaderboards/`).
#' @param min_pitches Default "Min pitches" filter for each split, e.g.
#'   `list(pitcher = 200, pitch = 50, team = 0)`. Default 0 everywhere (the page
#'   lets you change it).
#' @param pitch_links Make every row clickable (pitchers, pitches and teams):
#'   it opens every pitch behind the row, each with its own grades and a
#'   Baseball Savant video link. A team row shows every pitch its staff threw. Writes
#'   one small file per pitcher-season to `<home>/pitch_files/` (once per
#'   season; rebuilt when the season's grades change). The page needs those
#'   files next to it, so keep it in the data home or pass `pitch_links = FALSE`.
#' @param open Open it in your browser.
#' @return The file path, invisibly.
#' @examples
#' \dontrun{
#' build_leaderboard()                                    # every season
#' build_leaderboard(seasons = 2026, period = "month")    # 2026 by month
#' build_leaderboard(from = "2027-04-01", to = "2027-04-30", period = "all")
#' }
#' @export
build_leaderboard <- function(seasons = NULL, from = NULL, to = NULL, period = "season",
                              file = NULL, min_pitches = NULL, pitch_links = TRUE,
                              open = interactive()) {
  args <- list(seasons = seasons, from = from, to = to, period = period)
  message("Grading pitchers...")
  pitcher_rows <- do.call(grades, c(args, by = "pitcher"))
  message("Grading pitches...")
  pitch_rows <- do.call(grades, c(args, by = "pitch_type"))
  message("Grading teams...")
  team_rows <- do.call(grades, c(args, by = "team"))

  if (is.null(min_pitches)) min_pitches <- list(pitcher = 0, pitch = 0, team = 0)
  window <- if (!is.null(from) || !is.null(to)) {
    paste(from %||% "start", "to", to %||% "latest")
  } else {
    s <- sort(unique(pitcher_rows$season))
    if (length(s) > 1) paste0(min(s), "-", max(s)) else as.character(s)
  }
  sources <- pitch_seasons()
  sources <- sources[sources$season %in% unique(pitcher_rows$season), ]
  oof  <- sources$season[sources$grade_source == "out_of_fold"]
  prod <- sources[sources$grade_source != "out_of_fold", ]
  source_text <- paste0(
    "Every pitch is graded by a model that never saw the pitcher who threw it (20 pitcher groups). ",
    if (length(oof)) paste0(paste(unique(range(oof)), collapse = "-"), " grades are from the lab's runs. ") else "",
    if (nrow(prod)) paste0(paste(prod$season, collapse = ", "), " graded by model set ",
                           paste(unique(prod$grade_source), collapse = ", "), ". ") else "")

  as_text_dates <- function(df) dplyr::mutate(df, dplyr::across(dplyr::any_of(c("first_date", "last_date")), as.character))
  data <- list(pitcher = as_text_dates(pitcher_rows), pitch = as_text_dates(pitch_rows),
               team = as_text_dates(team_rows))

  if (is.null(file)) {
    name <- paste0("leaderboard_", gsub("[^0-9A-Za-z]+", "_", window), "_", period, ".html")
    file <- home_path("leaderboards", name)
  }
  pitch_base <- NULL
  team_pitchers <- NULL
  pitcher_names <- NULL
  if (pitch_links) {
    message("Writing pitch-by-pitch files...")
    first_year <- min(as.integer(substr(as.character(pitcher_rows$first_date), 1, 4)))
    years <- seq(first_year, max(pitcher_rows$season))
    years <- years[file.exists(pitch_file(years))]
    folder <- write_pitch_files(years)
    pitch_base <- relative_url(dirname(normalizePath(file, mustWork = FALSE)), folder)
    # Which pitchers threw for each team each season (a team row opens their
    # files and keeps that team's pitches), and everyone's name
    who <- dplyr::bind_rows(purrr::map(years, function(y) {
      dplyr::distinct(read_season(y), .data$game_year, .data$team, .data$pitcher, .data$player_name)
    }))
    team_pitchers <- purrr::map(split(who, who$game_year), function(s) {
      purrr::map(split(s$pitcher, s$team), unique)
    })
    names_once <- dplyr::distinct(who, .data$pitcher, .keep_all = TRUE)
    pitcher_names <- as.list(stats::setNames(display_name(names_once$player_name), names_once$pitcher))
  }
  info <- list(
    about = paste0(window, ", by ", period, ". Built ", format(Sys.time(), "%B %d, %Y"), "."),
    source = source_text, min_pitches = min_pitches, period = period, pitch_base = pitch_base,
    team_pitchers = team_pitchers, pitcher_names = pitcher_names)

  page <- paste(readLines(system.file("templates", "leaderboard.html", package = "GavinStuffGrades"),
                          warn = FALSE), collapse = "\n")
  fill_in <- function(page, marker, value) {
    parts <- strsplit(page, marker, fixed = TRUE)[[1]]
    paste0(parts[1], value, parts[2])
  }
  page <- fill_in(page, "/*DATA*/null",
                  jsonlite::toJSON(purrr::map(data, as.list), dataframe = "columns", na = "null",
                                   digits = NA, auto_unbox = FALSE))
  page <- fill_in(page, "/*INFO*/null", jsonlite::toJSON(info, auto_unbox = TRUE))

  writeLines(page, file)
  message("Written: ", file)
  if (open) utils::browseURL(file)
  invisible(file)
}

`%||%` <- function(a, b) if (is.null(a)) b else a


# ---- Pitch-by-pitch files for the page's drill-down ----------------------------
# One small JavaScript file per pitcher-season, loaded only when a row is
# clicked, so the page stays fast with millions of pitches.
#
# Single-pitch grades: 100 = the average pitch of that type that season,
# 10 = one standard deviation of single pitches of that type. (A single pitch
# varies far more than a pitcher's average, so this is its own scale.)

write_pitch_files <- function(seasons, folder = home_path("pitch_files")) {
  folder <- normalizePath(folder, mustWork = FALSE)
  for (year in seasons) {
    out <- file.path(folder, year)
    stamp_file <- file.path(out, "built_from.txt")
    stamp <- paste(file.mtime(pitch_file(year)), "format 2")   # format 2 adds the team
    if (file.exists(stamp_file) && identical(readLines(stamp_file, warn = FALSE), stamp)) next
    message("  ", year, " ...")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    p <- read_season(year)
    group <- dplyr::coalesce(fangraphs_pitch_type(p$pitch_type), p$pitch_type)
    single_grade <- function(xrv) {
      value <- -xrv
      round(100 + 10 * (value - stats::ave(value, group)) /
              stats::ave(value, group, FUN = function(v) if (length(v) > 1) stats::sd(v) else NA))
    }
    cols <- tibble::tibble(
      d  = as.character(p$game_date), tm = p$team, g = p$game_pk, ab = p$at_bat_number, pn = p$pitch_number,
      pt = p$pitch_type, fg = fangraphs_pitch_type(p$pitch_type),
      v  = round(p$release_speed, 1), b = p$balls, s = p$strikes, r = p$description,
      sg = single_grade(p$stuff_xrv), pg = single_grade(p$pitching_xrv),
      w  = round(100 * p$stuff_whiff, 1),
      rv = round(-p$delta_run_exp, 3)
    )
    pieces <- split(seq_len(nrow(cols)), p$pitcher)
    for (id in names(pieces)) {
      key <- paste0(year, "_", id)
      json <- jsonlite::toJSON(as.list(cols[pieces[[id]], ]), dataframe = "columns",
                               na = "null", digits = NA)
      writeLines(paste0("(window.GSG_PITCHES=window.GSG_PITCHES||{})[\"", key, "\"]=", json, ";"),
                 file.path(out, paste0(id, ".js")))
    }
    writeLines(stamp, stamp_file)
  }
  folder
}

# A relative URL from one folder to another (both absolute), for <script src>
relative_url <- function(from, to) {
  split_path <- function(x) strsplit(normalizePath(x, mustWork = FALSE), "/", fixed = TRUE)[[1]]
  a <- split_path(from); b <- split_path(to)
  n <- 0
  while (n < min(length(a), length(b)) && a[n + 1] == b[n + 1]) n <- n + 1
  parts <- c(rep("..", length(a) - n), b[seq_along(b) > n])
  paste(vapply(parts, utils::URLencode, character(1), reserved = TRUE), collapse = "/")
}
