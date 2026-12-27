# ============================================================================
# WHERE YOUR DATA LIVES
# ============================================================================
# The package holds code and the frozen models. Everything big (Statcast
# downloads, the pitch-by-pitch grade table, your FanGraphs export) lives in
# one folder on your computer, the "home". Set it once:
#
#   gsg_set_home("~/R Projects/GavinStuffGrades-data")
#
# Inside it:
#   statcast_days/<year>/<date>.rds   one downloaded day of Statcast
#   statcast/statcast_<year>.rds      a season of cleaned pitches
#   pitches/pitches_<year>.rds        every pitch with both models' grades
#   models/<version>/                 models you trained (override the shipped ones)
#   logs/                             daily update logs

config_file <- function() {
  file.path(tools::R_user_dir("GavinStuffGrades", "config"), "config.rds")
}

read_config <- function() {
  if (file.exists(config_file())) readRDS(config_file()) else list()
}

write_config <- function(...) {
  config <- utils::modifyList(read_config(), list(...))
  dir.create(dirname(config_file()), recursive = TRUE, showWarnings = FALSE)
  saveRDS(config, config_file())
  invisible(config)
}

#' Set the folder where your data lives
#'
#' Remembered between sessions (and used by the daily update). Creates the
#' folder if needed.
#'
#' @param path A folder, e.g. `"~/R Projects/GavinStuffGrades-data"`.
#' @return The folder, invisibly.
#' @export
gsg_set_home <- function(path) {
  path <- normalizePath(path.expand(path), mustWork = FALSE)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  write_config(home = path)
  message("Data home: ", path)
  invisible(path)
}

#' The folder where your data lives
#'
#' Set with [gsg_set_home()]. Can be overridden for one session with
#' `options(GavinStuffGrades.home = ...)` or the `GSG_HOME` environment variable.
#'
#' @return A folder path.
#' @export
gsg_home <- function() {
  home <- getOption("GavinStuffGrades.home", Sys.getenv("GSG_HOME", ""))
  if (!nzchar(home)) home <- read_config()$home
  if (is.null(home) || !nzchar(home)) {
    stop("No data home set yet. Run gsg_set_home(\"<a folder>\") first.", call. = FALSE)
  }
  home
}

home_path <- function(...) {
  path <- file.path(gsg_home(), ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

#' Use your FanGraphs export for side-by-side comparisons
#'
#' FanGraphs and PitchingBot numbers are FanGraphs' data, so they never ship
#' with the package or go on GitHub. Point this at the CSV you exported
#' (pitcher seasons with Stuff+, Location+, Pitching+, botStf, botCmd, botOvr,
#' IP, ERA-, FIP-, xFIP-, K%, BB%, MLBAMID, and the per-pitch columns such as
#' "Stf+ SL") and [grades()] and [build_leaderboard()] add those columns at the
#' season level.
#'
#' @param path Path to the CSV, or `NULL` to stop using one.
#' @export
gsg_set_fangraphs <- function(path) {
  if (!is.null(path)) {
    path <- normalizePath(path.expand(path), mustWork = TRUE)
  }
  write_config(fangraphs = path)
  invisible(path)
}

fangraphs_file <- function() {
  path <- read_config()$fangraphs
  if (is.null(path) || !file.exists(path)) NULL else path
}
