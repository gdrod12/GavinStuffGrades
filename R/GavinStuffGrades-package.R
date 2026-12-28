#' GavinStuffGrades: honest pitch quality grades from Statcast
#'
#' Start here:
#' * [gsg_set_home()] once, to say where your data lives
#' * [import_lab_history()] once, for the honest 2020-2026 grades
#' * [grades()] and [rolling_grades()] to condense the pitch table
#' * [plot_rolling()] to chart a pitcher's trend on fixed axes
#' * [build_leaderboard()] for a sortable page
#' * [update_grades()] / [schedule_daily_update()] to grade new pitches
#'
#' @keywords internal
#' @importFrom rlang .data :=
"_PACKAGE"

# Column names used inside dplyr verbs in the Statcast cleaning code
utils::globalVariables(c(
  "pitch_type", "vy0", "ay", "vz0", "az", "vx0", "ax", "vy_f", "t_f", "pfx_x", "pfx_z",
  "p_throws", "is_lhp", "release_pos_x", "hb", "haa", "spin_axis", "release_spin_rate",
  "release_speed", "plate_z", "sz_bot", "sz_top", "description", "balls", "strikes"
))
