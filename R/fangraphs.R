# ============================================================================
# FANGRAPHS: your local export, for side-by-side comparisons
# ============================================================================
# FanGraphs' and PitchingBot's numbers are FanGraphs' data. They never ship
# with this package; point gsg_set_fangraphs() at the CSV you exported.

fangraphs_cache <- new.env()

read_fangraphs <- function(file = fangraphs_file()) {
  stamp <- paste(file, file.mtime(file))
  if (identical(fangraphs_cache$stamp, stamp)) return(fangraphs_cache$data)

  raw <- suppressWarnings(readr::read_csv(file, show_col_types = FALSE, name_repair = "unique_quiet",
                                          progress = FALSE))
  first_named <- function(name) {
    hit <- names(raw)[names(raw) == name | startsWith(names(raw), paste0(name, "..."))][1]
    if (is.na(hit)) rep(NA, nrow(raw)) else raw[[hit]]
  }
  number <- function(name) suppressWarnings(as.numeric(first_named(name)))
  innings <- function(ip) floor(ip) + round((ip %% 1) * 10) / 3   # 180.1 = 180 1/3
  pitcher <- suppressWarnings(as.integer(first_named("MLBAMID")))
  season  <- suppressWarnings(as.integer(first_named("Season")))

  season_rows <- tibble::tibble(
    season = season, pitcher = pitcher,
    ip = round(innings(number("IP")), 1),
    era_minus = number("ERA-"), fip_minus = number("FIP-"), xfip_minus = number("xFIP-"),
    k_pct = round(100 * number("K%"), 1), bb_pct = round(100 * number("BB%"), 1),
    fg_stuff_plus = number("Stuff+"), fg_location_plus = number("Location+"),
    fg_pitching_plus = number("Pitching+"),
    bot_stf = number("botStf"), bot_cmd = number("botCmd"), bot_ovr = number("botOvr")
  ) |>
    dplyr::filter(!is.na(.data$pitcher), !is.na(.data$season)) |>
    dplyr::distinct(.data$season, .data$pitcher, .keep_all = TRUE) |>
    dplyr::mutate(dplyr::across(c("era_minus", "fip_minus", "xfip_minus", "fg_stuff_plus",
                                  "fg_location_plus", "fg_pitching_plus", "bot_stf", "bot_cmd",
                                  "bot_ovr"), round))

  grade_names <- c("Stf+" = "fg_stuff_plus", "Loc+" = "fg_location_plus", "Pit+" = "fg_pitching_plus",
                   "botStf" = "bot_stf", "botCmd" = "bot_cmd", "botOvr" = "bot_ovr")
  pattern <- "^(Stf\\+|Loc\\+|Pit\\+|botStf|botCmd|botOvr) (CH|CU|FA|SI|SL|KC|FC|FS|FO)$"
  wanted <- unique(names(raw)[stringr::str_detect(names(raw), pattern)])
  pitch_rows <- if (length(wanted) == 0) {
    tibble::tibble(season = integer(), pitcher = integer(), pitch_type = character())
  } else {
    tibble::tibble(season = season, pitcher = pitcher, !!!raw[wanted]) |>
      dplyr::mutate(dplyr::across(-c("season", "pitcher"), function(v) suppressWarnings(as.numeric(v)))) |>
      tidyr::pivot_longer(-c("season", "pitcher"), names_to = c("grade", "pitch_type"),
                          names_sep = " ", values_to = "value") |>
      dplyr::filter(!is.na(.data$value), !is.na(.data$pitcher)) |>
      dplyr::mutate(grade = grade_names[.data$grade]) |>
      dplyr::distinct(.data$season, .data$pitcher, .data$pitch_type, .data$grade, .keep_all = TRUE) |>
      dplyr::mutate(value = round(.data$value)) |>
      tidyr::pivot_wider(names_from = "grade", values_from = "value")
  }
  data <- list(season = season_rows, pitch = pitch_rows)
  fangraphs_cache$stamp <- stamp
  fangraphs_cache$data  <- data
  data
}
