# ============================================================================
# FEATURES: what each model sees about a pitch
# ============================================================================
# Two models, chosen in the lab (github.com/gdrod12/pitch-model-lab):
#
#   stuff     the no-location model, the honest counterpart to Stuff+.
#             Velocity, movement, spin, release, extension, arm angle,
#             differences from the pitcher's fastball, pitch type, the count
#             and batter side. No location, and no approach angles (they're
#             measured at the plate and mostly give location away).
#   pitching  the full model, the counterpart to Pitching+: everything above
#             plus approach angles and where the pitch crossed the plate.

feature_sets <- list(
  stuff = c("release_speed", "ivb", "hb", "release_spin_rate", "spin_axis",
            "spin_per_mph", "release_pos_x", "release_pos_z", "release_extension",
            "arm_angle", "velo_diff", "hb_diff", "ivb_diff", "axis_diff",
            "pitch_type", "balls", "strikes", "stand_R", "same_hand"),
  pitching = c("release_speed", "ivb", "hb", "release_spin_rate", "spin_axis",
               "spin_per_mph", "release_pos_x", "release_pos_z", "release_extension",
               "vaa", "haa", "arm_angle", "velo_diff", "hb_diff", "ivb_diff", "axis_diff",
               "pitch_type", "x_edge_dist", "inside_half", "plate_z_norm",
               "balls", "strikes", "stand_R", "same_hand")
)

# Two eras, each with its own models (as in the lab's chapter 7):
#   modern  2020 on: everything above
#   early   2015-2019: no arm angle (not recorded before 2020) and no spin
#           axis (not recorded in 2015-2016), so no axis difference either
era_of <- function(year) ifelse(year < 2020, "early", "modern")
era_seasons <- function(era) if (era == "early") 2015:2019 else 2020:as.integer(format(Sys.Date(), "%Y"))
era_drop <- c("arm_angle", "spin_axis", "axis_diff")
feature_sets_for <- function(era) {
  if (era == "early") lapply(feature_sets, setdiff, era_drop) else feature_sets
}

#' The two models
#'
#' @return A named character vector: model key and what it is.
#' @export
gsg_models <- function() {
  c(stuff    = "Stuff (no location): the honest counterpart to Stuff+",
    pitching = "Pitching (full): the honest counterpart to Pitching+")
}

# Every pitch type gets the same factor levels everywhere, so the categorical
# feature means the same thing in training and scoring
pitch_type_levels <- c("FF", "SI", "FC", "SL", "ST", "SV", "CU", "KC", "CS",
                       "CH", "FS", "FO", "SC")

# Statcast pitch types -> FanGraphs' groups (FanGraphs folds sweepers and
# slurves into sliders, slow curves into curveballs). Others become NA.
fangraphs_pitch_type <- function(pitch_type) {
  pitch_type <- as.character(pitch_type)
  dplyr::case_when(
    pitch_type == "FF"                  ~ "FA",
    pitch_type %in% c("SL", "ST", "SV") ~ "SL",
    pitch_type %in% c("CU", "CS")       ~ "CU",
    pitch_type %in% c("SI", "FC", "KC", "CH", "FS", "FO") ~ pitch_type,
    .default = NA_character_
  )
}

pitch_names <- c(FA = "Four-seam", SI = "Sinker", FC = "Cutter", SL = "Slider",
                 CU = "Curveball", KC = "Knuckle curve", CH = "Changeup",
                 FS = "Splitter", FO = "Forkball")

# Turn a season of cleaned pitches (from build_season()) into model-ready rows:
# outcome columns and the features built from other columns
prepare_pitches <- function(raw) {
  zone_half_width <- 17 / 24 + 0.121     # half the plate plus the ball's radius, feet
  raw |>
    dplyr::filter(!stringr::str_detect(.data$description, "bunt"),
                  .data$description != "pitchout") |>
    dplyr::mutate(
      pitch_id      = paste0(.data$game_year, "_", dplyr::row_number()),
      pitch_type    = factor(.data$pitch_type, levels = pitch_type_levels),
      swing         = as.integer(.data$swing),
      whiff         = as.integer(.data$whiff),
      called_strike = as.integer(.data$called_strike),
      in_play       = as.integer(.data$in_play),
      contact       = as.integer(.data$swing == 1 & .data$whiff == 0),
      xwoba         = .data$estimated_woba_using_speedangle,
      # Inches from the nearest side edge of the zone (negative = inside it)
      x_edge_dist   = (abs(.data$plate_x) - zone_half_width) * 12,
      inside_half   = as.integer(dplyr::if_else(.data$stand == "R", -.data$plate_x, .data$plate_x) > 0),
      stand_R       = as.integer(.data$stand == "R"),
      same_hand     = as.integer(.data$stand == .data$p_throws)
    )
}
