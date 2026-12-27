test_that("teams are worked out from the batters when inning_topbot is missing", {
  # Game 1 at NYY vs BOS. Home pitchers 1 (starter) and 2 face BOS batters 11-13;
  # away pitchers 3 and 4 face NYY batters 21-23. Pitcher 2 only faces 13, who
  # the starter also faced. Game 2: pitcher 3 pitches at home for BOS.
  df <- tibble::tibble(
    game_pk = c(1, 1, 1, 1, 1, 1, 1, 2),
    game_date = as.Date(c(rep("2024-05-01", 7), "2024-05-03")),
    pitcher = c(1, 1, 1, 3, 4, 2, 4, 3),
    batter  = c(11, 12, 13, 21, 22, 13, 23, 99),
    at_bat_number = c(1, 2, 3, 4, 5, 6, 7, 1),
    home_team = c(rep("NYY", 7), "BOS")
  )
  out <- GavinStuffGrades:::add_team(df)
  expect_equal(out$team, c("NYY", "NYY", "NYY", "BOS", NA, "NYY", NA, "BOS"))
})

test_that("inning_topbot is used when present", {
  df <- tibble::tibble(game_pk = 1, game_date = as.Date("2024-05-01"), pitcher = 1, batter = 2,
                       at_bat_number = 5, home_team = "NYY", away_team = "BOS",
                       inning_topbot = c("Top", "Bot"))
  expect_equal(GavinStuffGrades:::add_team(df)$team, c("NYY", "BOS"))
})

test_that("FanGraphs pitch groups", {
  expect_equal(GavinStuffGrades:::fangraphs_pitch_type(c("FF", "ST", "CS", "SI", "EP")),
               c("FA", "SL", "CU", "SI", NA))
})
