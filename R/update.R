# ============================================================================
# DAILY UPDATES: download new pitches and grade them
# ============================================================================

#' Download and grade any new pitches
#'
#' Downloads the season's Statcast days that aren't saved yet (through
#' yesterday), rebuilds the season, and grades it with the production models.
#' The whole season is re-graded each time because each pitcher's fastball
#' comparisons use his season so far. Safe to run any time: in the off-season
#' it just says there's nothing new.
#'
#' @param year Season to update (default: this year).
#' @param version Model set (default: the newest modern one).
#' @inheritParams download_statcast
#' @inheritParams build_season
#' @return The number of new days, invisibly.
#' @export
update_grades <- function(year = as.integer(format(Sys.Date(), "%Y")), version = NULL,
                          days_folder = home_path("statcast_days"),
                          season_folder = home_path("statcast")) {
  message("== GavinStuffGrades update, ", format(Sys.time(), "%Y-%m-%d %H:%M"), " ==")
  if (length(season_dates(year)) == 0) {
    message("The ", year, " season hasn't started yet. Nothing to do.")
    return(invisible(0))
  }
  new_days <- download_statcast(year, days_folder)
  graded <- file.exists(pitch_file(year))
  if (new_days == 0 && graded) {
    message("No new days.")
    return(invisible(0))
  }
  grade_season(year, version, days_folder, season_folder)
  invisible(new_days)
}

#' Retrain the models and re-grade this season
#'
#' Trains a new set of modern-era models on every season through today
#' ([train_production_models()]), then re-grades this season with them. Only
#' runs during the season (between opening day and the end of the regular
#' season); otherwise it says so and stops. [schedule_weekly_retrain()] runs
#' it once a week.
#'
#' @inheritParams train_production_models
#' @param force Retrain even outside the season.
#' @export
retrain_models <- function(season_folder = home_path("statcast"), extra_folder = NULL,
                           keep = 2, force = FALSE) {
  year <- as.integer(format(Sys.Date(), "%Y"))
  message("== GavinStuffGrades weekly retrain, ", format(Sys.time(), "%Y-%m-%d %H:%M"), " ==")
  in_season <- length(season_dates(year)) > 0 && Sys.Date() <= as.Date(paste0(year, "-10-11"))
  if (!in_season && !force) {
    message("Not during the season. Nothing to do.")
    return(invisible(NULL))
  }
  # This season's file must be current before training on it
  if (length(list.files(file.path(home_path("statcast_days"), year), pattern = "\\.rds$")) > 0) {
    build_season(year, season_folder = season_folder[1])
  }
  folder <- train_production_models("modern", season_folder = season_folder,
                                    extra_folder = extra_folder, keep = keep)
  if (length(season_dates(year)) > 0) grade_season(year, basename(folder), season_folder = season_folder,
                                                   extra_folder = extra_folder)
  invisible(folder)
}

plist_label <- "com.gdrod12.gavinstuffgrades.update"
plist_path  <- function(label = plist_label) {
  file.path(path.expand("~"), "Library", "LaunchAgents", paste0(label, ".plist"))
}

# Write and load a macOS LaunchAgent that runs one R expression on a schedule
launch_agent <- function(label, expression, interval, log) {
  if (Sys.info()[["sysname"]] != "Darwin") {
    stop("Scheduling here is for macOS. Elsewhere, schedule this with cron:\n  ",
         file.path(R.home("bin"), "Rscript"), " -e '", expression, "'", call. = FALSE)
  }
  home <- gsg_home()
  rscript <- file.path(R.home("bin"), "Rscript")
  esc <- function(x) gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE)
  plist <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
    '<plist version="1.0"><dict>',
    paste0('  <key>Label</key><string>', label, '</string>'),
    '  <key>ProgramArguments</key><array>',
    paste0('    <string>', esc(rscript), '</string>'),
    '    <string>-e</string>',
    paste0('    <string>', esc(expression), '</string>'),
    '  </array>',
    '  <key>EnvironmentVariables</key><dict>',
    paste0('    <key>GSG_HOME</key><string>', esc(home), '</string>'),
    '  </dict>',
    '  <key>StartCalendarInterval</key><dict>',
    paste0('    <key>', names(interval), '</key><integer>', unlist(interval), '</integer>'),
    '  </dict>',
    paste0('  <key>StandardOutPath</key><string>', esc(log), '</string>'),
    paste0('  <key>StandardErrorPath</key><string>', esc(log), '</string>'),
    '</dict></plist>'
  )
  path <- plist_path(label)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  suppressWarnings(system2("launchctl", c("unload", shQuote(path)), stdout = FALSE, stderr = FALSE))
  writeLines(plist, path)
  status <- system2("launchctl", c("load", "-w", shQuote(path)))
  if (status != 0) stop("launchctl couldn't load ", path, call. = FALSE)
  invisible(path)
}

remove_launch_agent <- function(label, what) {
  path <- plist_path(label)
  if (file.exists(path)) {
    system2("launchctl", c("unload", "-w", shQuote(path)))
    file.remove(path)
    message(what, " removed.")
  } else {
    message("No ", tolower(what), " was scheduled.")
  }
  invisible(NULL)
}

#' Run update_grades() every morning (macOS)
#'
#' Adds a macOS LaunchAgent that runs [update_grades()] once a day. If the Mac
#' is asleep at that time, it runs when it wakes. Output goes to
#' `<home>/logs/update.log`. Undo with [unschedule_daily_update()].
#'
#' @param hour,minute When to run, in your Mac's local time.
#' @export
schedule_daily_update <- function(hour = 8, minute = 17) {
  log <- home_path("logs", "update.log")
  launch_agent(plist_label, "GavinStuffGrades::update_grades()", list(Hour = hour, Minute = minute), log)
  message(sprintf("Scheduled: update_grades() every day at %02d:%02d. Log: %s", hour, minute, log))
  invisible(plist_path())
}

#' Stop the daily update
#' @export
unschedule_daily_update <- function() remove_launch_agent(plist_label, "Daily update")

retrain_label <- "com.gdrod12.gavinstuffgrades.retrain"

#' Run retrain_models() once a week (macOS)
#'
#' Adds a macOS LaunchAgent that runs [retrain_models()] once a week,
#' overnight. Outside the season it starts, sees there's nothing to do, and
#' stops. Output goes to `<home>/logs/retrain.log`. Undo with
#' [unschedule_weekly_retrain()].
#'
#' @param weekday Day of the week, 0 = Sunday ... 6 = Saturday (default Monday).
#' @param hour,minute When to start, in your Mac's local time.
#' @param season_folder,extra_folder Passed to [retrain_models()]: where the
#'   earlier seasons' files and the extra Statcast download are.
#' @export
schedule_weekly_retrain <- function(weekday = 1, hour = 1, minute = 23,
                                    season_folder = home_path("statcast"), extra_folder = NULL) {
  log <- home_path("logs", "retrain.log")
  expression <- paste0("GavinStuffGrades::retrain_models(season_folder = ", deparse1(season_folder),
                       ", extra_folder = ", deparse1(extra_folder), ")")
  launch_agent(retrain_label, expression, list(Weekday = weekday, Hour = hour, Minute = minute), log)
  day <- c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday")[weekday + 1]
  message(sprintf("Scheduled: retrain_models() every %s at %02d:%02d. Log: %s", day, hour, minute, log))
  invisible(plist_path(retrain_label))
}

#' Stop the weekly retrain
#' @export
unschedule_weekly_retrain <- function() remove_launch_agent(retrain_label, "Weekly retrain")
