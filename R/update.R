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
#' @param version Model version (default: the newest).
#' @inheritParams download_statcast
#' @return The number of new days, invisibly.
#' @export
update_grades <- function(year = as.integer(format(Sys.Date(), "%Y")), version = NULL,
                          days_folder = home_path("statcast_days")) {
  message("== GavinStuffGrades update, ", format(Sys.time(), "%Y-%m-%d %H:%M"), " ==")
  if (length(season_dates(year)) == 0) {
    message("The ", year, " season hasn't started yet. Nothing to do.")
    return(invisible(0))
  }
  models <- load_models(version)
  if (year %in% models$seasons) {
    message(year, " is one of the models' training seasons; its grades come from the lab's history. Nothing to do.")
    return(invisible(0))
  }
  new_days <- download_statcast(year, days_folder)
  graded <- file.exists(pitch_file(year))
  if (new_days == 0 && graded) {
    message("No new days.")
    return(invisible(0))
  }
  grade_season(year, version, days_folder)
  invisible(new_days)
}

plist_label <- "com.gdrod12.gavinstuffgrades.update"
plist_path  <- function() file.path(path.expand("~"), "Library", "LaunchAgents", paste0(plist_label, ".plist"))

#' Run update_grades() every morning (macOS)
#'
#' Adds a macOS LaunchAgent that runs [update_grades()] once a day. If the Mac
#' is asleep at that time, it runs when it wakes. Output goes to
#' `<home>/logs/update.log`. Undo with [unschedule_daily_update()].
#'
#' @param hour,minute When to run, in your Mac's local time.
#' @export
schedule_daily_update <- function(hour = 8, minute = 17) {
  if (Sys.info()[["sysname"]] != "Darwin") {
    stop("schedule_daily_update() is for macOS. Elsewhere, schedule this with cron:\n  ",
         file.path(R.home("bin"), "Rscript"), " -e 'GavinStuffGrades::update_grades()'", call. = FALSE)
  }
  home <- gsg_home()
  log  <- home_path("logs", "update.log")
  rscript <- file.path(R.home("bin"), "Rscript")
  esc <- function(x) gsub("&", "&amp;", gsub("<", "&lt;", x, fixed = TRUE), fixed = TRUE)
  plist <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
    '<plist version="1.0"><dict>',
    paste0('  <key>Label</key><string>', plist_label, '</string>'),
    '  <key>ProgramArguments</key><array>',
    paste0('    <string>', esc(rscript), '</string>'),
    '    <string>-e</string>',
    '    <string>GavinStuffGrades::update_grades()</string>',
    '  </array>',
    '  <key>EnvironmentVariables</key><dict>',
    paste0('    <key>GSG_HOME</key><string>', esc(home), '</string>'),
    '  </dict>',
    '  <key>StartCalendarInterval</key><dict>',
    paste0('    <key>Hour</key><integer>', hour, '</integer>'),
    paste0('    <key>Minute</key><integer>', minute, '</integer>'),
    '  </dict>',
    paste0('  <key>StandardOutPath</key><string>', esc(log), '</string>'),
    paste0('  <key>StandardErrorPath</key><string>', esc(log), '</string>'),
    '</dict></plist>'
  )
  dir.create(dirname(plist_path()), recursive = TRUE, showWarnings = FALSE)
  suppressWarnings(system2("launchctl", c("unload", shQuote(plist_path())), stdout = FALSE, stderr = FALSE))
  writeLines(plist, plist_path())
  status <- system2("launchctl", c("load", "-w", shQuote(plist_path())))
  if (status != 0) stop("launchctl couldn't load ", plist_path(), call. = FALSE)
  message(sprintf("Scheduled: update_grades() every day at %02d:%02d. Log: %s", hour, minute, log))
  invisible(plist_path())
}

#' Stop the daily update
#' @export
unschedule_daily_update <- function() {
  if (file.exists(plist_path())) {
    system2("launchctl", c("unload", "-w", shQuote(plist_path())))
    file.remove(plist_path())
    message("Daily update removed.")
  } else {
    message("No daily update was scheduled.")
  }
  invisible(NULL)
}
