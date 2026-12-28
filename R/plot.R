# ============================================================================
# PLOTS
# ============================================================================

#' Plot a pitcher's rolling grades on fixed axes
#'
#' Both grades over a trailing window, one panel per season. The axes are
#' always the same (grades 60-140 with 100 marked; every season drawn on the
#' same March 20 - October 5 calendar), so any two pitchers' charts can be
#' compared at a glance.
#'
#' @param pitcher An MLBAM ID or (part of) a name. One pitcher.
#' @param window,unit The trailing window: `window` days (`unit = "days"`) or
#'   his last `window` pitches (`unit = "pitches"`).
#' @param seasons Seasons to show (default: all).
#' @param min_pitches Leave out days where the window holds fewer pitches
#'   (early-season windows are noisy).
#' @param grade_limits The y-axis range. Lines that leave it run off the edge
#'   rather than being dropped.
#' @return A ggplot object (prints the chart; add layers or `ggsave()` it).
#' @examples
#' \dontrun{
#' plot_rolling("Skenes")
#' plot_rolling("Skenes", window = 500, unit = "pitches")
#' plot_rolling("Tyler Rogers", seasons = 2024:2026, min_pitches = 150)
#' }
#' @export
plot_rolling <- function(pitcher, window = 30, unit = "days", seasons = NULL,
                         min_pitches = 0, grade_limits = c(60, 140)) {
  r <- rolling_grades(pitcher = pitcher, window = window, unit = unit,
                      seasons = seasons, min_pitches = min_pitches)
  if (nrow(r) == 0) stop("No pitches for that pitcher in that window.", call. = FALSE)
  if (length(unique(r$pitcher)) > 1) {
    found <- unique(r$name)
    stop("'", pitcher, "' matches more than one pitcher (", paste(utils::head(found, 5), collapse = ", "),
         "). Use a fuller name or his MLBAM ID.", call. = FALSE)
  }

  # Every season on the same calendar, so the panels line up month for month
  r$day <- as.Date(format(r$game_date, "2000-%m-%d"))
  long <- rbind(
    data.frame(season = r$season, day = r$day, model = "Stuff (no location)", grade = r$stuff_grade),
    data.frame(season = r$season, day = r$day, model = "Pitching (full)", grade = r$pitching_grade)
  )
  long$model <- factor(long$model, levels = c("Stuff (no location)", "Pitching (full)"))

  ggplot2::ggplot(long, ggplot2::aes(x = .data$day, y = .data$grade, colour = .data$model)) +
    ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::facet_wrap(~season, nrow = 1) +
    ggplot2::scale_x_date(limits = as.Date(c("2000-03-20", "2000-10-05")),
                          date_breaks = "1 month", date_labels = "%b") +
    ggplot2::scale_y_continuous(breaks = seq(grade_limits[1], grade_limits[2], 10)) +
    ggplot2::scale_colour_manual(values = c("Stuff (no location)" = "#e8590c",
                                            "Pitching (full)" = "#1c64c4")) +
    ggplot2::coord_cartesian(ylim = grade_limits) +
    ggplot2::labs(title = paste0(r$name[1], ": rolling ", window, "-", sub("s$", "", unit), " grades"),
                  x = NULL, y = "Grade (100 = average)", colour = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "top")
}
