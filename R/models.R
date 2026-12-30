# ============================================================================
# MODELS: five outcome models per grade, combined into expected run value
# ============================================================================
# Each grade (stuff, pitching) is a chain of five XGBoost models:
#   swing          P(swing)
#   called_strike  P(called strike | take)
#   whiff          P(whiff | swing)
#   in_play        P(in play | contact)
#   xwoba          E[xwOBA | in play]
# combined with run values into xRV, the pitch's expected run value
# (from the batter's side: lower = better for the pitcher).

components <- list(
  swing = list(label = "swing", objective = "binary:logistic", metric = "logloss",
               rows = function(df) df),
  called_strike = list(label = "called_strike", objective = "binary:logistic", metric = "logloss",
                       rows = function(df) dplyr::filter(df, .data$swing == 0,
                         .data$description %in% c("called_strike", "ball", "blocked_ball"))),
  whiff = list(label = "whiff", objective = "binary:logistic", metric = "logloss",
               rows = function(df) dplyr::filter(df, .data$swing == 1)),
  in_play = list(label = "in_play", objective = "binary:logistic", metric = "logloss",
                 rows = function(df) dplyr::filter(df, .data$contact == 1)),
  xwoba = list(label = "xwoba", objective = "reg:squarederror", metric = "rmse",
               rows = function(df) dplyr::filter(df, .data$in_play == 1, !is.na(.data$xwoba)))
)

# The settings the lab settled on: XGBoost defaults from the lab plus the
# pitcher rule (no pitcher counts for more than 7,000 pitches, and every leaf
# needs two pitchers' worth, so no leaf can be learned from one pitcher).
# Depth, tuning and the rule all scored within .005 of each other in the lab.
default_params <- list(eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8,
                       lambda = 1, alpha = 0, gamma = 0,
                       pitcher_cap = 7000, pitchers_per_leaf = 2)

n_threads <- function() max(1L, parallel::detectCores() - 1L)

make_dmatrix <- function(df, features, label = NULL, weight = NULL) {
  xgboost::xgb.DMatrix(as.data.frame(df[, features]),
                       label = if (!is.null(label)) as.numeric(df[[label]]),
                       weight = weight, nthread = n_threads())
}

# The pitcher rule: cap each pitcher's total weight, and make every leaf need
# `pitchers_per_leaf` pitchers' worth of weight
pitcher_rule <- function(rows, params, spec) {
  cap <- params$pitcher_cap
  k   <- params$pitchers_per_leaf
  xgb_params <- params[setdiff(names(params), c("pitcher_cap", "pitchers_per_leaf"))]
  if (is.null(cap) || is.null(k)) return(list(params = xgb_params, weight = NULL))
  by_pitcher <- stats::ave(rep(1, nrow(rows)), rows$pitcher, FUN = length)
  most_per_pitch <- if (spec$objective == "binary:logistic") 0.25 else 1
  xgb_params$min_child_weight <- k * cap * most_per_pitch
  list(params = xgb_params, weight = pmin(1, cap / by_pitcher))
}

# Train one component. 15% of pitchers (never trained on) decide when to stop.
train_component <- function(rows, features, spec, params, seed = 1) {
  set.seed(seed)
  pitchers <- unique(rows$pitcher)
  stoppers <- rows$pitcher %in% sample(pitchers, ceiling(0.15 * length(pitchers)))
  train <- rows[!stoppers, ]
  rule  <- pitcher_rule(train, params, spec)
  xgboost::xgb.train(
    params  = c(list(objective = spec$objective, eval_metric = spec$metric,
                     nthread = n_threads(), seed = seed), rule$params),
    data    = make_dmatrix(train, features, spec$label, rule$weight),
    nrounds = 10000,
    evals   = list(stopping = make_dmatrix(rows[stoppers, ], features, spec$label)),
    early_stopping_rounds = 50,
    verbose = 0
  )
}


# ---- Run values ---------------------------------------------------------------
# The run value of a strike, ball, foul and ball in play, for the pitch's count
# AND base-out state (24 states). A cell with fewer than 30 pitches of that
# event uses the count's average; a ball in play's run value is
# delta_run_exp ~ xwOBA x state + count, so its slope differs by state. A pitch
# with no recorded state uses the count's values. Same as the lab's
# run_value_context = "base_out".

strike_descriptions <- c("called_strike", "swinging_strike", "swinging_strike_blocked")
ball_descriptions   <- c("ball", "blocked_ball")
foul_descriptions   <- c("foul", "foul_tip")

pitch_event <- function(description) {
  dplyr::case_when(description %in% strike_descriptions ~ "strike",
                   description %in% ball_descriptions   ~ "ball",
                   description %in% foul_descriptions   ~ "foul")
}

run_value_tables <- function(df) {
  df <- dplyr::filter(df, !is.na(.data$delta_run_exp))
  df$event <- pitch_event(df$description)
  by_count <- df |>
    dplyr::filter(!is.na(.data$event)) |>
    dplyr::summarise(rv = mean(.data$delta_run_exp), .by = c("balls", "strikes", "event")) |>
    tidyr::pivot_wider(names_from = "event", values_from = "rv", names_prefix = "rv_")
  in_play <- dplyr::filter(df, .data$in_play == 1, !is.na(.data$xwoba))
  fit <- stats::lm(delta_run_exp ~ xwoba + factor(paste(balls, strikes)), data = in_play)
  by_count$rv_in_play_at_0 <- stats::predict(
    fit, newdata = tibble::tibble(xwoba = 0, balls = by_count$balls, strikes = by_count$strikes))
  slope <- unname(stats::coef(fit)[["xwoba"]])
  out <- list(by_count = by_count, xwoba_slope = slope)

  d <- dplyr::filter(df, !is.na(.data$base_out))
  if (nrow(d) == 0) return(out)
  cells <- d |>
    dplyr::filter(!is.na(.data$event)) |>
    dplyr::summarise(rv = mean(.data$delta_run_exp), n = dplyr::n(),
                     .by = c("balls", "strikes", "base_out", "event")) |>
    dplyr::filter(.data$n >= 30) |>
    dplyr::select(-"n") |>
    tidyr::pivot_wider(names_from = "event", values_from = "rv", names_prefix = "rv_")
  for (col in c("rv_strike", "rv_ball", "rv_foul")) if (!col %in% names(cells)) cells[[col]] <- NA_real_
  grid <- tidyr::expand_grid(dplyr::select(by_count, "balls", "strikes"), base_out = sort(unique(d$base_out)))
  table <- grid |>
    dplyr::left_join(cells, by = c("balls", "strikes", "base_out")) |>
    dplyr::left_join(dplyr::select(by_count, "balls", "strikes", c_strike = "rv_strike", c_ball = "rv_ball",
                                   c_foul = "rv_foul", c_in_play = "rv_in_play_at_0"),
                     by = c("balls", "strikes")) |>
    dplyr::mutate(rv_strike = dplyr::coalesce(.data$rv_strike, .data$c_strike),
                  rv_ball   = dplyr::coalesce(.data$rv_ball, .data$c_ball),
                  rv_foul   = dplyr::coalesce(.data$rv_foul, .data$c_foul))
  ip <- dplyr::filter(d, .data$in_play == 1, !is.na(.data$xwoba))
  fit2 <- stats::lm(delta_run_exp ~ xwoba * base_out + factor(paste(balls, strikes)), data = ip)
  at0 <- stats::predict(fit2, newdata = dplyr::mutate(table, xwoba = 0))
  at1 <- stats::predict(fit2, newdata = dplyr::mutate(table, xwoba = 1))
  out$by_state <- table |>
    dplyr::mutate(rv_in_play_at_0 = dplyr::coalesce(at0, .data$c_in_play),
                  rv_xwoba_slope  = dplyr::coalesce(at1 - at0, slope)) |>
    dplyr::select("balls", "strikes", "base_out", "rv_strike", "rv_ball", "rv_foul",
                  "rv_in_play_at_0", "rv_xwoba_slope")
  out
}

# Expected run value of each pitch from its five predictions, count and base-out state
xrv_value <- function(pred, balls, strikes, run_values, base_out = NULL) {
  key <- tibble::tibble(balls = balls, strikes = strikes)
  rv <- dplyr::left_join(key, run_values$by_count, by = c("balls", "strikes"))
  rv$rv_xwoba_slope <- run_values$xwoba_slope
  if (!is.null(base_out) && !is.null(run_values$by_state)) {
    st <- dplyr::left_join(dplyr::mutate(key, base_out = base_out), run_values$by_state,
                           by = c("balls", "strikes", "base_out"))
    for (col in c("rv_strike", "rv_ball", "rv_foul", "rv_in_play_at_0", "rv_xwoba_slope")) {
      rv[[col]] <- dplyr::coalesce(st[[col]], rv[[col]])
    }
  }
  rv_in_play <- rv$rv_in_play_at_0 + rv$rv_xwoba_slope * pred$xwoba
  pred$swing * (pred$whiff * rv$rv_strike +
                (1 - pred$whiff) * (pred$in_play * rv_in_play + (1 - pred$in_play) * rv$rv_foul)) +
    (1 - pred$swing) * (pred$called_strike * rv$rv_strike + (1 - pred$called_strike) * rv$rv_ball)
}


# ---- Pitcher groups ------------------------------------------------------------
# Every pitcher is in one of 20 fixed groups (by player ID, the lab's formula).
# Group k's models train on every pitcher NOT in group k, and grade group k.
pitcher_fold <- function(pitcher, n_folds = 20) {
  ((pitcher * 7919) %% 1000) %/% ceiling(1000 / n_folds) + 1
}


# ---- Training and saving ------------------------------------------------------

#' Train the production models
#'
#' Trains both grades (stuff and pitching), all five components, once per
#' pitcher group: 20 groups x 2 grades x 5 components = 200 models. Group k's
#' models never see a pitcher in group k, and only they grade him, so every
#' grade from these models is honest, for any season, including the seasons
#' they were trained on. Same settings as the lab's v2 models: fastball
#' comparisons from the season so far, base-out run values, the pitcher rule.
#'
#' Two eras get separate models: "modern" (2020 on) and "early" (2015-2019,
#' without arm angle or spin axis). The models stay on your computer; they
#' aren't shipped with the package.
#'
#' Slow: several hours for the modern era on a laptop. [schedule_weekly_retrain()]
#' runs it overnight once a week during the season.
#'
#' @param era "modern" or "early".
#' @param seasons Training seasons (default: every season of the era that has
#'   a season file).
#' @param season_folder Folders with `statcast_<year>.rds` season files,
#'   searched in order (e.g. your data home's `statcast/`, then the lab's `data/`).
#' @param extra_folder The lab's extra Statcast download
#'   (`data_download/statcast_extra`), for the outs and runners of seasons
#'   downloaded before version 0.2.0. NULL to skip.
#' @param n_folds Pitcher groups.
#' @param version Name for this set of models (default: era and date).
#' @param params XGBoost settings plus the pitcher rule.
#' @param keep How many of this era's model sets to keep (oldest are removed).
#' @return The folder the models were saved in, invisibly.
#' @export
train_production_models <- function(era = "modern", seasons = NULL,
                                    season_folder = home_path("statcast"),
                                    extra_folder = NULL, n_folds = 20,
                                    version = paste0(era, "_", format(Sys.Date(), "%Y-%m-%d")),
                                    params = default_params, keep = 2) {
  era <- match.arg(era, c("modern", "early"))
  if (is.null(seasons)) {
    seasons <- era_seasons(era)
    seasons <- seasons[!is.na(vapply(seasons, find_season_file, "", season_folder = season_folder))]
  }
  if (any(era_of(seasons) != era)) stop("All seasons must be in the ", era, " era.", call. = FALSE)
  files <- vapply(seasons, find_season_file, "", season_folder = season_folder)
  if (length(files) == 0 || any(is.na(files))) {
    stop("Missing season files for: ", paste(seasons[is.na(files)], collapse = ", "), call. = FALSE)
  }
  message("Loading ", length(seasons), " seasons...")
  raw <- dplyr::bind_rows(purrr::map(files, function(f) {
    s <- readRDS(f)
    if (!"base_out" %in% names(s)) s$base_out <- NA_character_
    s
  }))
  if (!is.null(extra_folder) && any(is.na(raw$base_out))) raw <- add_base_out(raw, extra_folder)
  message(sprintf("  base-out state known for %.1f%% of pitches", 100 * mean(!is.na(raw$base_out))))
  # Fastball comparisons from the season so far (each season file is rebuilt
  # this way by build_season(), but the lab's season files use whole seasons)
  first_prev <- find_season_file(min(seasons) - 1, season_folder)
  raw <- add_fastball_diffs(raw, if (!is.na(first_prev)) readRDS(first_prev) else NULL)
  data <- prepare_pitches(raw)
  rm(raw)
  data$fold <- pitcher_fold(data$pitcher, n_folds)

  folder <- file.path(gsg_home(), "models", version)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  run_values <- run_value_tables(data)
  features <- feature_sets_for(era)
  log <- list()
  for (fold in seq_len(n_folds)) {
    message("-- pitcher group ", fold, " of ", n_folds)
    train <- data[data$fold != fold, ]
    for (model in names(features)) {
      for (component in names(components)) {
        spec <- components[[component]]
        rows <- spec$rows(train)
        started <- Sys.time()
        booster <- train_component(rows, features[[model]], spec, params, seed = fold)
        xgboost::xgb.save(booster, file.path(folder, model_file(model, component, fold)))
        log[[length(log) + 1]] <- tibble::tibble(
          fold = fold, model = model, component = component, rows = nrow(rows),
          trees = attributes(booster)$early_stop$best_iteration,
          minutes = round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1))
      }
    }
  }
  meta <- list(version = version, era = era, seasons = seasons, n_folds = n_folds,
               trained = Sys.time(), params = params, features = features,
               run_values = run_values, log = dplyr::bind_rows(log),
               xgboost = as.character(utils::packageVersion("xgboost")))
  saveRDS(meta, file.path(folder, "meta.rds"))     # written last: marks the set as complete
  message("Saved to ", folder)
  prune_models(era, keep)
  invisible(folder)
}

model_file <- function(model, component, fold) paste0(model, "__", component, "__group", fold, ".ubj")

# Complete model sets in your data home (newest first), optionally one era
model_sets <- function(era = NULL) {
  dir <- tryCatch(file.path(gsg_home(), "models"), error = function(e) "")
  if (!nzchar(dir) || !dir.exists(dir)) return(tibble::tibble(version = character(), era = character(),
                                                              trained = as.POSIXct(character()), folder = character()))
  v <- list.dirs(dir, recursive = FALSE)
  v <- v[file.exists(file.path(v, "meta.rds"))]
  out <- dplyr::bind_rows(purrr::map(v, function(f) {
    m <- readRDS(file.path(f, "meta.rds"))
    if (is.null(m$n_folds)) return(NULL)      # version 0.1 single models: not used any more
    tibble::tibble(version = m$version, era = m$era, trained = m$trained,
                   seasons = paste(range(m$seasons), collapse = "-"), folder = f)
  }))
  if (nrow(out) == 0) return(out)
  if (!is.null(era)) out <- out[out$era == era, ]
  out[order(out$trained, decreasing = TRUE), ]
}

prune_models <- function(era, keep) {
  sets <- model_sets(era)
  if (nrow(sets) <= keep) return(invisible(NULL))
  for (f in sets$folder[-seq_len(keep)]) {
    message("Removing old models: ", basename(f))
    unlink(f, recursive = TRUE)
  }
  invisible(NULL)
}

#' List the production model sets
#'
#' @return A tibble: version, era, when trained, training seasons, where.
#' @export
model_versions <- function() model_sets()

model_folder <- function(version = NULL, era = "modern") {
  sets <- model_sets()
  if (nrow(sets) == 0) stop("No production models found. Train them with train_production_models().", call. = FALSE)
  if (is.null(version)) {
    sets <- sets[sets$era == era, ]
    if (nrow(sets) == 0) stop("No ", era, "-era models. Train them with train_production_models(\"", era, "\").",
                              call. = FALSE)
    return(sets$folder[1])
  }
  hit <- sets$folder[sets$version == version]
  if (length(hit) == 0) stop("No models called '", version, "'.", call. = FALSE)
  hit[1]
}

# A model set's metadata, with a loader for one pitcher group's ten models
load_models <- function(version = NULL, era = "modern") {
  folder <- model_folder(version, era)
  meta <- readRDS(file.path(folder, "meta.rds"))
  meta$folder <- folder
  meta$group_models <- function(fold) {
    out <- list()
    for (model in names(meta$features)) for (component in names(components)) {
      out[[model]][[component]] <- xgboost::xgb.load(file.path(folder, model_file(model, component, fold)))
    }
    out
  }
  meta
}

# Grade prepared pitches: each pitcher by his own group's models
grade_with <- function(season, models) {
  season$fold <- pitcher_fold(season$pitcher, models$n_folds)
  for (model in names(models$features)) {
    for (component in c(names(components), "xrv")) season[[paste0(model, "_", component)]] <- NA_real_
  }
  for (fold in sort(unique(season$fold))) {
    rows <- which(season$fold == fold)
    boosters <- models$group_models(fold)
    part <- season[rows, ]
    for (model in names(models$features)) {
      d <- make_dmatrix(part, models$features[[model]])
      pred <- purrr::map(boosters[[model]], function(b) stats::predict(b, d))
      for (component in names(components)) season[[paste0(model, "_", component)]][rows] <- pred[[component]]
      season[[paste0(model, "_xrv")]][rows] <- xrv_value(pred, part$balls, part$strikes, models$run_values,
                                                         part$base_out)
    }
  }
  season$fold <- NULL
  season
}
