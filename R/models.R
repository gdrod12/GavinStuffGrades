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

strike_descriptions <- c("called_strike", "swinging_strike", "swinging_strike_blocked")
ball_descriptions   <- c("ball", "blocked_ball")
foul_descriptions   <- c("foul", "foul_tip")

# Average run value of a strike, ball and foul in each count, and how a ball
# in play's run value rises with xwOBA. Learned from the training seasons.
run_value_tables <- function(df) {
  by_count <- df |>
    dplyr::mutate(event = dplyr::case_when(
      .data$description %in% strike_descriptions ~ "strike",
      .data$description %in% ball_descriptions   ~ "ball",
      .data$description %in% foul_descriptions   ~ "foul")) |>
    dplyr::filter(!is.na(.data$event), !is.na(.data$delta_run_exp)) |>
    dplyr::summarise(rv = mean(.data$delta_run_exp), .by = c("balls", "strikes", "event")) |>
    tidyr::pivot_wider(names_from = "event", values_from = "rv", names_prefix = "rv_")
  in_play <- dplyr::filter(df, .data$in_play == 1, !is.na(.data$xwoba), !is.na(.data$delta_run_exp))
  fit <- stats::lm(delta_run_exp ~ xwoba + factor(paste(balls, strikes)), data = in_play)
  by_count$rv_in_play_at_0 <- stats::predict(
    fit, newdata = tibble::tibble(xwoba = 0, balls = by_count$balls, strikes = by_count$strikes))
  list(by_count = by_count, xwoba_slope = unname(stats::coef(fit)[["xwoba"]]))
}

# Expected run value of each pitch from its five predictions and its count
xrv_value <- function(pred, balls, strikes, run_values) {
  rv <- dplyr::left_join(tibble::tibble(balls = balls, strikes = strikes),
                         run_values$by_count, by = c("balls", "strikes"))
  rv_in_play <- rv$rv_in_play_at_0 + run_values$xwoba_slope * pred$xwoba
  pred$swing * (pred$whiff * rv$rv_strike +
                (1 - pred$whiff) * (pred$in_play * rv_in_play + (1 - pred$in_play) * rv$rv_foul)) +
    (1 - pred$swing) * (pred$called_strike * rv$rv_strike + (1 - pred$called_strike) * rv$rv_ball)
}


# ---- Saving and loading models ---------------------------------------------------

#' Train the production models
#'
#' Trains both grades (stuff and pitching), all five components each, on every
#' pitch of the given seasons, with the pitcher rule. These frozen models grade
#' NEW pitches (seasons after `seasons`). They have seen every pitcher in
#' `seasons`, so never use them to grade those seasons; that's what the
#' out-of-fold history from [import_lab_history()] is for.
#'
#' Takes roughly 10 to 30 minutes per grade on a laptop with 2020-2026.
#'
#' @param seasons Training seasons.
#' @param season_folder Folder with `statcast_<year>.rds` season files
#'   (the lab's `data/` folder works).
#' @param version Name for this set of models.
#' @param params XGBoost settings plus the pitcher rule.
#' @return The folder the models were saved in, invisibly.
#' @export
train_production_models <- function(seasons = 2020:2026,
                                    season_folder = home_path("statcast"),
                                    version = paste0("v", max(seasons) + 1),
                                    params = default_params) {
  files <- file.path(season_folder, paste0("statcast_", seasons, ".rds"))
  if (any(!file.exists(files))) stop("Missing season files: ", paste(files[!file.exists(files)], collapse = ", "))
  message("Loading ", length(seasons), " seasons...")
  data <- dplyr::bind_rows(purrr::map(files, function(f) prepare_pitches(readRDS(f))))

  folder <- file.path(gsg_home(), "models", version)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  run_values <- run_value_tables(data)
  log <- list()
  for (model in names(feature_sets)) {
    features <- feature_sets[[model]]
    for (component in names(components)) {
      spec <- components[[component]]
      rows <- spec$rows(data)
      message(sprintf("  %-9s %-14s %s pitches", model, component, format(nrow(rows), big.mark = ",")))
      started <- Sys.time()
      booster <- train_component(rows, features, spec, params)
      xgboost::xgb.save(booster, file.path(folder, paste0(model, "__", component, ".ubj")))
      log[[length(log) + 1]] <- tibble::tibble(
        model = model, component = component, rows = nrow(rows),
        trees = attributes(booster)$early_stop$best_iteration,
        minutes = round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1))
    }
  }
  meta <- list(version = version, seasons = seasons, trained = Sys.time(),
               params = params, features = feature_sets, run_values = run_values,
               log = dplyr::bind_rows(log),
               xgboost = as.character(utils::packageVersion("xgboost")))
  saveRDS(meta, file.path(folder, "meta.rds"))
  message("Saved to ", folder)
  invisible(folder)
}

# Where a version's models are: your home first, then the ones shipped with the package
model_folder <- function(version = NULL) {
  shipped <- system.file("models", package = "GavinStuffGrades")
  local   <- tryCatch(file.path(gsg_home(), "models"), error = function(e) "")
  candidates <- c(local, shipped)
  candidates <- candidates[nzchar(candidates) & dir.exists(candidates)]
  versions <- unlist(lapply(candidates, function(dir) {
    v <- list.dirs(dir, recursive = FALSE)
    v[file.exists(file.path(v, "meta.rds"))]
  }))
  if (length(versions) == 0) {
    stop("No production models found. Train them with train_production_models().", call. = FALSE)
  }
  if (is.null(version)) {
    # newest version (by the last season it was trained on)
    last <- vapply(versions, function(v) max(readRDS(file.path(v, "meta.rds"))$seasons), numeric(1))
    return(versions[which.max(last)])
  }
  hit <- versions[basename(versions) == version]
  if (length(hit) == 0) stop("No models called '", version, "'.", call. = FALSE)
  hit[1]
}

#' List the production model versions available
#'
#' @return A tibble: version, training seasons, when trained, where.
#' @export
model_versions <- function() {
  shipped <- system.file("models", package = "GavinStuffGrades")
  local   <- tryCatch(file.path(gsg_home(), "models"), error = function(e) "")
  dirs <- c(local, shipped)
  dirs <- dirs[nzchar(dirs) & dir.exists(dirs)]
  out <- purrr::map(dirs, function(d) {
    v <- list.dirs(d, recursive = FALSE)
    v <- v[file.exists(file.path(v, "meta.rds"))]
    purrr::map(v, function(f) {
      m <- readRDS(file.path(f, "meta.rds"))
      tibble::tibble(version = m$version, seasons = paste(range(m$seasons), collapse = "-"),
                     trained = m$trained, folder = f)
    })
  })
  dplyr::bind_rows(unlist(out, recursive = FALSE))
}

load_models <- function(version = NULL) {
  folder <- model_folder(version)
  meta <- readRDS(file.path(folder, "meta.rds"))
  boosters <- list()
  for (model in names(meta$features)) {
    for (component in names(components)) {
      boosters[[model]][[component]] <- xgboost::xgb.load(file.path(folder, paste0(model, "__", component, ".ubj")))
    }
  }
  c(meta, list(boosters = boosters, folder = folder))
}
