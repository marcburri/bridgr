
#' Default moving-block bootstrap block length
#'
#' Returns `ceiling(n_rows^(1/3))` (clamped to `[1, n_rows]`). This is the
#' default used whenever `bootstrap$block_length` is `NULL`. See
#' [mf_model()] for the user-facing description.
#'
#' @keywords internal
#' @noRd
default_bootstrap_block_length <- function(n_rows) {
  max(1L, min(as.integer(n_rows), as.integer(ceiling(n_rows^(1 / 3)))))
}


#' Resolve the effective block length for the full-system block bootstrap
#'
#' Only called from `bootstrap_mf_system()` below, once per fit, to fall back
#' to `default_bootstrap_block_length()` above when
#' `config$bootstrap$block_length` is `NULL`, or clamp a user-supplied value
#' to `[1, n_rows]`.
#'
#' @keywords internal
#' @noRd
resolve_bootstrap_block_length <- function(n_rows, block_length) {
  if (is.null(block_length)) {
    return(default_bootstrap_block_length(n_rows))
  }

  max(1L, min(as.integer(n_rows), as.integer(block_length)))
}


#' Moving-block bootstrap indices
#'
#' Sample `ceiling(n_rows / block_length)` blocks, each starting at an
#' independently drawn random position with wrap-around, and concatenate
#' them up to `n_rows`. This is the stationary / moving-block bootstrap
#' variant rather than a strict single-origin circular block bootstrap.
#'
#' Moving-block bootstrap indices
#'
#' Only called from `resample_mf_inputs()` in `utils-aggregation.R`, once per
#' full-system bootstrap replication, to draw a resampled ordering of target
#' periods. Not called from `bootstrap_mf_system()` below directly — that
#' function calls `resample_mf_inputs()`, which calls this.
#'
#' Sample `ceiling(n_rows / block_length)` blocks, each starting at an
#' independently drawn random position with wrap-around, and concatenate
#' them up to `n_rows`. This is the stationary / moving-block bootstrap
#' variant rather than a strict single-origin circular block bootstrap.
#'
#' @keywords internal
#' @noRd
moving_block_bootstrap_indices <- function(n_rows, block_length) {
  n_blocks <- ceiling(n_rows / block_length)
  starts <- sample.int(n_rows, size = n_blocks, replace = TRUE)

  indices <- unlist(
    lapply(
      starts,
      function(start) {
        ((start - 1L + seq_len(block_length) - 1L) %% n_rows) + 1L
      }
    ),
    use.names = FALSE
  )

  indices[seq_len(n_rows)]
}


#' Pull a model's coefficients into a fixed-length, fixed-name vector
#'
#' Only called from `bootstrap_mf_system()` below, once per bootstrap draw,
#' so coefficient draws stay aligned by name across replications even when a
#' resampled fit happens to drop or reorder a regressor.
#'
#' @keywords internal
#' @noRd
extract_model_coefficients <- function(model, coefficient_names) {
  coefficients <- rep(NA_real_, length(coefficient_names))
  names(coefficients) <- coefficient_names

  model_coefficients <- stats::coef(model)
  matched <- match(names(model_coefficients), coefficient_names)
  coefficients[matched[!is.na(matched)]] <- as.numeric(model_coefficients)

  coefficients
}


#' One simulated forecast path from a fitted target model
#'
#' Only called from `bootstrap_forecast_draws()` below, once per model, via
#' `vapply()`. Thin wrapper around `simulate_target_model_draws()`
#' (`utils-forecast.R`) with `n_paths = 1`.
#'
#' @keywords internal
#' @noRd
predictive_target_model_draw <- function(
  model,
  forecast_set,
  target_name,
  regressor_names,
  target_lags = 0,
  target_history = NULL
) {
  as.numeric(simulate_target_model_draws(
    model,
    forecast_set = forecast_set,
    target_name = target_name,
    regressor_names = regressor_names,
    target_lags = target_lags,
    target_history = target_history,
    n_paths = 1L
  )[1, ])
}


#' One forecast draw per full-system bootstrap model, at a new `xreg`
#'
#' Only called from `forecast.mf_model()` in `forecast.R`, when the caller
#' supplies `xreg` explicitly and the fitted model used
#' `full_system_bootstrap = TRUE`, so prediction intervals can be recomputed
#' against the new regressors using the stored per-draw bootstrap models.
#' Calls `predictive_target_model_draw()` above, once per model.
#'
#' @keywords internal
#' @noRd
bootstrap_forecast_draws <- function(
  models,
  forecast_set,
  target_name,
  regressor_names,
  target_lags = 0,
  target_histories = NULL
) {
  if (length(models) == 0) {
    return(NULL)
  }

  if (is.null(target_histories)) {
    target_histories <- rep(list(NULL), length(models))
  }

  draws <- vapply(
    seq_along(models),
    function(index) {
      predictive_target_model_draw(
        model = models[[index]],
        forecast_set = forecast_set,
        target_name = target_name,
        regressor_names = regressor_names,
        target_lags = target_lags,
        target_history = target_histories[[index]]
      )
    },
    FUN.VALUE = numeric(nrow(forecast_set))
  )

  t(draws)
}


#' Turn a matrix of forecast draws into SE and lower/upper interval matrices
#'
#' Only called from `forecast.mf_model()` in `forecast.R`, regardless of
#' which uncertainty method produced `draws` (residual resampling, full
#' bootstrap, or `NULL` for a point forecast), so the resulting `se`/`lower`/
#' `upper` shape is uniform for downstream printing and plotting.
#'
#' @keywords internal
#' @noRd
bootstrap_interval_matrices <- function(draws, level, horizon) {
  level_names <- paste0(level, "%")
  lower <- matrix(
    NA_real_,
    nrow = horizon,
    ncol = length(level),
    dimnames = list(NULL, level_names)
  )
  upper <- matrix(
    NA_real_,
    nrow = horizon,
    ncol = length(level),
    dimnames = list(NULL, level_names)
  )
  se <- rep(NA_real_, horizon)

  if (is.null(draws) || nrow(draws) < 2) {
    return(list(se = se, lower = lower, upper = upper))
  }

  se <- apply(draws, 2, stats::sd, na.rm = TRUE)
  alpha <- (100 - level) / 200

  for (level_index in seq_along(level)) {
    lower[, level_index] <- apply(
      draws,
      2,
      stats::quantile,
      probs = alpha[[level_index]],
      na.rm = TRUE,
      type = 8
    )
    upper[, level_index] <- apply(
      draws,
      2,
      stats::quantile,
      probs = 1 - alpha[[level_index]],
      na.rm = TRUE,
      type = 8
    )
  }

  list(se = as.numeric(se), lower = lower, upper = upper)
}


#' Run the full-system target-period block bootstrap
#'
#' Only called from `compute_model_uncertainty()` in `mf_model.R`, when
#' `se = TRUE` and `full_system_bootstrap = TRUE`. Refits the entire bridge
#' model (via `resample_mf_inputs()` and `fit_mf_model()`, both in
#' `utils-aggregation.R`/`mf_model.R`) on each resample, in contrast to the
#' cheaper residual-resampling path in `build_prediction_uncertainty()`
#' below, which reuses one fitted model. Calls
#' `resolve_bootstrap_block_length()` above and
#' `extract_model_coefficients()` above.
#'
#' @keywords internal
#' @noRd
bootstrap_mf_system <- function(
  enabled,
  target_tbl,
  indic_tbl,
  target_name,
  target_meta,
  indic_meta,
  target_anchor,
  h,
  frequency_conversions,
  config,
  coefficient_names,
  point_forecast,
  call = rlang::caller_env()
) {
  if (!enabled) {
    return(list(
      enabled = FALSE,
      N = config$bootstrap$N,
      valid_N = 0L,
      block_length = config$bootstrap$block_length,
      coefficient_draws = NULL,
      coefficient_covariance = NULL,
      coefficient_se = NULL,
      prediction_draws = NULL,
      models = NULL,
      target_histories = NULL
    ))
  }

  block_length <- resolve_bootstrap_block_length(
    n_rows = nrow(target_tbl),
    block_length = config$bootstrap$block_length
  )

  prediction_draws <- matrix(
    NA_real_,
    nrow = config$bootstrap$N,
    ncol = length(point_forecast)
  )
  coefficient_draws <- matrix(
    NA_real_,
    nrow = config$bootstrap$N,
    ncol = length(coefficient_names),
    dimnames = list(NULL, coefficient_names)
  )
  models <- vector("list", config$bootstrap$N)
  target_histories <- vector("list", config$bootstrap$N)
  valid <- rep(FALSE, config$bootstrap$N)

  bootstrap_config <- config
  bootstrap_config$se <- FALSE

  for (draw_index in seq_len(config$bootstrap$N)) {
    resampled_inputs <- resample_mf_inputs(
      target_tbl = target_tbl,
      indic_tbl = indic_tbl,
      target_meta = target_meta,
      indic_meta = indic_meta,
      target_anchor = target_anchor,
      h = h,
      frequency_conversions = frequency_conversions,
      block_length = block_length
    )

    draw_fit <- suppressWarnings(try(
      fit_mf_model(
        target_tbl = resampled_inputs$target,
        indic_tbl = resampled_inputs$indic,
        target_name = target_name,
        config = bootstrap_config
      ),
      silent = TRUE
    ))
    if (inherits(draw_fit, "try-error")) {
      next
    }

    draw_forecast <- suppressWarnings(try(
      simulate_target_model_draws(
        model = draw_fit$model,
        forecast_set = draw_fit$forecast_base_set,
        target_name = draw_fit$target_name,
        regressor_names = draw_fit$regressor_names,
        target_lags = draw_fit$target_lags,
        target_history = utils::tail(
          draw_fit$estimation_set[[draw_fit$target_name]],
          max(1L, draw_fit$target_lags)
        ),
        n_paths = 1L
      ),
      silent = TRUE
    ))
    if (
      inherits(draw_forecast, "try-error") ||
        !all(is.finite(draw_forecast))
    ) {
      next
    }

    prediction_draws[draw_index, ] <- as.numeric(draw_forecast[1, ])
    coefficient_draws[draw_index, ] <- extract_model_coefficients(
      model = draw_fit$model,
      coefficient_names = coefficient_names
    )
    models[[draw_index]] <- draw_fit$model
    target_histories[[draw_index]] <- if (draw_fit$target_lags > 0) {
      utils::tail(
        draw_fit$estimation_set[[draw_fit$target_name]],
        draw_fit$target_lags
      )
    } else {
      NULL
    }
    valid[[draw_index]] <- TRUE
  }

  if (!any(valid)) {
    rlang::warn(
      paste(
        "Full-system block bootstrap failed for every resample.",
        "Prediction intervals will be unavailable."
      ),
      call = call
    )
    return(list(
      enabled = FALSE,
      N = config$bootstrap$N,
      valid_N = 0L,
      block_length = block_length,
      coefficient_draws = NULL,
      coefficient_covariance = NULL,
      coefficient_se = NULL,
      prediction_draws = NULL,
      models = NULL,
      target_histories = NULL
    ))
  }

  if (sum(valid) < config$bootstrap$N) {
    rlang::warn(
      paste0(
        "Full-system block bootstrap produced ",
        sum(valid),
        " valid draws out of ",
        config$bootstrap$N,
        "."
      ),
      call = call
    )
  }

  coefficient_draws <- coefficient_draws[valid, , drop = FALSE]
  coefficient_covariance <- if (nrow(coefficient_draws) < 2) {
    matrix(
      NA_real_,
      nrow = length(coefficient_names),
      ncol = length(coefficient_names),
      dimnames = list(coefficient_names, coefficient_names)
    )
  } else {
    stats::cov(coefficient_draws, use = "pairwise.complete.obs")
  }
  coefficient_se <- if (nrow(coefficient_draws) < 2) {
    rep(NA_real_, length(coefficient_names))
  } else {
    apply(coefficient_draws, 2, stats::sd, na.rm = TRUE)
  }
  names(coefficient_se) <- coefficient_names

  list(
    enabled = TRUE,
    N = config$bootstrap$N,
    valid_N = sum(valid),
    block_length = block_length,
    coefficient_draws = coefficient_draws,
    coefficient_covariance = coefficient_covariance,
    coefficient_se = coefficient_se,
    prediction_draws = prediction_draws[valid, , drop = FALSE],
    models = models[valid],
    target_histories = target_histories[valid]
  )
}


#' Assemble prediction-interval metadata from bootstrap or residual draws
#'
#' Only called from `compute_model_uncertainty()` in `mf_model.R`, after
#' `bootstrap_mf_system()` above has already run (if requested). Picks
#' between the full-system bootstrap draws (from `bootstrap_mf_system()`)
#' and freshly simulated residual-resampling draws (via
#' `simulate_target_model_draws()` in `utils-forecast.R`), and normalizes
#' both into the same `list(enabled, method, draws, N)` shape.
#'
#' @keywords internal
#' @noRd
build_prediction_uncertainty <- function(
  enabled,
  model = NULL,
  forecast_set = NULL,
  target_name = NULL,
  regressor_names = NULL,
  target_lags = 0,
  target_history = NULL,
  bootstrap = NULL,
  full_system_bootstrap = FALSE,
  full_bootstrap = NULL
) {
  if (!enabled) {
    return(list(
      enabled = FALSE,
      method = NULL,
      draws = NULL,
      N = 0L
    ))
  }

  if (isTRUE(full_system_bootstrap)) {
    if (
      isTRUE(full_bootstrap$enabled) &&
        !is.null(full_bootstrap$prediction_draws)
    ) {
      return(list(
        enabled = TRUE,
        method = "block_bootstrap",
        draws = full_bootstrap$prediction_draws,
        N = full_bootstrap$valid_N
      ))
    }

    return(list(
      enabled = FALSE,
      method = NULL,
      draws = NULL,
      N = 0L
    ))
  }

  prediction_draws <- suppressWarnings(try(
    simulate_target_model_draws(
      model = model,
      forecast_set = forecast_set,
      target_name = target_name,
      regressor_names = regressor_names,
      target_lags = target_lags,
      target_history = target_history,
      n_paths = bootstrap$N
    ),
    silent = TRUE
  ))

  if (inherits(prediction_draws, "try-error")) {
    rlang::warn(
      paste(
        "Residual-resampling prediction intervals could not be simulated.",
        "Prediction intervals will be unavailable."
      ),
      call = rlang::caller_env()
    )
    return(list(
      enabled = FALSE,
      method = NULL,
      draws = NULL,
      N = 0L
    ))
  }

  if (!is.null(prediction_draws) && nrow(prediction_draws) > 0) {
    return(list(
      enabled = TRUE,
      method = "residual_resampling",
      draws = prediction_draws,
      N = nrow(prediction_draws)
    ))
  }

  list(
    enabled = FALSE,
    method = NULL,
    draws = NULL,
    N = 0L
  )
}
