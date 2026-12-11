# Shared fitting, refitting, and marginal post-estimation helpers for Bayesian
# count models fitted with brms (blood products, tissue biopsy, imaging, weekly
# treatment).
#
# Packages the calling notebook must attach:
# - For fit_brms_imputations(): brms, tidyverse (purrr).
# - For refit_unconverged_brms(): brms, posterior, tidyverse (purrr).
# - For marginal_count_draws(): marginaleffects, tidyverse (dplyr).
# Helper files the calling notebook must source: R/diagnostics.R, R/seeds.R
# (R/seeds.R is required for fit_brms_imputations()).


# Fit a brms model sequentially across completed datasets with distinct
# deterministic per-imputation Stan seeds via analysis_seed().
fit_brms_imputations <- function(formula,
                                 datasets,
                                 family,
                                 prior,
                                 analysis,
                                 step,
                                 mcmc_cfg,
                                 backend = "stanli",
                                 refresh = 0L,
                                 ...) {
  if (!is.list(datasets) || is.data.frame(datasets) || length(datasets) == 0L) {
    stop("`datasets` must be a non-empty list of data frames.")
  }
  if (!all(vapply(datasets, is.data.frame, logical(1)))) {
    stop("Every element of `datasets` must be a data frame.")
  }
  if (!is.list(mcmc_cfg)) {
    stop("`mcmc_cfg` must be a list of MCMC settings (e.g. config$mcmc).")
  }
  required_mcmc <- c("chains", "iterations", "warmup", "cores", "adapt_delta")
  missing_mcmc <- setdiff(required_mcmc, names(mcmc_cfg))
  if (length(missing_mcmc) > 0L) {
    stop(
      "`mcmc_cfg` is missing required field(s): ",
      paste(missing_mcmc, collapse = ", "),
      "."
    )
  }

  imap(unname(datasets), \(data, index) {
    brm(
      formula = formula,
      data = data,
      family = family,
      prior = prior,
      chains = as.integer(mcmc_cfg$chains),
      iter = as.integer(mcmc_cfg$iterations),
      warmup = as.integer(mcmc_cfg$warmup),
      cores = as.integer(mcmc_cfg$cores),
      control = list(adapt_delta = as.numeric(mcmc_cfg$adapt_delta)),
      backend = backend,
      seed = analysis_seed(analysis, step, imputation = index, retry = 0L),
      refresh = as.integer(refresh),
      ...
    )
  })
}


# Refit any unconverged brms fit in `fits` once with more iterations, higher
# adapt_delta, and a deterministic retry seed. `seed` may be a function
# `\(index) analysis_seed(...)`, an integer vector of length `length(fits)`
# (per-imputation retry seeds), or a single integer scalar (legacy fallback
# `seed + 500000L + index`).
refit_unconverged_brms <- function(fits,
                                   seed,
                                   thresholds,
                                   retry_iter = 8000L,
                                   retry_adapt_delta = 0.99,
                                   nuisance_pattern = NULL) {
  if (!is.list(fits) || length(fits) == 0L) {
    stop("`fits` must be a non-empty list of brmsfit objects.")
  }

  retry_iter <- as.integer(retry_iter)
  retry_warmup <- as.integer(retry_iter %/% 2L)

  if (is.function(seed)) {
    retry_seeds <- vapply(
      seq_along(fits),
      \(index) {
        val <- seed(index)
        if (!is.numeric(val) || length(val) != 1L || !is.finite(val) ||
            val < 1 || val != floor(val) || val > .Machine$integer.max) {
          stop("`seed(index)` must return a single positive 32-bit integer.")
        }
        as.integer(val)
      },
      integer(1)
    )
  } else if (is.numeric(seed) && length(seed) > 0L &&
             all(is.finite(seed)) && all(seed == floor(seed))) {
    if (length(seed) == 1L) {
      retry_seeds <- vapply(
        seq_along(fits),
        \(index) {
          val <- as.numeric(seed) + 500000 + index
          if (val > 2147483646) {
            as.integer(((val - 1) %% 2147483646) + 1)
          } else {
            as.integer(val)
          }
        },
        integer(1)
      )
    } else if (length(seed) == length(fits)) {
      if (any(seed < 1 | seed > .Machine$integer.max)) {
        stop("Per-fit `seed` values must be positive 32-bit integers.")
      }
      retry_seeds <- as.integer(seed)
    } else {
      stop("`seed` must be a function, a single integer, or an integer vector of length `length(fits)`.")
    }
  } else {
    stop("`seed` must be a function, a single integer, or an integer vector of length `length(fits)`.")
  }

  map2(fits, retry_seeds, \(fit, retry_seed) {
    diagnostics <- stan_fit_diagnostics(
      fit,
      thresholds = thresholds,
      nuisance_pattern = nuisance_pattern
    )
    if (isTRUE(diagnostics$passed)) {
      return(fit)
    }

    update(
      fit,
      iter = retry_iter,
      warmup = retry_warmup,
      control = list(adapt_delta = retry_adapt_delta),
      seed = retry_seed,
      refresh = 0L
    )
  })
}


# Marginal posterior draws under counterfactual tx = 0 and tx = 1 at a fixed
# exposure `rate_exposure` (e.g. 30 days or 1 week), selecting draws evenly
# across all chains via stratified_draw_indices(). Supplying `draw_ids` keeps
# rate, zi, and mu draws paired for zero-inflated models.
marginal_count_draws <- function(fit,
                                 data,
                                 exposure_col,
                                 rate_exposure,
                                 n_draws = NULL,
                                 dpar = NULL,
                                 draw_ids = NULL) {
  if (!inherits(fit, "brmsfit")) {
    stop("`fit` must be a brmsfit object.")
  }
  if (!is.data.frame(data) || !all(c("tx", exposure_col) %in% names(data))) {
    stop("`data` must contain `tx` and `", exposure_col, "`.")
  }
  if (is.null(draw_ids) && is.null(n_draws)) {
    stop("Supply either `n_draws` or `draw_ids`.")
  }

  fit <- set_modeldata(fit, data)

  counterfactual_data <- bind_rows(
    mutate(data, tx = 0),
    mutate(data, tx = 1)
  )
  counterfactual_data[[exposure_col]] <- rate_exposure

  prediction <- if (is.null(dpar)) {
    avg_predictions(
      fit,
      newdata = counterfactual_data,
      by = "tx",
      type = "response"
    )
  } else {
    avg_predictions(
      fit,
      newdata = counterfactual_data,
      by = "tx",
      dpar = dpar
    )
  }

  draws_df <- get_draws(prediction) |>
    mutate(drawid = as.integer(as.character(drawid)))

  n_chains <- as.integer(fit$fit@sim$chains)
  n_total <- max(draws_df$drawid)

  if (is.null(draw_ids)) {
    draw_ids <- stratified_draw_indices(
      n_total = n_total,
      n_chains = n_chains,
      n_keep = n_draws
    )
  } else {
    draw_ids <- as.integer(draw_ids)
    if (length(draw_ids) == 0L || anyNA(draw_ids) || anyDuplicated(draw_ids) > 0L ||
        any(draw_ids < 1L | draw_ids > n_total)) {
      stop("`draw_ids` must be unique integers within 1..", n_total, ".")
    }
  }

  out <- draws_df |>
    filter(drawid %in% draw_ids) |>
    select(tx, drawid, draw)

  if (nrow(out) != 2L * length(draw_ids) || any(!is.finite(out$draw))) {
    stop("Marginal count draws are incomplete or contain non-finite values.")
  }

  out
}
