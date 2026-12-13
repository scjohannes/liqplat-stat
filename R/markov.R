# Convergence diagnostics and chunked time-benefit post-estimation for Bayesian
# Markov models fitted with mostr::mostm(engine = "blrm") (rmsb::blrm() fits,
# cmdstan backend).
#
# Packages the calling notebook must attach: posterior (plus mostr for
# markov_time_benefit_draws()).


# Per-parameter R-hat and bulk/tail ESS plus sampler diagnostics, checked
# against `thresholds` (e.g. config$diagnostics). Extracts both fixed
# parameters (`model$draws`) and, when present, the random-intercept SD
# (`model$omega` / `sigmag`). Fixed parameters and sampler diagnostics must
# meet strict thresholds with all values finite; `sigmag` is included in
# `summary`, reported via `sigmag_max_rhat`/`sigmag_min_ess_bulk`/
# `sigmag_min_ess_tail`, and gated by `max_nuisance_rhat` (default 1.05).
markov_diagnostics <- function(model, thresholds = NULL) {
  defaults <- list(
    max_rhat = 1.01,
    max_nuisance_rhat = 1.05,
    min_ess_bulk = 400,
    min_ess_tail = 400,
    max_divergent_transitions = 0,
    max_treedepth_exceeded = 0,
    min_bfmi = 0.3
  )
  if (is.null(thresholds) || length(thresholds) == 0L) {
    thresholds <- defaults
  } else {
    for (name in names(defaults)) {
      if (is.null(thresholds[[name]])) {
        thresholds[[name]] <- defaults[[name]]
      }
    }
  }

  draws <- model$draws
  if (!is.matrix(draws) && !is.data.frame(draws)) {
    stop("Could not extract posterior draws from the Markov model.")
  }
  draws <- as.matrix(draws)
  if (is.null(colnames(draws)) || any(!nzchar(colnames(draws)))) {
    colnames(draws) <- paste0("param_", seq_len(ncol(draws)))
  }
  fixed_vars <- colnames(draws)

  omega <- model$omega
  omega_vars <- character(0)
  if (!is.null(omega) && length(omega) > 0L) {
    omega <- as.matrix(omega)
    if (nrow(omega) != nrow(draws)) {
      stop("Markov model `omega` draws do not match the number of fixed draws.")
    }
    if (is.null(colnames(omega)) || any(!nzchar(colnames(omega)))) {
      colnames(omega) <- if (ncol(omega) == 1L) {
        "sigmag"
      } else {
        paste0("sigmag[", seq_len(ncol(omega)), "]")
      }
    }
    omega_vars <- colnames(omega)
    combined_draws <- cbind(draws, omega)
  } else {
    combined_draws <- draws
  }

  # rmsb stacks the post-warmup draws of the chains on top of each other
  # (chain 1 first). R-hat and ESS need the chains kept apart, so reshape to
  # an iteration x chain x parameter array. Require every requested chain to
  # be present in both the draws and per-chain sampler diagnostics; a dropped
  # chain fails diagnostics (`passed = FALSE`) rather than crashing so caller
  # retry loops can refit cleanly.
  sampler_diagnostics <- model$diagnostics$diagnostic_summary
  if (!is.list(sampler_diagnostics) || is.null(sampler_diagnostics$num_divergent)) {
    stop("Could not find the sampler diagnostics of the Markov model.")
  }

  requested_chains <- as.integer(model$chains)
  if (length(requested_chains) != 1L || is.na(requested_chains) ||
      requested_chains < 1L) {
    stop("Could not determine the requested number of chains for the Markov model.")
  }

  observed_chains <- as.integer(length(sampler_diagnostics$num_divergent))
  dropped_chains <- as.integer(requested_chains - observed_chains)

  draws_count_ok <- nrow(combined_draws) > 0L &&
    nrow(combined_draws) %% requested_chains == 0L
  if (draws_count_ok && !is.null(model$iter)) {
    iter <- as.numeric(model$iter)
    if (length(iter) != 1L || !is.finite(iter) || iter < 1 || iter != floor(iter)) {
      draws_count_ok <- FALSE
    } else {
      per_chain_draws <- nrow(combined_draws) / requested_chains
      draws_count_ok <- per_chain_draws >= 1 && per_chain_draws <= iter
      if (draws_count_ok && !is.null(model$warmup)) {
        warmup <- as.numeric(model$warmup)
        if (length(warmup) != 1L || !is.finite(warmup) ||
            warmup < 0 || warmup >= iter || warmup != floor(warmup)) {
          draws_count_ok <- FALSE
        } else {
          draws_count_ok <- nrow(combined_draws) == requested_chains * (iter - warmup)
        }
      }
    }
  }

  chains_ok <- observed_chains == requested_chains &&
    observed_chains >= 2L &&
    draws_count_ok

  if (observed_chains == 0L && nrow(combined_draws) == 0L) {
    diagnostics <- data.frame(
      variable = character(0),
      mean = numeric(0),
      median = numeric(0),
      sd = numeric(0),
      mad = numeric(0),
      q5 = numeric(0),
      q95 = numeric(0),
      rhat = numeric(0),
      ess_bulk = numeric(0),
      ess_tail = numeric(0),
      stringsAsFactors = FALSE
    )
  } else {
    if (observed_chains < 1L || nrow(combined_draws) == 0L ||
        nrow(combined_draws) %% observed_chains != 0L) {
      stop("Could not split the Markov model draws into chains.")
    }

    draws_array <- array(
      combined_draws,
      dim = c(
        nrow(combined_draws) / observed_chains,
        observed_chains,
        ncol(combined_draws)
      ),
      dimnames = list(NULL, NULL, colnames(combined_draws))
    )
    diagnostics <- as.data.frame(summarise_draws(as_draws_array(draws_array)))
  }

  fixed_diag <- diagnostics[diagnostics$variable %in% fixed_vars, , drop = FALSE]
  fixed_ok <- nrow(fixed_diag) > 0L &&
    all(is.finite(fixed_diag$rhat)) &&
    all(is.finite(fixed_diag$ess_bulk)) &&
    all(is.finite(fixed_diag$ess_tail)) &&
    all(fixed_diag$rhat <= as.numeric(thresholds$max_rhat)) &&
    all(fixed_diag$ess_bulk >= as.numeric(thresholds$min_ess_bulk)) &&
    all(fixed_diag$ess_tail >= as.numeric(thresholds$min_ess_tail))

  if (length(omega_vars) > 0L) {
    omega_diag <- diagnostics[diagnostics$variable %in% omega_vars, , drop = FALSE]
    sigmag_max_rhat <- if (nrow(omega_diag) > 0L) max(omega_diag$rhat) else NA_real_
    sigmag_min_ess_bulk <- if (nrow(omega_diag) > 0L) min(omega_diag$ess_bulk) else NA_real_
    sigmag_min_ess_tail <- if (nrow(omega_diag) > 0L) min(omega_diag$ess_tail) else NA_real_
    sigmag_ok <- nrow(omega_diag) > 0L &&
      all(is.finite(omega_diag$rhat)) &&
      sigmag_max_rhat <= as.numeric(thresholds$max_nuisance_rhat)
  } else {
    sigmag_max_rhat <- NA_real_
    sigmag_min_ess_bulk <- NA_real_
    sigmag_min_ess_tail <- NA_real_
    sigmag_ok <- TRUE
  }

  # rmsb stores cmdstanr's diagnostic_summary(): a list with one value per
  # chain for num_divergent, num_max_treedepth and ebfmi. All per-chain
  # sampler summaries must be present for every requested chain and finite.
  divergent_vec <- sampler_diagnostics$num_divergent
  treedepth_vec <- sampler_diagnostics$num_max_treedepth
  bfmi_vec <- sampler_diagnostics$ebfmi

  divergent_transitions <- if (length(divergent_vec) == requested_chains &&
                               all(is.finite(divergent_vec))) {
    sum(divergent_vec)
  } else {
    NA_real_
  }
  treedepth_exceeded <- if (length(treedepth_vec) == requested_chains &&
                            all(is.finite(treedepth_vec))) {
    sum(treedepth_vec)
  } else {
    NA_real_
  }
  min_bfmi <- if (length(bfmi_vec) == requested_chains &&
                  all(is.finite(bfmi_vec))) {
    min(bfmi_vec)
  } else {
    NA_real_
  }

  sampler_ok <- is.finite(divergent_transitions) &&
    divergent_transitions <= as.numeric(thresholds$max_divergent_transitions) &&
    is.finite(treedepth_exceeded) &&
    treedepth_exceeded <= as.numeric(thresholds$max_treedepth_exceeded) &&
    is.finite(min_bfmi) &&
    min_bfmi >= as.numeric(thresholds$min_bfmi)

  passed <- isTRUE(chains_ok && fixed_ok && sigmag_ok && sampler_ok)

  list(
    summary = diagnostics,
    requested_chains = requested_chains,
    observed_chains = observed_chains,
    dropped_chains = dropped_chains,
    divergent_transitions = divergent_transitions,
    treedepth_exceeded = treedepth_exceeded,
    min_bfmi = min_bfmi,
    sigmag_max_rhat = sigmag_max_rhat,
    sigmag_min_ess_bulk = sigmag_min_ess_bulk,
    sigmag_min_ess_tail = sigmag_min_ess_tail,
    passed = passed,
    thresholds = thresholds
  )
}


# Stop if markov_diagnostics() did not pass the configured thresholds.
assert_markov_diagnostics <- function(diagnostics) {
  if (!is.list(diagnostics) || !isTRUE(diagnostics$passed)) {
    stop("Markov posterior diagnostics failed the configured thresholds.")
  }
  invisible(diagnostics)
}


# Chunked posterior draws of the marginal ordinal time-benefit estimand for a
# mostr::mostm(engine = "blrm") fit. Mirrors mostr:::avg_sops_blrm() by
# predicting state occupancy probabilities in memory-bounded draw chunks and
# reducing each chunk directly to the patient-averaged time benefit:
#   sum_t [P(Y_cmp(t) < Y_ref(t)) - P(Y_cmp(t) > Y_ref(t))]
# avoiding the full draw x patient x time x state data frame allocated by
# mostr::avg_comparisons(..., estimand = "time_benefit").
markov_time_benefit_draws <- function(model,
                                      variables = list(tx = c(0, 1)),
                                      times,
                                      newdata = NULL,
                                      include_re = TRUE,
                                      n_draws = 100L,
                                      seed = NULL,
                                      chunk_size = NULL) {
  if (!inherits(model, "blrm")) {
    stop("`model` must be a fitted `blrm` Markov model.")
  }
  if (!is.list(variables) || length(variables) != 1L || length(variables[[1L]]) != 2L) {
    stop("`variables` must specify a single two-level contrast, e.g. list(tx = c(0, 1)).")
  }
  if (!is.numeric(times) || length(times) < 1L || any(!is.finite(times))) {
    stop("`times` must be a non-empty numeric vector of finite time points.")
  }

  mostr_ns <- asNamespace("mostr")
  settings <- mostr_ns$resolve_markov_settings(model)
  resolved_vars <- mostr_ns$resolve_comparison_variables(
    variables,
    model = model,
    newdata = newdata,
    fn = "markov_time_benefit_draws()",
    settings = settings
  )
  setup <- mostr_ns$avg_comparison_setup(
    model = model,
    newdata = newdata,
    variables = resolved_vars,
    by = NULL,
    times = times,
    settings = settings,
    include_re = include_re
  )

  var_name <- names(resolved_vars)[[1L]]
  grid_vals <- setup$grid[[var_name]]
  expected_vals <- resolved_vars[[1L]]
  if (setup$n_cf != 2L || nrow(setup$newdata_pred) != 2L * setup$n_each ||
      !identical(as.character(grid_vals), as.character(expected_vals))) {
    stop("Unexpected counterfactual grid layout for time-benefit calculation.")
  }

  draw_indices <- mostr_ns$select_posterior_draws(model, n_draws, seed)
  n_requested <- length(draw_indices)
  n_each <- setup$n_each
  n_times <- length(setup$times)
  n_states <- length(settings$y_levels)
  cells_per_draw <- nrow(setup$newdata_pred) * n_times * n_states

  effective_chunk_size <- chunk_size %||%
    getOption("mostr.blrm_avg_chunk_size") %||%
    mostr_ns$posterior_chunk_size(cells_per_draw, n_requested)
  chunks <- mostr_ns$split_draw_indices(draw_indices, chunk_size = effective_chunk_size)

  gamma_draws <- mostr_ns$cache_blrm_gamma_draws(model, draw_indices, include_re)
  prediction_cache <- if (is.null(settings$p2_var)) {
    cache <- new.env(parent = emptyenv())
    cache$cursor <- 0L
    cache$X <- list()
    cache$Z <- list()
    cache
  } else {
    NULL
  }

  idx_ref <- seq_len(n_each)
  idx_cmp <- n_each + idx_ref
  estimates <- numeric(n_requested)
  cursor <- 1L

  for (chunk in chunks) {
    if (!is.null(prediction_cache)) {
      prediction_cache$cursor <- 0L
    }
    arr <- mostr_ns$predict_markov_sops(
      model = model,
      newdata = setup$newdata_pred,
      times = setup$times,
      settings = settings,
      include_re = include_re,
      n_draws = NULL,
      .draw_indices = chunk,
      .n_draws_total = n_requested,
      .gamma_draws = mostr_ns$subset_cached_draw_matrix(gamma_draws, draw_indices, chunk),
      .prediction_cache = prediction_cache
    )

    nd <- length(chunk)
    m_ref <- matrix(arr[, idx_ref, , , drop = FALSE], nrow = nd * n_each * n_times, ncol = n_states)
    m_cmp <- matrix(arr[, idx_cmp, , , drop = FALSE], nrow = nd * n_each * n_times, ncol = n_states)
    benefit <- mostr_ns$ordinal_pairwise_benefit(m_ref, m_cmp)

    # `arr` stores draws along the first dimension (varying fastest), so each
    # row of `matrix(benefit, nrow = nd)` holds all patient x time values for
    # one posterior draw.
    rows <- cursor:(cursor + nd - 1L)
    estimates[rows] <- rowSums(matrix(benefit, nrow = nd)) / n_each
    cursor <- cursor + nd
  }

  if (any(!is.finite(estimates))) {
    stop("Time-benefit draws contain missing or non-finite values.")
  }

  data.frame(
    draw_id = as.integer(draw_indices),
    estimate = estimates,
    stringsAsFactors = FALSE
  )
}
