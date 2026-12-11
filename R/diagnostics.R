# Shared MCMC convergence, draw-stratification, and Monte Carlo precision
# diagnostics for Stan fits (rstanarm, brms, and chain-stacked draws).
#
# Packages the calling notebook must attach: posterior (plus rstanarm or brms
# for the corresponding fit objects).


# Select `n_keep` draw indices evenly across all `n_chains` chains, assuming
# chain-contiguous draw ordering (as in brms, rstanarm, and rmsb). Returns all
# indices 1..n_total when n_keep >= n_total.
stratified_draw_indices <- function(n_total, n_chains, n_keep) {
  if (length(n_total) != 1L || !is.numeric(n_total) || !is.finite(n_total) ||
      n_total < 1 || n_total != floor(n_total)) {
    stop("`n_total` must be a single positive integer.")
  }
  if (length(n_chains) != 1L || !is.numeric(n_chains) || !is.finite(n_chains) ||
      n_chains < 1 || n_chains != floor(n_chains)) {
    stop("`n_chains` must be a single positive integer.")
  }
  if (length(n_keep) != 1L || !is.numeric(n_keep) || !is.finite(n_keep) ||
      n_keep < 1 || n_keep != floor(n_keep)) {
    stop("`n_keep` must be a single positive integer.")
  }

  n_total <- as.integer(n_total)
  n_chains <- as.integer(n_chains)
  n_keep <- as.integer(n_keep)

  if (n_total %% n_chains != 0L) {
    stop("`n_total` must be divisible by `n_chains`.")
  }
  if (n_keep >= n_total) {
    return(seq_len(n_total))
  }

  per_chain <- n_total %/% n_chains
  base_keep <- n_keep %/% n_chains
  remainder <- n_keep %% n_chains

  indices <- vector("list", n_chains)
  for (chain in seq_len(n_chains)) {
    keep_chain <- base_keep + as.integer(chain <= remainder)
    if (keep_chain == 0L) next
    offset <- (chain - 1L) * per_chain
    in_chain <- as.integer(round(seq(1, per_chain, length.out = keep_chain)))
    indices[[chain]] <- offset + in_chain
  }

  out <- unlist(indices, use.names = FALSE)
  if (length(out) != n_keep || anyDuplicated(out) > 0L) {
    stop("Failed to construct unique chain-stratified draw indices.")
  }
  out
}


# Convergence and sampler diagnostics for a brmsfit or rstanarm stanreg/stansurv
# model, checked against `thresholds` (e.g. config$diagnostics). Parameters
# matching `nuisance_pattern` are tracked separately and gated by
# `max_nuisance_rhat`; all non-nuisance parameters must have finite R-hat and
# bulk/tail ESS meeting the strict thresholds.
stan_fit_diagnostics <- function(fit,
                                 thresholds = NULL,
                                 nuisance_pattern = NULL,
                                 expected_chains = NULL) {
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

  if (inherits(fit, "brmsfit")) {
    stanfit <- fit$fit
    draws_array <- as_draws_array(fit)
    # Ordinal cumulative() models include a fixed constant disc = 1.
    if ("disc" %in% variables(draws_array)) {
      disc_values <- as.numeric(subset_draws(draws_array, variable = "disc"))
      if (length(disc_values) > 0L && all(disc_values == 1)) {
        keep_vars <- setdiff(variables(draws_array), "disc")
        draws_array <- subset_draws(draws_array, variable = keep_vars)
      }
    }
  } else if (inherits(fit, c("stanreg", "stansurv"))) {
    stanfit <- fit$stanfit
    draws_array <- as_draws_array(fit)
  } else {
    stop("`fit` must be a brmsfit or rstanarm stanreg/stansurv object.")
  }

  draw_summary <- as.data.frame(
    summarise_draws(draws_array, "rhat", "ess_bulk", "ess_tail")
  )

  is_nuisance <- if (!is.null(nuisance_pattern) && nzchar(nuisance_pattern)) {
    grepl(nuisance_pattern, draw_summary$variable)
  } else {
    rep(FALSE, nrow(draw_summary))
  }

  fixed_summary <- draw_summary[!is_nuisance, , drop = FALSE]
  nuisance_summary <- draw_summary[is_nuisance, , drop = FALSE]

  fixed_all_finite <- nrow(fixed_summary) > 0L &&
    all(is.finite(fixed_summary$rhat)) &&
    all(is.finite(fixed_summary$ess_bulk)) &&
    all(is.finite(fixed_summary$ess_tail))

  max_rhat <- if (nrow(fixed_summary) > 0L) max(fixed_summary$rhat) else NA_real_
  min_ess_bulk <- if (nrow(fixed_summary) > 0L) min(fixed_summary$ess_bulk) else NA_real_
  min_ess_tail <- if (nrow(fixed_summary) > 0L) min(fixed_summary$ess_tail) else NA_real_

  if (nrow(nuisance_summary) > 0L) {
    nuisance_max_rhat <- max(nuisance_summary$rhat)
    nuisance_min_ess_bulk <- min(nuisance_summary$ess_bulk)
    nuisance_ok <- all(is.finite(nuisance_summary$rhat)) &&
      nuisance_max_rhat <= as.numeric(thresholds$max_nuisance_rhat)
  } else {
    nuisance_max_rhat <- NA_real_
    nuisance_min_ess_bulk <- NA_real_
    nuisance_ok <- TRUE
  }

  if (!is.null(expected_chains)) {
    if (length(expected_chains) != 1L || !is.numeric(expected_chains) ||
        !is.finite(expected_chains) || expected_chains < 1 ||
        expected_chains != floor(expected_chains)) {
      stop("`expected_chains` must be a single positive integer.")
    }
    expected_chains <- as.integer(expected_chains)
  }

  sampler <- rstan::get_sampler_params(stanfit, inc_warmup = FALSE)
  if (!is.list(sampler) || length(sampler) == 0L) {
    stop("Could not extract sampler diagnostics from the Stan fit.")
  }

  max_treedepth <- NULL
  if (length(stanfit@stan_args) > 0L && is.list(stanfit@stan_args[[1L]]$control)) {
    max_treedepth <- stanfit@stan_args[[1L]]$control$max_treedepth
  }
  if (is.null(max_treedepth) || !is.finite(max_treedepth)) {
    max_treedepth <- 10L
  }
  max_treedepth <- as.integer(max_treedepth)

  bfmi_values <- rstan::get_bfmi(stanfit)

  sim_chains <- as.integer(stanfit@sim$chains)
  if (length(sim_chains) != 1L || is.na(sim_chains) || sim_chains < 1L) {
    sim_chains <- NA_integer_
  }
  draw_chains <- as.integer(dim(draws_array)[2L])
  sampler_chains <- as.integer(length(sampler))
  bfmi_chains <- as.integer(length(bfmi_values))
  stan_args_chains <- as.integer(length(stanfit@stan_args))

  args_chain_ids <- if (stan_args_chains > 0L) {
    ids <- vapply(
      stanfit@stan_args,
      \(arg) {
        if (is.list(arg) && !is.null(arg$chain_id) && is.numeric(arg$chain_id) &&
            length(arg$chain_id) == 1L && is.finite(arg$chain_id)) {
          as.integer(arg$chain_id)
        } else {
          NA_integer_
        }
      },
      integer(1)
    )
    if (all(!is.na(ids) & ids >= 1L)) ids else integer(0)
  } else {
    integer(0)
  }

  meta_ids_raw <- attr(stanfit, "metadata")$metadata$id
  meta_chain_ids <- if (!is.null(meta_ids_raw) && is.numeric(meta_ids_raw) &&
                        length(meta_ids_raw) > 0L && all(is.finite(meta_ids_raw)) &&
                        all(meta_ids_raw >= 1)) {
    as.integer(meta_ids_raw)
  } else {
    integer(0)
  }

  call_chains <- if (is.call(fit$call) && !is.null(fit$call$chains) &&
                     is.numeric(fit$call$chains) && length(fit$call$chains) == 1L &&
                     is.finite(fit$call$chains) && fit$call$chains >= 1 &&
                     fit$call$chains == floor(fit$call$chains)) {
    as.integer(fit$call$chains)
  } else {
    NA_integer_
  }

  requested_chains <- if (!is.null(expected_chains)) {
    expected_chains
  } else {
    candidates <- c(
      sim_chains,
      if (stan_args_chains > 0L) stan_args_chains else NA_integer_,
      call_chains,
      if (length(args_chain_ids) > 0L) max(args_chain_ids) else NA_integer_,
      if (length(meta_chain_ids) > 0L) max(meta_chain_ids) else NA_integer_
    )
    candidates <- candidates[!is.na(candidates) & candidates >= 1L]
    if (length(candidates) > 0L) as.integer(max(candidates)) else NA_integer_
  }

  observed_chains <- as.integer(min(draw_chains, sampler_chains, bfmi_chains))
  dropped_chains <- if (!is.na(requested_chains)) {
    as.integer(requested_chains - observed_chains)
  } else {
    NA_integer_
  }

  chain_ids_ok <- !is.na(requested_chains) &&
    (length(meta_chain_ids) == 0L ||
      (length(meta_chain_ids) == requested_chains &&
        identical(sort(meta_chain_ids), seq_len(requested_chains)))) &&
    (length(args_chain_ids) == 0L ||
      (length(args_chain_ids) == requested_chains &&
        identical(sort(args_chain_ids), seq_len(requested_chains))))

  iterations <- as.integer(stanfit@sim$iter)
  warmup <- as.integer(stanfit@sim$warmup)
  thin <- as.integer(stanfit@sim$thin)
  draws_per_chain_ok <- isTRUE(dim(draws_array)[1L] >= 1L)
  if (length(iterations) == 1L && !is.na(iterations) &&
      length(warmup) == 1L && !is.na(warmup) &&
      length(thin) == 1L && !is.na(thin) &&
      thin >= 1L && warmup >= 0L && iterations > warmup) {
    expected_counts <- unique(as.integer(c(
      floor((iterations - warmup) / thin),
      ceiling((iterations - warmup) / thin)
    )))
    sampler_rows <- vapply(sampler, nrow, integer(1))
    draws_per_chain_ok <- isTRUE(dim(draws_array)[1L] %in% expected_counts) &&
      all(sampler_rows %in% expected_counts)
  }

  chains_ok <- !is.na(requested_chains) &&
    requested_chains >= 2L &&
    !is.na(sim_chains) &&
    sim_chains == requested_chains &&
    draw_chains == requested_chains &&
    sampler_chains == requested_chains &&
    bfmi_chains == requested_chains &&
    observed_chains >= 2L &&
    chain_ids_ok &&
    draws_per_chain_ok

  divergences <- if (isTRUE(sampler_chains == requested_chains)) {
    as.integer(sum(vapply(
      sampler,
      \(chain) sum(chain[, "divergent__"]),
      numeric(1)
    )))
  } else {
    NA_integer_
  }
  treedepth_hits <- if (isTRUE(sampler_chains == requested_chains)) {
    as.integer(sum(vapply(
      sampler,
      \(chain) sum(chain[, "treedepth__"] >= max_treedepth),
      numeric(1)
    )))
  } else {
    NA_integer_
  }

  min_bfmi <- if (isTRUE(bfmi_chains == requested_chains) &&
                  length(bfmi_values) > 0L &&
                  all(is.finite(bfmi_values))) {
    min(bfmi_values)
  } else {
    NA_real_
  }

  passed <- isTRUE(
    chains_ok &&
      fixed_all_finite &&
      max_rhat <= as.numeric(thresholds$max_rhat) &&
      min_ess_bulk >= as.numeric(thresholds$min_ess_bulk) &&
      min_ess_tail >= as.numeric(thresholds$min_ess_tail) &&
      nuisance_ok &&
      is.finite(divergences) &&
      divergences <= as.numeric(thresholds$max_divergent_transitions) &&
      is.finite(treedepth_hits) &&
      treedepth_hits <= as.numeric(thresholds$max_treedepth_exceeded) &&
      is.finite(min_bfmi) &&
      min_bfmi >= as.numeric(thresholds$min_bfmi)
  )

  data.frame(
    iterations = iterations,
    requested_chains = requested_chains,
    observed_chains = observed_chains,
    dropped_chains = dropped_chains,
    max_rhat = max_rhat,
    min_ess_bulk = min_ess_bulk,
    min_ess_tail = min_ess_tail,
    nuisance_max_rhat = nuisance_max_rhat,
    nuisance_min_ess_bulk = nuisance_min_ess_bulk,
    divergences = divergences,
    treedepth_hits = treedepth_hits,
    min_bfmi = min_bfmi,
    passed = passed,
    stringsAsFactors = FALSE
  )
}


# Monte Carlo precision diagnostics for a vector of stacked estimand posterior
# draws. Stops if any draw is missing or non-finite.
estimand_mc_diagnostics <- function(draws) {
  values <- if (is.numeric(draws)) {
    as.numeric(draws)
  } else if (is.matrix(draws) && ncol(draws) == 1L) {
    as.numeric(draws[, 1L])
  } else {
    stop("`draws` must be a numeric vector or one-column matrix.")
  }

  if (length(values) == 0L) {
    stop("`draws` must contain at least one value.")
  }
  if (any(!is.finite(values))) {
    stop("`draws` contains missing or non-finite values.")
  }

  data.frame(
    n_draws = length(values),
    mcse_mean = as.numeric(mcse_mean(values)),
    mcse_median = as.numeric(mcse_median(values)),
    ess_bulk = as.numeric(ess_bulk(values)),
    ess_tail = as.numeric(ess_tail(values)),
    stringsAsFactors = FALSE
  )
}
