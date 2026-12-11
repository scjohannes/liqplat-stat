# Discrete-time Aalen-Johansen estimator and Bayesian bootstrap for weekly
# multi-state trajectories, with optional IPTW covariate adjustment.
#
# Packages the calling notebook must attach: survival, tidyverse (dplyr,
# purrr, tibble, tidyr).


# Prepare pre-indexed transition tables for fast repeated evaluation of the
# discrete-time Aalen-Johansen estimator over weeks 1..horizon.
# `transitions` must contain `id`, `week` (1..horizon), `prev`, and `state`,
# with consecutive weekly rows starting at week 1 (all entering from `states[1]`)
# and no rows after the absorbing state. `patient_ids` fixes the ordering of
# the patient weight vector.
index_discrete_transitions <- function(transitions,
                                       patient_ids,
                                       states,
                                       horizon,
                                       absorbing = "Dead") {
  week_span <- transitions |>
    summarise(
      min_week = min(week),
      max_week = max(week),
      n_rows = n(),
      .by = id
    )

  stopifnot(
    "Every state in `transitions` must belong to `states`." =
      all(transitions$prev %in% states) && all(transitions$state %in% states),
    "Absorbing state must be in `states`." = absorbing %in% states,
    "Transitions must not start in the absorbing state." =
      all(transitions$prev != absorbing),
    "Week-1 transitions must start from `states[1]`." =
      all(transitions$prev[transitions$week == 1L] == states[1L]),
    "Transitions must start at week 1 without gaps." =
      all(week_span$min_week == 1L & week_span$max_week == week_span$n_rows),
    "Every transition id must appear in `patient_ids`." =
      all(transitions$id %in% patient_ids),
    "Duplicate (id, week) rows in transitions." =
      !anyDuplicated(transitions[c("id", "week")])
  )

  k <- length(states)
  living_idx <- which(states != absorbing)
  pat_idx <- match(transitions$id, patient_ids)
  from_idx <- match(transitions$prev, states)
  to_idx <- match(transitions$state, states)

  by_week <- vector("list", horizon)
  for (t in seq_len(horizon)) {
    in_week <- which(transitions$week == t)
    from_list <- vector("list", k)
    for (i in living_idx) {
      in_from <- in_week[from_idx[in_week] == i]
      if (length(in_from) == 0L) next
      to_list <- vector("list", k)
      for (j in seq_len(k)) {
        in_cell <- in_from[to_idx[in_from] == j]
        if (length(in_cell) > 0L) {
          to_list[[j]] <- pat_idx[in_cell]
        }
      }
      from_list[[i]] <- list(
        at_risk = pat_idx[in_from],
        to = to_list
      )
    }
    by_week[[t]] <- from_list
  }

  list(
    by_week = by_week,
    states = states,
    living_idx = living_idx,
    k = k,
    horizon = as.integer(horizon)
  )
}


# Weighted discrete-time Aalen-Johansen state occupancy probabilities over
# weeks 1..horizon. Returns a horizon x length(states) matrix whose rows sum
# to 1; column sums are the restricted mean times in state (in weeks).
discrete_aalen_johansen <- function(indexed, weights, initial_state = 1L) {
  k <- indexed$k
  horizon <- indexed$horizon
  p <- numeric(k)
  p[initial_state] <- 1
  sops <- matrix(0, nrow = horizon, ncol = k)
  colnames(sops) <- indexed$states

  for (t in seq_len(horizon)) {
    from_list <- indexed$by_week[[t]]
    tmat <- diag(k)
    for (i in indexed$living_idx) {
      entry <- from_list[[i]]
      if (is.null(entry)) next
      denom <- sum(weights[entry$at_risk])
      if (denom > 0) {
        tmat[i, ] <- 0
        for (j in seq_len(k)) {
          idx <- entry$to[[j]]
          if (!is.null(idx)) {
            tmat[i, j] <- sum(weights[idx]) / denom
          }
        }
      }
    }
    p <- as.vector(p %*% tmat)
    sops[t, ] <- p
  }

  sops
}


# Reference Aalen-Johansen via survival::survfit() on the same weekly
# transitions, used to verify discrete_aalen_johansen().
survfit_aalen_johansen <- function(transitions,
                                   patient_ids,
                                   weights,
                                   states,
                                   horizon) {
  intervals <- transitions |>
    filter(week <= horizon) |>
    arrange(id, week) |>
    group_by(id) |>
    group_modify(\(df, key) {
      change <- df$state != df$prev
      last_row <- seq_len(nrow(df)) == nrow(df)
      keep <- which(change | last_row)
      tstart <- c(0, df$week[head(keep, -1L)])
      tstop <- df$week[keep]
      event <- if_else(change[keep], as.character(df$state[keep]), "censor")
      tibble(
        tstart = tstart,
        tstop = tstop,
        event = factor(event, levels = c("censor", states)),
        istate = factor(df$prev[keep], levels = states)
      )
    }) |>
    ungroup() |>
    mutate(weight = weights[match(id, patient_ids)])

  fit <- survfit(
    Surv(tstart, tstop, event) ~ 1,
    data = intervals,
    id = id,
    istate = istate,
    weights = weight
  )
  pstate <- summary(fit, times = seq_len(horizon), extend = TRUE)$pstate
  out <- matrix(0, nrow = horizon, ncol = length(states), dimnames = list(NULL, states))
  present <- intersect(states, colnames(pstate))
  out[, present] <- pstate[, present, drop = FALSE]
  out
}


# Fit a weighted logistic propensity score on design matrix `x_mat` and return
# the combined weights `w * (tx / e_hat + (1 - tx) / (1 - e_hat))`. Only the
# expected non-integer-successes warning from continuous Dirichlet weights is
# muted; separation or rank deficiency stops execution.
iptw_weights <- function(x_mat, tx, w) {
  fit <- withCallingHandlers(
    glm.fit(x = x_mat, y = tx, weights = w * length(tx), family = binomial()),
    warning = \(cond) {
      if (grepl("non-integer #successes", conditionMessage(cond), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  e_hat <- fit$fitted.values
  stopifnot(
    "Propensity-score fit failed to converge." = isTRUE(fit$converged),
    "Propensity-score design matrix is rank-deficient." = fit$rank == ncol(x_mat),
    "Propensity scores hit positivity bounds." =
      all(is.finite(e_hat) & e_hat > 1e-6 & e_hat < 1 - 1e-6)
  )
  list(
    propensity = e_hat,
    weights = w * if_else(tx == 1, 1 / e_hat, 1 / (1 - e_hat))
  )
}


# Bayesian bootstrap (Dirichlet(1, ..., 1) patient weights) for the two-arm
# discrete-time Aalen-Johansen estimator. When `ps_formula` is provided (e.g.
# `~ age + gender + stage_binary + ecog_binary_imp`), inverse-probability
# treatment weights are re-estimated inside every bootstrap draw to recover
# RCT covariate-adjustment precision without modelling the outcome trajectory.
bayesian_bootstrap_aalen_johansen <- function(transitions,
                                              patients,
                                              states,
                                              horizon,
                                              treated_states,
                                              ps_formula = NULL,
                                              n_draws = 4000L,
                                              seed = 1L,
                                              absorbing = "Dead") {
  stopifnot(
    "patients must have unique id and binary tx." =
      !anyDuplicated(patients$id) && all(patients$tx %in% c(0, 1)),
    "treated_states must be a subset of states." =
      all(treated_states %in% states)
  )

  k <- length(states)
  living_states <- setdiff(states, absorbing)
  living_idx <- match(living_states, states)
  treated_idx <- match(treated_states, states)
  n_patients <- nrow(patients)
  tx <- as.numeric(patients$tx)

  x_mat <- if (!is.null(ps_formula)) {
    mm <- model.matrix(ps_formula, data = patients)
    stopifnot(
      "Propensity-score covariates contain missing values." =
        nrow(mm) == n_patients && !anyNA(mm)
    )
    mm
  }

  arm_ids <- list(
    `0` = patients$id[tx == 0],
    `1` = patients$id[tx == 1]
  )
  arm_idx <- list(
    `0` = which(tx == 0),
    `1` = which(tx == 1)
  )
  arm_trans <- list(
    `0` = transitions |> filter(id %in% arm_ids$`0`, week <= horizon),
    `1` = transitions |> filter(id %in% arm_ids$`1`, week <= horizon)
  )
  indexed <- list(
    `0` = index_discrete_transitions(arm_trans$`0`, arm_ids$`0`, states, horizon, absorbing),
    `1` = index_discrete_transitions(arm_trans$`1`, arm_ids$`1`, states, horizon, absorbing)
  )

  # Point estimates and cross-check against survival::survfit().
  equal_w <- rep(1 / n_patients, n_patients)
  weight_diagnostics <- NULL
  point_w <- if (is.null(x_mat)) {
    equal_w
  } else {
    ps_point <- iptw_weights(x_mat, tx, equal_w)
    cov_cols <- colnames(x_mat)[colnames(x_mat) != "(Intercept)"]
    balance <- map(cov_cols, \(col) {
      v <- x_mat[, col]
      m1_u <- mean(v[tx == 1])
      m0_u <- mean(v[tx == 0])
      s_pool <- sqrt(0.5 * (var(v[tx == 1]) + var(v[tx == 0])))
      w1 <- ps_point$weights[tx == 1]
      w0 <- ps_point$weights[tx == 0]
      m1_w <- sum(w1 * v[tx == 1]) / sum(w1)
      m0_w <- sum(w0 * v[tx == 0]) / sum(w0)
      tibble(
        covariate = col,
        ctdna_unweighted = m1_u,
        usual_care_unweighted = m0_u,
        smd_unweighted = (m1_u - m0_u) / s_pool,
        ctdna_weighted = m1_w,
        usual_care_weighted = m0_w,
        smd_weighted = (m1_w - m0_w) / s_pool
      )
    }) |>
      list_rbind()
    ess <- tibble(tx = c(1, 0)) |>
      mutate(
        n = map_int(tx, \(a) sum(patients$tx == a)),
        ess = map_dbl(tx, \(a) {
          wa <- ps_point$weights[patients$tx == a]
          sum(wa)^2 / sum(wa^2)
        }),
        min_ps = map_dbl(tx, \(a) min(ps_point$propensity[patients$tx == a])),
        max_ps = map_dbl(tx, \(a) max(ps_point$propensity[patients$tx == a]))
      )
    weight_diagnostics <- list(balance = balance, ess = ess)
    ps_point$weights
  }

  point_0 <- discrete_aalen_johansen(indexed$`0`, point_w[arm_idx$`0`])
  point_1 <- discrete_aalen_johansen(indexed$`1`, point_w[arm_idx$`1`])
  ref_0 <- survfit_aalen_johansen(arm_trans$`0`, arm_ids$`0`, point_w[arm_idx$`0`], states, horizon)
  ref_1 <- survfit_aalen_johansen(arm_trans$`1`, arm_ids$`1`, point_w[arm_idx$`1`], states, horizon)

  max_diff <- max(abs(point_0 - ref_0), abs(point_1 - ref_1))
  stopifnot("Discrete AJ disagrees with survival::survfit()." = max_diff < 1e-12)

  # Bayesian bootstrap draws (joint Dirichlet(1,...,1) over all patients).
  set.seed(seed)
  sop_0 <- array(0, dim = c(n_draws, horizon, k), dimnames = list(NULL, NULL, states))
  sop_1 <- array(0, dim = c(n_draws, horizon, k), dimnames = list(NULL, NULL, states))

  for (d in seq_len(n_draws)) {
    w <- rexp(n_patients)
    w <- w / sum(w)
    w_use <- if (is.null(x_mat)) w else iptw_weights(x_mat, tx, w)$weights
    sop_0[d, , ] <- discrete_aalen_johansen(indexed$`0`, w_use[arm_idx$`0`])
    sop_1[d, , ] <- discrete_aalen_johansen(indexed$`1`, w_use[arm_idx$`1`])
  }

  stopifnot(
    "Bootstrap SOPs must sum to 1." =
      max(abs(apply(sop_0, c(1, 2), sum) - 1)) < 1e-12 &&
      max(abs(apply(sop_1, c(1, 2), sum) - 1)) < 1e-12
  )

  # Weekly SOP summaries (by group and ctDNA - Usual care difference).
  summarise_sop_array <- function(arr, point_mat, group_label) {
    expand_grid(week = seq_len(horizon), state = states) |>
      mutate(
        state_idx = match(state, states),
        point = map2_dbl(week, state_idx, \(w, s) point_mat[w, s]),
        median = map2_dbl(week, state_idx, \(w, s) median(arr[, w, s])),
        lower_66 = map2_dbl(week, state_idx, \(w, s) quantile(arr[, w, s], 0.17, names = FALSE)),
        upper_66 = map2_dbl(week, state_idx, \(w, s) quantile(arr[, w, s], 0.83, names = FALSE)),
        lower_95 = map2_dbl(week, state_idx, \(w, s) quantile(arr[, w, s], 0.025, names = FALSE)),
        upper_95 = map2_dbl(week, state_idx, \(w, s) quantile(arr[, w, s], 0.975, names = FALSE)),
        group = group_label
      ) |>
      select(-state_idx)
  }

  sop_summary <- bind_rows(
    summarise_sop_array(sop_1, point_1, "ctDNA"),
    summarise_sop_array(sop_0, point_0, "Usual care"),
    summarise_sop_array(sop_1 - sop_0, point_1 - point_0, "Difference")
  ) |>
    mutate(
      state = factor(state, levels = states),
      group = factor(group, levels = c("ctDNA", "Usual care", "Difference"))
    )

  # Draw-level RMTS (sum of weekly SOPs) and derived summaries.
  rmts_0 <- apply(sop_0, c(1, 3), sum)
  rmts_1 <- apply(sop_1, c(1, 3), sum)

  rmst_0 <- rowSums(rmts_0[, living_idx, drop = FALSE])
  rmst_1 <- rowSums(rmts_1[, living_idx, drop = FALSE])
  stopifnot("RMST must be positive in every draw." = all(rmst_0 > 0) && all(rmst_1 > 0))
  trt_0 <- rowSums(rmts_0[, treated_idx, drop = FALSE])
  trt_1 <- rowSums(rmts_1[, treated_idx, drop = FALSE])
  frac_0 <- trt_0 / rmst_0
  frac_1 <- trt_1 / rmst_1

  state_draws <- map(states, \(st) {
    tibble(
      draw = seq_len(n_draws),
      quantity = st,
      ctdna = rmts_1[, st],
      usual_care = rmts_0[, st],
      difference = rmts_1[, st] - rmts_0[, st]
    )
  }) |>
    list_rbind()

  derived_draws <- bind_rows(
    tibble(
      draw = seq_len(n_draws),
      quantity = "RMST (alive weeks)",
      ctdna = rmst_1,
      usual_care = rmst_0,
      difference = rmst_1 - rmst_0
    ),
    if (length(treated_states) > 1L) {
      tibble(
        draw = seq_len(n_draws),
        quantity = "Total treated weeks",
        ctdna = trt_1,
        usual_care = trt_0,
        difference = trt_1 - trt_0
      )
    },
    tibble(
      draw = seq_len(n_draws),
      quantity = "While-alive treated fraction",
      ctdna = frac_1,
      usual_care = frac_0,
      difference = frac_1 - frac_0
    )
  )

  rmts_draws <- bind_rows(state_draws, derived_draws)

  rmts_summary <- rmts_draws |>
    summarise(
      ctdna_median = median(ctdna),
      ctdna_lower_95 = quantile(ctdna, 0.025, names = FALSE),
      ctdna_upper_95 = quantile(ctdna, 0.975, names = FALSE),
      usual_care_median = median(usual_care),
      usual_care_lower_95 = quantile(usual_care, 0.025, names = FALSE),
      usual_care_upper_95 = quantile(usual_care, 0.975, names = FALSE),
      diff_median = median(difference),
      diff_sd = sd(difference),
      diff_lower_66 = quantile(difference, 0.17, names = FALSE),
      diff_upper_66 = quantile(difference, 0.83, names = FALSE),
      diff_lower_95 = quantile(difference, 0.025, names = FALSE),
      diff_upper_95 = quantile(difference, 0.975, names = FALSE),
      prob_diff_positive = mean(difference > 0),
      prob_diff_negative = mean(difference < 0),
      .by = quantity
    )

  list(
    sop_summary = sop_summary,
    rmts_draws = rmts_draws,
    rmts_summary = rmts_summary,
    survfit_max_diff = max_diff,
    weight_diagnostics = weight_diagnostics
  )
}
