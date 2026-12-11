# Deterministic, collision-free seed derivation for LIQPLAT analyses.
#
# Packages the calling notebook must attach: none (base R only).
#
# Every seed is a positive 32-bit integer in [1, 2147483646], computed from a
# canonical key "(base, analysis, step, imputation, retry)" using exact
# IEEE-754 double arithmetic (all intermediates stay below 2^53). Raising
# `m_main` from 5 to 50 leaves seeds for imputations 1..5 unchanged, and two
# calls that should share draws (e.g. counterfactual tx = 0 vs tx = 1, or
# paired avg_sops / avg_comparisons) simply pass the same key.


# Return a single positive integer seed for (analysis, step, imputation, retry).
analysis_seed <- function(analysis,
                          step = "main",
                          imputation = 1L,
                          retry = 0L,
                          base = 17000L) {
  if (!is.character(analysis) || length(analysis) != 1L || !nzchar(trimws(analysis))) {
    stop("`analysis` must be a single non-empty character string.")
  }
  if (!is.character(step) || length(step) != 1L || !nzchar(trimws(step))) {
    stop("`step` must be a single non-empty character string.")
  }
  for (arg_name in c("imputation", "retry", "base")) {
    val <- get(arg_name)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) ||
        val < 0 || val != floor(val)) {
      stop("`", arg_name, "` must be a single non-negative integer.")
    }
  }

  key <- sprintf(
    "%d|%s|%s|%d|%d",
    as.integer(base),
    trimws(analysis),
    trimws(step),
    as.integer(imputation),
    as.integer(retry)
  )

  # Exact polynomial rolling hash mod M = 2^31 - 1 (Mersenne prime).
  # Max intermediate: (2^31 - 2) * 1000003 + 255 < 2.15e15 < 2^53.
  bytes <- as.numeric(charToRaw(enc2utf8(key)))
  modulus <- 2147483647
  multiplier <- 1000003
  h <- 1
  for (b in bytes) {
    h <- (h * multiplier + b + 1) %% modulus
  }

  # Final mixing pass so nearby keys (e.g. imputation = 1 vs 2) spread widely.
  for (i in 1:3) {
    h <- (h * multiplier + 31 * i) %% modulus
  }

  if (h == 0) h <- 1
  as.integer(h)
}
