#' Regularizers for Survey Weight Optimization
#'
#' These functions implement different regularization methods:
#' - zero_regularizer: No regularization
#' - entropy_regularizer: Negative entropy regularization
#' - kl_regularizer: KL divergence from prior
#' - sum_squares_regularizer: Sum of squared weights
#'
#' @param w Numeric vector of weights
#' @param lambda Regularization strength
#' @return Vector of regularized weights
#' @name regularizers
#' @keywords internal
NULL

#' @describeIn regularizers No regularization (identity function)
zero_regularizer <- function(w, lambda) {
  w
}

#' @describeIn regularizers Negative entropy regularization
#' @param limit Optional upper bound on weight magnitudes
entropy_regularizer <- function(w, lambda, limit = NULL) {
  if (!is.null(limit) && limit <= 1) {
    rlang::abort(
      "Limit must be greater than 1",
      i = "limit is {limit}",
      class = "regrake_value_error"
    )
  }

  what <- prox_entropy(w, lambda)
  if (!is.null(limit)) {
    what <- pmin(pmax(what, 1 / (limit * length(w))), limit / length(w))
  }
  what
}

#' @describeIn regularizers KL divergence from prior regularization
#' @param prior Numeric vector of prior weights (must sum to 1)
#' @param limit Optional upper bound on weight magnitudes
kl_regularizer <- function(w, lambda, prior, limit = NULL) {
  if (!is.numeric(prior)) {
    rlang::abort("Prior must be numeric", class = "regrake_type_error")
  }
  if (abs(sum(prior) - 1) > 1e-6) {
    rlang::abort("Prior must sum to 1", class = "regrake_value_error")
  }
  entropy_regularizer(w + lambda * log(prior), lambda, limit)
}

#' @describeIn regularizers Least squares regularization
sum_squares_regularizer <- function(w, lambda) {
  w / (1 + 2 * lambda)
}

# Solve u + tau * (log(u) + 1 - log_prior) = x. For large log
# arguments, iterate on the scaled root u directly, avoiding exp overflow.
prox_entropy <- function(x, tau, log_prior = 0) {
  log_arg <- x / tau - 1 + log_prior - log(tau)
  large <- !is.na(log_arg) & log_arg > 500
  out <- x
  out[!large] <- tau * lamW::lambertW0(exp(log_arg[!large]))
  if (any(large)) {
    rhs <- x[large] + tau * (rep_len(log_prior, length(x))[large] - 1)
    u <- rhs - tau * log(tau)
    for (i in seq_len(4L)) {
      u <- u - ((u - rhs) + tau * log(u)) / (1 + tau / u)
    }
    out[large] <- u
  }
  out
}

#' Proximal operator for KL regularizer
#' @param w Input vector
#' @param lam Regularization parameter
#' @param prior Prior weights (default uniform)
#' @param limit Optional upper bound on weight magnitudes
#' @param n_cases Original sample size, when evaluating representative cases
#' @return Updated vector minimizing KL divergence plus proximal term
#' @keywords internal
prox_kl_reg <- function(w, lam, prior = NULL, limit = NULL, n_cases = NULL) {
  if (is.null(n_cases)) n_cases <- length(w)
  if (is.null(prior)) {
    prior <- rep(1 / n_cases, length(w))
  }
  what <- prox_entropy(w, lam, log(prior))
  if (!is.null(limit)) {
    what <- pmin(pmax(what, 1 / (limit * n_cases)), limit / n_cases)
  }
  what
}

#' Proximal operator for equality regularizer
#' @param w Input vector
#' @param lam Regularization parameter
#' @return Original vector (identity operation)
#' @keywords internal
prox_equality_reg <- function(w, lam) {
  w
}

#' Proximal operator for sum squares regularizer
#' @param w Input vector
#' @param lam Regularization parameter
#' @return Updated vector minimizing sum squares plus proximal term
#' @keywords internal
prox_sum_squares_reg <- function(w, lam) {
  w / (1 + 2 * lam)
}

#' Proximal operator for boolean regularizer
#'
#' Selects top-k weights and assigns them equal weight 1/k.
#' All other weights are set to zero. This is used for representative
#' sample selection where exactly k samples should be selected.
#'
#' @param w Input vector of weights
#' @param lam Regularization parameter (unused, kept for interface consistency)
#' @param k Number of samples to select
#' @return Vector with k non-zero entries, each equal to 1/k
#' @keywords internal
prox_boolean_reg <- function(w, lam, k) {
  n <- length(w)
  if (!is.numeric(k) || length(k) != 1 || !is.finite(k) ||
      k < 1 || k > n || k != floor(k)) {
    rlang::abort("k must be a whole number between 1 and the sample size")
  }
  result <- rep(0, n)
  top_k_idx <- order(w, decreasing = TRUE)[1:k]
  result[top_k_idx] <- 1 / k
  result
}
