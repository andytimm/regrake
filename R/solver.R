#' Project vector onto probability simplex
#'
#' Projects a vector onto the probability simplex using a sort-based algorithm.
#' While algorithms with better theoretical complexity exist (e.g., Blondel
#' 2014, Condat 2016, Dai/Chen 2022), with a decent bit of testing I found this
#' sort-based approach is hard to beat in practice.
#'
#' @param v Numeric vector to project
#' @param z Target sum (default 1)
#' @return Projected vector that sums to z with non-negative elements
#' @keywords internal
projection_simplex <- function(v, z = 1) {
  n <- length(v)
  u <- sort(v, decreasing = TRUE)
  cssv <- cumsum(u)
  rho <- max(which(u > (cssv - z) / (1:n)))
  theta <- (cssv[rho] - z) / rho
  pmax(v - theta, 0)
}

#' Project vector onto bounded probability simplex
#'
#' Projects a vector onto the probability simplex with per-element bounds.
#' Uses a sorting-based algorithm that finds the exact threshold by binary
#' search over breakpoints where elements transition between bounds.
#'
#' @param v Numeric vector to project
#' @param lower Lower bound for each element (scalar or vector)
#' @param upper Upper bound for each element (scalar or vector)
#' @param z Target sum (default 1)
#' @return Projected vector that sums to z with elements in `[lower, upper]`
#' @keywords internal
projection_bounded_simplex <- function(v, lower, upper, z = 1) {
  n <- length(v)

  # Handle scalar bounds
  if (length(lower) == 1) lower <- rep(lower, n)
  if (length(upper) == 1) upper <- rep(upper, n)

  # Feasibility check: sum(lower) <= z <= sum(upper)
  if (sum(lower) > z + 1e-10) {
    rlang::warn(
      c(
        "Weight bounds are infeasible: sum of lower bounds exceeds target sum.",
        i = "Returning best-effort projection with rescaled clipped values."
      ),
      class = "regrake_bounds_infeasible"
    )
    result <- pmax(pmin(rep(z / n, n), upper), lower)
    return(result * z / sum(result))
  }
  if (sum(upper) < z - 1e-10) {
    rlang::warn(
      c(
        "Weight bounds are infeasible: sum of upper bounds below target sum.",
        i = "Returning best-effort projection with rescaled clipped values."
      ),
      class = "regrake_bounds_infeasible"
    )
    result <- pmax(pmin(rep(z / n, n), upper), lower)
    return(result * z / sum(result))
  }

  # Quick check: if simple clipping satisfies sum constraint, we're done
  w_clipped <- pmin(pmax(v, lower), upper)
  if (abs(sum(w_clipped) - z) < 1e-10) {
    return(w_clipped)
  }

  # Sorting-based approach: find threshold theta where sum(clip(v - theta)) = z
  # The function f(theta) = sum(clip(v - theta, lower, upper)) is piecewise linear
  # Breakpoints occur where elements hit their bounds

  # Compute breakpoints: theta values where element i transitions
  theta_upper <- v - upper # element i hits upper bound when theta < this

  theta_lower <- v - lower # element i hits lower bound when theta > this

  # Sort all breakpoints
  breakpoints <- sort(c(theta_lower, theta_upper))

  # Binary search for interval containing solution
  # f(theta) is monotonically decreasing in theta
  left <- 1L

  right <- 2L * n

  while (right - left > 1L) {
    mid <- (left + right) %/% 2L
    s <- sum(pmax(pmin(v - breakpoints[mid], upper), lower))
    if (s > z) {
      left <- mid
    } else {
      right <- mid
    }
  }

  # Exact solution within interval [breakpoints[left], breakpoints[right]]
  # f(theta) is linear here, so we can interpolate
  theta_lo <- breakpoints[left]
  theta_hi <- breakpoints[right]
  s_lo <- sum(pmax(pmin(v - theta_lo, upper), lower))
  s_hi <- sum(pmax(pmin(v - theta_hi, upper), lower))

  # Linear interpolation to find exact theta
  if (abs(s_lo - s_hi) < 1e-15) {
    theta <- theta_lo
  } else {
    theta <- theta_lo + (s_lo - z) * (theta_hi - theta_lo) / (s_lo - s_hi)
  }

  pmax(pmin(v - theta, upper), lower)
}

# Solve (2q I + F'F) w = F' v + b without perturbing the objective.
# Gram matrices can be dense even when F is sparse; only form a small one.
factor_weight_system <- function(F, q = 1) {
  m <- nrow(F)
  n <- ncol(F)
  if (min(m, n) > 512L) {
    Q <- rbind(
      cbind(2 * q * Matrix::Diagonal(n), Matrix::t(F)),
      cbind(F, -Matrix::Diagonal(m))
    )
    # Pivoted sparse LU avoids the fragile indefinite Cholesky solve.
    factor <- Matrix::lu(methods::as(Q, "generalMatrix"))
    return(function(v, b) {
      rhs <- c(b + as.numeric(Matrix::crossprod(F, v)), numeric(m))
      as.numeric(Matrix::solve(factor, rhs))[seq_len(n)]
    })
  }
  if (m <= n) {
    system <- Matrix::tcrossprod(F) + 2 * q * Matrix::Diagonal(nrow(F))
    factor <- Matrix::Cholesky(system, LDL = FALSE)
    function(v, b) {
      half <- b / (2 * q)
      rhs <- v - as.numeric(F %*% half)
      half + as.numeric(Matrix::crossprod(F, Matrix::solve(factor, rhs)))
    }
  } else {
    system <- Matrix::crossprod(F) + 2 * q * Matrix::Diagonal(ncol(F))
    factor <- Matrix::Cholesky(system, LDL = FALSE)
    function(v, b) {
      rhs <- b + as.numeric(Matrix::crossprod(F, v))
      as.numeric(Matrix::solve(factor, rhs))
    }
  }
}

# The two blocks are (f, w_tilde, w_bar), updated first, and w,
# updated second. The two weight blocks are scaled by sqrt(q).
compute_norms_and_epsilons <- function(
  f, w, w_old, w_tilde, w_bar, y, z, u, F, rho, eps_abs, eps_rel,
  Fw = as.numeric(F %*% w), Fw_old = as.numeric(F %*% w_old), q = 1, n_cases = length(w)
) {
  r_norm <- sqrt(sum((f - Fw)^2) + q * (sum((w_tilde - w)^2) + sum((w_bar - w)^2)))
  s_norm <- rho * sqrt(sum((Fw - Fw_old)^2) + 2 * q * sum((w - w_old)^2))
  p <- length(f) + 2 * n_cases
  consensus_norm <- sqrt(sum(Fw^2) + 2 * q * sum(w^2))
  prox_norm <- sqrt(sum(f^2) + q * (sum(w_tilde^2) + sum(w_bar^2)))
  dual_norm <- rho * sqrt(sum(y^2) + q * (sum(z^2) + sum(u^2)))

  list(
    s_norm = s_norm,
    r_norm = r_norm,
    eps_pri = sqrt(p) * eps_abs + eps_rel * max(consensus_norm, prox_norm),
    eps_dual = sqrt(p) * eps_abs + eps_rel * dual_norm
  )
}

#' ADMM solver for regularized survey weighting
#'
#' Implements the ADMM (Alternating Direction Method of Multipliers) algorithm for
#' solving regularized survey weighting problems. The algorithm minimizes a sum of loss
#' functions subject to simplex constraints and regularization.
#'
#' The implementation uses sparse matrix operations and cached Cholesky factorization
#' for efficiency.
#'
#' @param F Design matrix (converted to sparse internally)
#' @param losses List of loss functions, each containing fn (loss function),
#'   target (target values), prox (proximal operator), and optionally
#'   lower/upper (bounds for inequality constraints)
#' @param reg Regularizer object with prox (proximal operator function)
#' @param lam Regularization strength parameter
#' @param control List of control parameters: rho (ADMM penalty, default 50),
#'   maxiter (max iterations, default 5000), eps_abs and eps_rel (convergence
#'   tolerances, default 1e-5)
#' @param verbose Print convergence progress (default FALSE)
#' @param bounds Optional numeric vector of length 2 specifying (min, max) weight
#'   bounds as ratios to uniform weight. Only used when bounds_method = "hard".
#' @param bounds_method Method for enforcing bounds: "soft" (via regularizer limit,
#'   default) or "hard" (via bounded simplex projection).
#' @param case_groups Optional internal mapping from cases to representatives.
#'   The caller must provide the representative regularizer prox.
#' @return List containing f (final f vector), w (final weights), w_bar
#'   (projected weights), w_tilde (regularized weights), y/z/u (dual variables),
#'   and w_best (best solution found)
#' @keywords internal
admm <- function(
  F,
  losses,
  reg,
  lam,
  control = list(),
  verbose = FALSE,
  bounds = NULL,
  bounds_method = "soft",
  case_groups = NULL
) {
  # Set defaults for control parameters
  ctrl <- list(
    rho = 50,
    maxiter = 5000,
    eps_abs = 1e-5,
    eps_rel = 1e-5
  )
  ctrl[names(control)] <- control # Override defaults with user values

  # Convert F to sparse matrix first
  if (!inherits(F, "Matrix")) {
    F <- Matrix::Matrix(F, sparse = TRUE)
  }

  m <- nrow(F)
  n <- ncol(F)

  # Scale representative columns by sqrt(count). Expanding x / sqrt(count)
  # to cases is an isometry, so the weight solve and residual norms still apply.
  if (is.null(case_groups)) {
    f <- Matrix::rowMeans(F)
    w <- rep(1 / n, n)
  } else {
    group_scale <- sqrt(case_groups$count)
    F <- F[, case_groups$representatives, drop = FALSE] %*%
      Matrix::Diagonal(x = group_scale)
    w <- group_scale / n
    f <- as.numeric(F %*% w)
  }
  w_bar <- w_tilde <- w
  y <- rep(0, m)
  z <- u <- numeric(length(w))

  boolean <- inherits(reg, "BooleanRegularizer")
  hard_bounds <- !is.null(bounds) && bounds_method == "hard"
  lower <- if (hard_bounds) bounds[1] / n else 0
  upper <- if (hard_bounds) bounds[2] / n else Inf
  # Match weight-block penalty q * rho to entropy/KL curvature (~ lam * n)
  # only for regularizers that explicitly opt in (custom/zero/boolean stay at 1).
  q <- if (!boolean && isTRUE(reg$scale_weight_penalty)) {
    max(1, lam * n / ctrl$rho)
  } else {
    1
  }
  solve_weights <- factor_weight_system(F, q)

  # Pre-process losses
  ct_cum <- 0
  for (i in seq_along(losses)) {
    losses[[i]]$m <- length(losses[[i]]$target)
    losses[[i]]$start <- ct_cum + 1
    losses[[i]]$end <- ct_cum + losses[[i]]$m
    ct_cum <- ct_cum + losses[[i]]$m
  }
  if (ct_cum != m) {
    stop("Loss dimensions mismatch")
  }

  w_best <- NULL
  best_objective_value <- Inf
  converged <- FALSE

  # Pre-compute F %*% w for first iteration's f update
  Fw_all <- drop(as.matrix(F %*% w))

  for (k in seq_len(ctrl$maxiter)) {
    # f update - use pre-computed Fw_all and index (much faster than row extraction)
    for (i in seq_along(losses)) {
      l <- losses[[i]]
      idx <- seq(l$start, l$end)
      Fw <- Fw_all[idx]
      if (!is.null(l$lower) || !is.null(l$upper)) {
        f[idx] <- l$prox(Fw - y[idx], l$target, 1 / ctrl$rho, l$lower, l$upper)
      } else {
        f[idx] <- l$prox(Fw - y[idx], l$target, 1 / ctrl$rho)
      }
    }

    # Evaluate weight updates in per-case units, including the hard caps.
    if (is.null(case_groups)) {
      w_tilde <- reg$prox(w - z, lam / (q * ctrl$rho))
      if (hard_bounds) {
        w_bar <- projection_bounded_simplex(w - u, lower, upper)
      } else {
        w_bar <- projection_simplex(w - u)
      }
    } else {
      w_tilde <- group_scale * reg$prox((w - z) / group_scale, lam / (q * ctrl$rho))
      w_bar <- group_scale * projection_grouped_simplex(
        (w - u) / group_scale, case_groups$count, lower, upper
      )
    }

    w_new <- solve_weights(f + y, q * (w_tilde + z + w_bar + u))

    w_old <- w
    Fw_old <- Fw_all
    w <- w_new

    # Compute F %*% w once - used for dual updates, convergence, and next iteration's f update
    Fw_all <- drop(as.matrix(F %*% w))

    # Dual updates
    y <- f - Fw_all + y
    z <- z + (w_tilde - w)
    u <- u + (w_bar - w)

    # Check convergence, passing the cached Fw_all
    norms <- compute_norms_and_epsilons(
      f = f,
      w = w,
      w_old = w_old,
      w_tilde = w_tilde,
      w_bar = w_bar,
      y = y,
      z = z,
      u = u,
      F = F,
      rho = ctrl$rho,
      eps_abs = ctrl$eps_abs,
      eps_rel = ctrl$eps_rel,
      Fw = Fw_all,
      Fw_old = Fw_old,
      q = q,
      n_cases = n
    )

    if (verbose && k %% 50 == 0) {
      message(sprintf(
        "It %03d / %03d | %8.5e | %8.5e",
        k,
        ctrl$maxiter,
        norms$r_norm / norms$eps_pri,
        norms$s_norm / norms$eps_dual
      ))
    }

    # Track best solution for boolean regularizer
    if (boolean) {
      ct_cum <- 0
      objective <- 0
      for (l in losses) {
        idx <- seq(ct_cum + 1, ct_cum + l$m)
        objective <- objective + l$evaluate(F[idx, , drop = FALSE] %*% w_tilde)
        ct_cum <- ct_cum + l$m
      }
      if (objective < best_objective_value) {
        if (verbose) {
          message(sprintf(
            "Found better objective value: %3.5f -> %3.5f",
            best_objective_value,
            objective
          ))
        }
        best_objective_value <- objective
        w_best <- w_tilde
      }
    }

    # Infinite residuals or thresholds cannot certify convergence either.
    if (!all(is.finite(c(norms$r_norm, norms$s_norm, norms$eps_pri, norms$eps_dual)))) {
      stop(
        "Numerical error in optimization. This usually indicates a poorly formulated ",
        "problem. Common causes include excessively high or low values of lambda or rho."
      )
    }

    # Check convergence
    if (norms$r_norm <= norms$eps_pri && norms$s_norm <= norms$eps_dual) {
      converged <- TRUE
      break
    }
  }

  if (!boolean) {
    w_best <- w_bar
  } else if (converged) {
    # Earlier selections can score better by violating a hard constraint.
    # Only the current selection participated in the convergence check.
    w_best <- w_tilde
  }

  # Expand all case-level outputs to the original row order.
  if (!is.null(case_groups)) {
    expand <- function(x) (x / group_scale)[case_groups$group]
    w <- expand(w)
    w_bar <- expand(w_bar)
    w_tilde <- expand(w_tilde)
    z <- expand(z)
    u <- expand(u)
    w_best <- w_bar
  }

  # Return results
  list(
    f = f,
    w = w,
    w_bar = w_bar,
    w_tilde = w_tilde,
    y = y,
    z = z,
    u = u,
    w_best = w_best,
    converged = converged,
    iterations = k,
    primal_residual = norms$r_norm,
    dual_residual = norms$s_norm,
    primal_tolerance = norms$eps_pri,
    dual_tolerance = norms$eps_dual,
    weight_penalty_scale = q
  )
}
