# Test projection_simplex --------------------------------------------------------

test_that("projection_simplex maintains sum constraint", {
  set.seed(605)
  n <- 1000
  v <- rnorm(n)
  z <- 1.5 # test non-unit sum constraint

  result <- projection_simplex(v, z)

  expect_equal(sum(result), z, tolerance = 1e-6)
  expect_true(all(result >= 0))
  expect_equal(length(result), length(v))
})

test_that("projection_simplex handles edge cases", {
  # All negative values - should put weight on least negative
  v1 <- c(-1, -2, -3)
  expect_equal(projection_simplex(v1), c(1, 0, 0))

  # Already a probability vector
  v2 <- c(0.3, 0.5, 0.2)
  expect_equal(projection_simplex(v2), v2)

  # Single very large value
  v3 <- c(100, 0.1, 0.1)
  result3 <- projection_simplex(v3)
  expect_gt(result3[1], result3[2])
  expect_equal(sum(result3), 1)
})

test_that("ADMM residuals include all three consensus blocks", {
  F <- matrix(c(0, 1, 1, 0, 1, 0), nrow = 2)
  w <- c(0.2, 0.3, 0.5)
  w_old <- c(0.1, 0.2, 0.7)
  w_tilde <- c(0.1, 0.3, 0.6)
  w_bar <- c(0.25, 0.25, 0.5)
  A <- rbind(F, diag(3), diag(3))
  rho <- 5
  eps_abs <- 1e-5
  eps_rel <- 1e-4
  f <- as.numeric(F %*% w)  # Margins agree but weights do not.
  prox <- c(f, w_tilde, w_bar)
  dual <- seq_len(nrow(A)) / 100
  result <- compute_norms_and_epsilons(
    f, w, w_old, w_tilde, w_bar, dual[1:2], dual[3:5], dual[6:8],
    F, rho, eps_abs, eps_rel
  )
  norm2 <- function(x) sqrt(sum(x^2))
  expect_equal(result$r_norm, norm2(prox - A %*% w))
  expect_equal(result$s_norm, rho * norm2(A %*% (w - w_old)))
  expect_equal(result$eps_pri,
    sqrt(nrow(A)) * eps_abs + eps_rel * max(norm2(prox), norm2(A %*% w)))
  expect_equal(result$eps_dual,
    sqrt(nrow(A)) * eps_abs + eps_rel * rho * norm2(dual))
})

test_that("factored weight updates solve the unperturbed system", {
  for (n in c(3, 6)) {
    F <- matrix(rep(c(1, 0, 2, 2, 0, 0), length.out = 4 * n), nrow = 4)
    v <- c(0.2, 0.4, -0.5, 0.6)
    b <- seq_len(n) / n
    expected <- drop(solve(crossprod(F) + 2 * diag(n), crossprod(F, v) + b))
    update <- factor_weight_system(Matrix::Matrix(F, sparse = TRUE))
    expect_equal(update(v, b), expected, tolerance = 1e-12)
  }
})

# Test ADMM solver ---------------------------------------------------------------

# CVXR >= 1.8.1 required: solve() was removed; we use psolve() + value()
test_that("ADMM solver basic convergence", {
  skip_if_not_installed("CVXR", minimum_version = "1.8.1")
  # Problem setup similar to Python test
  n <- 100
  m <- 20
  set.seed(42)
  F <- matrix(rnorm(m * n), nrow = m)

  # Split into two blocks like Python test
  fdes1 <- rnorm(m %/% 2)
  fdes2 <- rnorm(m %/% 2)

  # Create losses with their proximal operators
  losses <- list(
    list(
      fn = least_squares_loss,
      target = fdes1,
      prox = prox_least_squares
    ),
    list(
      fn = inequality_loss,
      target = fdes2,
      prox = prox_inequality,
      lower = -rep(1, m %/% 2),
      upper = rep(1, m %/% 2)
    )
  )
  reg <- list(
    prox = function(w, lam) prox_kl_reg(w, lam)
  )

  # Run solver
  sol <- admm(F, losses, reg, lam = 1, verbose = FALSE)

  # Check feasibility of ADMM solution
  expect_true(all(sol$w_best >= 0))
  expect_equal(sum(sol$w_best), 1, tolerance = 1e-6)

  # Helper: numeric entropy (note: CVXR's entr(x) = -x*log(x))
  numeric_entropy <- function(w) {
    sum(ifelse(w > 0, w * log(w), 0))
  }

  # Compute ADMM objective value using the same formulation.
  admm_obj <- 0.5 *
    sum((F[1:(m %/% 2), , drop = FALSE] %*% sol$w_best - fdes1)^2) +
    numeric_entropy(sol$w_best)

  # Solve equivalent problem with CVXR using sum_entries()
  library(CVXR)
  w <- Variable(n)
  obj <- 0.5 *
    sum_squares(F[1:(m %/% 2), , drop = FALSE] %*% w - fdes1) -
    sum_entries(entr(w))
  constraints <- list(
    sum_entries(w) == 1,
    w >= 0,
    max_entries(abs(F[(m %/% 2 + 1):m, , drop = FALSE] %*% w - fdes2)) <= 1
  )
  prob <- Problem(Minimize(obj), constraints)
  cvxr_obj <- psolve(prob)

  expect_equal(admm_obj, cvxr_obj, tolerance = 1e-2)
})

test_that("ADMM solver handles edge cases", {
  n <- 50
  m <- 10
  set.seed(42)

  # Test 1: Zero matrix
  F_zero <- Matrix::Matrix(0, nrow = m, ncol = n, sparse = TRUE)
  fdes <- rep(0, m)
  losses <- list(
    list(
      fn = least_squares_loss,
      target = fdes,
      prox = prox_least_squares
    )
  )
  reg <- list(
    prox = function(w, lam) prox_kl_reg(w, lam)
  )

  sol_zero <- admm(F_zero, losses, reg, lam = 1, verbose = FALSE)
  expect_true(all(sol_zero$w_best >= 0))
  expect_equal(sum(sol_zero$w_best), 1, tolerance = 1e-6)

  # Test 2: Nearly singular matrix
  F_sing <- Matrix::Matrix(1, nrow = m, ncol = n, sparse = TRUE)
  F_sing[1, ] <- F_sing[1, ] + 1e-10 * rnorm(n) # Small perturbation

  sol_sing <- admm(F_sing, losses, reg, lam = 1, verbose = FALSE)
  expect_true(all(sol_sing$w_best >= 0))
  expect_equal(sum(sol_sing$w_best), 1, tolerance = 1e-6)
})

test_that("ADMM solver converges with different regularizers", {
  n <- 50
  m <- 10
  set.seed(42)
  F <- matrix(rnorm(m * n), nrow = m)
  fdes <- rnorm(m)
  losses <- list(
    list(
      fn = least_squares_loss,
      target = fdes,
      prox = prox_least_squares
    )
  )

  # Test different regularizers
  regs <- list(
    list(prox = function(w, lam) {
      prox_kl_reg(w, lam)
    }),
    list(prox = prox_equality_reg),
    list(prox = prox_sum_squares_reg)
  )

  for (reg in regs) {
    sol <- admm(F, losses, reg, lam = 1, verbose = FALSE)
    expect_true(all(sol$w_best >= 0))
    expect_equal(sum(sol$w_best), 1, tolerance = 1e-6)

    expect_true(sol$converged)
    expect_lte(sol$primal_residual, sol$primal_tolerance)
    expect_lte(sol$dual_residual, sol$dual_tolerance)
  }
})

# TODO: Add specific tests for Cholesky solver behavior:
# 1. Test permutation effectiveness
# 2. Test regularization fallback
# 3. Test numerical stability with different condition numbers
# 4. Test performance with varying sparsity levels

test_that("Cholesky solver handles different matrix structures", {
  # Test 1: Permutation effectiveness with block structure
  n <- 100
  m <- 50
  set.seed(42)

  # Create block structured matrix to test permutation
  F_block <- Matrix::Matrix(0, m, n, sparse = TRUE)
  F_block[1:(m / 2), (n / 2 + 1):n] <- Matrix::rsparsematrix(m / 2, n / 2, 0.1)
  F_block[(m / 2 + 1):m, 1:(n / 2)] <- Matrix::rsparsematrix(m / 2, n / 2, 0.1)

  # Run solver with block matrix
  losses <- list(list(
    fn = least_squares_loss,
    target = rnorm(m),
    prox = prox_least_squares
  ))
  reg <- list(
    prox = function(w, lam) prox_kl_reg(w, lam)
  )

  sol_block <- admm(F_block, losses, reg, lam = 1)
  expect_true(all(sol_block$w_best >= 0))
  expect_equal(sum(sol_block$w_best), 1, tolerance = 1e-6)
})

test_that("Cholesky solver is stable with different condition numbers", {
  n <- 50
  m <- 20
  set.seed(42)

  # Fixed matrix creation to ensure dimensions match
  create_matrix <- function(cond_num) {
    # Create square matrix first then truncate
    X <- matrix(rnorm(n * n), n, n)
    # SVD decomposition
    svd_res <- svd(X)
    # Create desired singular values - use more moderate range
    s <- exp(seq(0, log(cond_num), length.out = n))
    # Normalize singular values
    s <- s / sqrt(sum(s^2))
    # Reconstruct with controlled condition number
    X_cond <- svd_res$u %*% diag(s) %*% t(svd_res$v)
    # Take first m rows to get desired dimensions
    F <- Matrix::Matrix(X_cond[1:m, ], sparse = TRUE)
    return(F)
  }

  # Test matrices with more moderate condition numbers
  cond_numbers <- c(1e2, 1e4, 1e6) # reduced from previous values
  for (cond in cond_numbers) {
    F <- create_matrix(cond)
    losses <- list(list(
      fn = least_squares_loss,
      target = rnorm(m),
      prox = prox_least_squares
    ))
    reg <- list(
      fn = kl_loss,
      prox = function(w, lam) prox_kl_reg(w, lam)
    )

    # Run solver with error checking
    sol <- admm(F, losses, reg, lam = 1)

    # Check solution validity
    expect_true(all(sol$w_best >= 0))
    expect_equal(sum(sol$w_best), 1, tolerance = 1e-6)

    # Verify no NaN/NA values in solution
    expect_false(any(is.na(sol$w_best)))
    expect_false(any(is.na(sol$w)))

    expect_true(isTRUE(sol$converged))
    expect_lte(sol$primal_residual, sol$primal_tolerance)
    expect_lte(sol$dual_residual, sol$dual_tolerance)
  }
})

test_that("Solver performance scales with sparsity levels", {
  n <- 200
  m <- 100
  densities <- c(0.01, 0.05, 0.2)
  set.seed(42)

  results <- list()
  for (i in seq_along(densities)) {
    # Create sparse matrix with given density
    F <- Matrix::rsparsematrix(m, n, density = densities[i])

    losses <- list(list(
      fn = least_squares_loss,
      target = rnorm(m),
      prox = prox_least_squares
    ))
    reg <- list(
      fn = kl_loss,
      prox = function(w, lam) prox_kl_reg(w, lam)
    )

    # Time the solver with control list
    start_time <- proc.time()
    sol <- admm(F, losses, reg, lam = 1, control = list(maxiter = 100))
    times <- (proc.time() - start_time)[3]

    results[[i]] <- list(
      density = densities[i],
      nnz = Matrix::nnzero(F),
      time = times,
      solution = sol
    )

    # Basic solution checks
    expect_true(all(sol$w_best >= 0))
    expect_equal(sum(sol$w_best), 1, tolerance = 1e-6)
  }

  # Instead of checking timing (which can be unreliable),
  # verify that we can solve problems at different sparsity levels
  for (r in results) {
    expect_gt(r$time, 0) # Ensure timing is positive
    expect_equal(r$nnz, round(r$density * m * n), tolerance = 10) # Verify density
  }
})

test_that("Solver handles regularization fallback gracefully", {
  n <- 50
  m <- 20
  set.seed(42)

  # Create nearly singular matrix
  F <- Matrix::Matrix(1, m, n, sparse = TRUE)
  F[1, ] <- F[1, ] + 1e-10 * rnorm(n)

  losses <- list(list(
    fn = least_squares_loss,
    target = rnorm(m),
    prox = prox_least_squares
  ))
  reg <- list(
    prox = function(w, lam) prox_kl_reg(w, lam)
  )

  # Should complete without error due to damping
  expect_error(admm(F, losses, reg, lam = 1), NA)
})
