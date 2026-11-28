test_that("soft margins match an independent optimum even after row replication", {
  sample <- data.frame(g = rep(c("a", "b"), c(140L, 60L)))
  targets <- data.frame(variable = "g", level = c("a", "b"), target = c(.3, .7))
  for (regularizer in c("entropy", "kl", "zero")) {
    for (copies in c(1L, 10L)) {
      data <- sample[rep(seq_len(nrow(sample)), copies), , drop = FALSE]
      prior <- if (regularizer == "kl") ifelse(data$g == "a", .4 / (140 * copies),
                                                            .6 / (60 * copies))
      p <- if (regularizer == "kl") .4 else .7
      objective <- function(a) {
        loss <- (a - .3)^2
        if (regularizer != "zero") {
          loss <- loss + a * log(a / p) + (1 - a) * log((1 - a) / (1 - p))
        }
        loss
      }
      expected <- optimize(objective, c(.01, .99), tol = 1e-12)$minimum
      fit <- regrake(data, ~ rr_l2(g), targets, "proportions", prior = prior,
                    regularizer = regularizer, control = list(margin_tol = 1e-7))
      expect_true(fit$diagnostics$converged)
      expect_equal(fit$balance$achieved[1], expected, tolerance = 2e-5)
    }
  }
})

test_that("negative mean ranges retain the interval and prefer balanced weights", {
  data <- data.frame(x = -4:-1)
  targets <- data.frame(variable = "x", level = "mean", target = -2.1)
  fit <- regrake(data, ~ rr_range(x, .4), targets, "proportions")
  expect_true(fit$diagnostics$converged)
  expect_equal(fit$balance$achieved, -2.5, tolerance = 0.005)
  expect_gt(fit$diagnostics$kish_ess, 3.99)
})

test_that("wide weight systems retain a sparse exact solve", {
  n <- 600L
  F <- Matrix::bandSparse(n, k = 0:2,
                         diagonals = list(rep(1, n), rep(.5, n - 1L), rep(-2, n - 2L)))
  v <- sin(seq_len(n))
  b <- cos(seq_len(n))
  q <- 12
  update <- factor_weight_system(F, q)
  w <- update(v, b)
  residual <- 2 * q * w + as.numeric(Matrix::crossprod(F, F %*% w - v)) - b
  expect_lt(max(abs(residual)), 1e-12)
})

test_that("pivoted sparse solve handles large entries in wide systems", {
  n <- 513L
  scale <- 1e8
  F <- Matrix::Diagonal(n, scale)
  update <- factor_weight_system(F)
  x <- update(rep(1, n), rep(1, n))
  expected <- (scale + 1) / (scale^2 + 2)
  expect_lt(max(abs(x / expected - 1)), 1e-7)
})

test_that("a rare hard margin fits without sample-size penalty scaling", {
  data <- data.frame(g = rep(c("a", "b"), c(5L, 5995L)))
  targets <- data.frame(variable = "g", level = c("a", "b"), target = c(.005, .995))
  fit <- regrake(data, ~ rr_exact(g), targets, "proportions", lambda = .001,
                 bounds = c(.1, 60), bounds_method = "hard", control = list(maxiter = 100L))
  expect_true(fit$diagnostics$converged)
  expect_lt(max(abs(fit$balance$residual)), 1e-4)
})

test_that("curvature-matched weight scaling keeps large-n, small-lambda, and zero-reg fits stable", {
  set.seed(101)
  n <- 4000L
  data <- data.frame(
    a = sample(letters[1:4], n, TRUE, c(.4, .3, .2, .1)),
    b = sample(LETTERS[1:4], n, TRUE, c(.35, .3, .2, .15)),
    x = rnorm(n, 100, 20)
  )
  targets <- data.frame(
    variable = c(rep("a", 4), rep("b", 4), "x"),
    level = c(letters[1:4], LETTERS[1:4], "mean"),
    target = c(.25, .25, .25, .25, .25, .25, .25, .25, 105)
  )

  # Default lambda with hard bounds should converge quickly with weight_penalty_scale = n / rho
  fit_hard <- regrake(data, ~ rr_exact(a) + rr_l2(b) + rr_mean(x), targets, "proportions",
                      bounds = c(0.3, 4.0), bounds_method = "hard", control = list(maxiter = 500L))
  expect_true(fit_hard$diagnostics$converged)
  expect_false(fit_hard$diagnostics$bounds_violated)
  expect_equal(fit_hard$solution$weight_penalty_scale, n / 50)
  expect_lt(fit_hard$diagnostics$iterations, 250L)

  # Small lambda should not over-penalize the weight block
  fit_small_lam <- regrake(data, ~ rr_exact(a) + rr_l2(b) + rr_mean(x), targets, "proportions",
                           lambda = 0.001, control = list(maxiter = 1000L))
  expect_true(fit_small_lam$diagnostics$converged)
  expect_equal(fit_small_lam$solution$weight_penalty_scale, 1)

  # Zero regularizer should stay unscaled (q = 1) and avoid zero-weight failures
  fit_zero <- regrake(data, ~ rr_exact(a) + rr_l2(b) + rr_mean(x), targets, "proportions",
                      regularizer = "zero", control = list(maxiter = 1000L))
  expect_true(fit_zero$diagnostics$converged)
  expect_equal(fit_zero$solution$weight_penalty_scale, 1)

  # Direct admm() calls with custom / sum_squares regularizers default to q = 1
  F_small <- Matrix::Matrix(rbind(as.numeric(data$a == "a"), as.numeric(data$a != "a")), sparse = TRUE)
  losses_small <- list(list(
    fn = least_squares_loss,
    target = c(0.3, 0.7),
    prox = function(f, target, tau) prox_least_squares(f, target, tau)
  ))
  sol_ss <- admm(F_small, losses_small, list(prox = prox_sum_squares_reg), lam = 1,
                 control = list(maxiter = 500L))
  expect_equal(sol_ss$weight_penalty_scale, 1)
})

test_that("converged Boolean weights come from the certified iterate", {
  d <- data.frame(x = c(0, 1), y = c(0, 10))
  pop <- data.frame(x = 1, y = 0)
  fit <- regrake(d, ~ rr_exact(x) + rr_l2(y), pop, regularizer = "boolean",
                 k = 1, normalize = FALSE)
  expect_true(fit$diagnostics$converged)
  expect_equal(fit$weights, c(0, 2))
})

test_that("exact_tol preserves the population mean used to center variance", {
  x <- 0:2
  fit <- regrake(
    data.frame(x = x), ~ rr_mean(x) + rr_var(x),
    data.frame(variable = "x", level = c("mean", "var"), target = c(1.25, 0.6875)),
    pop_type = "proportions", exact_tol = 1e-5, control = list(margin_tol = 1e-7)
  )
  w <- fit$weights / sum(fit$weights)
  expect_true(fit$diagnostics$converged)
  expect_equal(sum(w * (x - 1.25)^2), 0.6875, tolerance = 1e-6)
})
