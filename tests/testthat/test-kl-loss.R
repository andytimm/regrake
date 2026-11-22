test_that("KL loss prox satisfies generalized KL stationarity", {
  x <- c(-0.5, 0.2, 1.2, 4)
  target <- c(0.15, 0.4, 2, 3)
  for (tau in c(0.1, 2)) {
    u <- prox_kl(x, target, tau)
    expect_true(all(u > 0))
    expect_equal(u + (tau / 2) * log(u / target), x, tolerance = 1e-12)
  }
})

test_that("continuous KL keeps an already matched mean under entropy", {
  data <- data.frame(x = c(0.5, 1.5))
  fit <- regrake(data, ~ rr_kl(x), data, "raw")
  expect_true(fit$diagnostics$converged)
  expect_equal(fit$weights, c(1, 1), tolerance = 2e-4)
  expect_equal(fit$balance$achieved, 1, tolerance = 1e-4)
})

test_that("continuous KL with hard caps recovers a known optimum", {
  x <- c(1, 2, 4)
  p <- c(0.2, 0.3, 0.5)
  lambda <- 0.5
  mu <- sum(x * p)
  # Pick a target so that the two free cases have the same objective
  # gradient. The third gradient is lower, and its weight is capped.
  target <- mu * (p[2] / p[1])^(2 * lambda)
  gradient <- 0.5 * x * log(mu / target) + lambda * log(p)
  expect_equal(gradient[1], gradient[2])
  expect_lt(gradient[3], gradient[2])
  fit <- regrake(data.frame(x), ~ rr_kl(x), data.frame(x = target), "raw",
    lambda = lambda, normalize = FALSE, bounds = c(0.4, 1.5),
    bounds_method = "hard", control = list(margin_tol = 1e-7))
  expect_true(fit$diagnostics$converged)
  expect_equal(fit$weights, 3 * p, tolerance = 1e-6)
})

test_that("categorical KL retains the existing scale relative to entropy", {
  g <- c("a", "a", "a", "b")
  target <- c(a = 0.2, b = 0.8)
  lambda <- 1
  # Minimizing over level masses gives these closed-form proportions.
  mass <- target^(1 / (1 + 2 * lambda)) * as.numeric(table(g))^(2 * lambda / (1 + 2 * lambda))
  fit <- regrake(data.frame(g), ~ rr_kl(g), list(g = target), "anesrake",
    lambda = lambda, control = list(margin_tol = 1e-7))
  expect_true(fit$diagnostics$converged)
  expect_equal(as.numeric(tapply(fit$weights, g, sum)) / length(g),
    unname(mass / sum(mass)), tolerance = 1e-6)
})
