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
