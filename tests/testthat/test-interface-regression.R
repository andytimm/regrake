test_that("range violations measure distance beyond the allowed interval", {
  data <- data.frame(x = 1:4, g = rep(c("a", "b"), 2))
  targets <- data.frame(variable = c("x", "g", "g"), level = c("mean", "a", "b"),
                        target = c(4, .4, .6))
  fit <- regrake(data, ~ rr_range(x, 2, 3) + rr_l2(g), targets, "proportions")
  expect_equal(fit$balance$violation, c(0, NA, NA))
  expect_gt(abs(fit$balance$residual[1]), 1)
  expect_equal(fit$diagnostics$hard_constraints, 1)
})

test_that("unrecognized settings and unsupported hard bounds fail early", {
  data <- data.frame(g = rep(c("a", "b"), 2))
  targets <- data.frame(variable = "g", level = c("a", "b"), target = c(.5, .5))
  expect_error(regrake(data, ~ rr_exact(g), targets, "proportions", bounds_methd = "hard"),
               class = "rlib_error_dots_nonempty")
  expect_error(regrake(data, ~ rr_exact(g), targets, "proportions", control = list(ro = 1)),
               "Unknown control")
  expect_error(regrake(data, ~ rr_exact(g), targets, "proportions", bounds_method = "hard",
                       regularizer = "boolean", k = 2), "cannot be used")
  data$g <- factor(rep("a", 4), levels = c("a", "b"))
  expect_error(regrake(data, ~ rr_exact(g), targets, "proportions"), "no sample rows")
})

test_that("numeric labels in factor targets are not read as factor codes", {
  data <- data.frame(x = 0:3)
  targets <- data.frame(variable = "x", level = "mean", target = factor("2"))
  fit <- regrake(data, ~ rr_mean(x), targets, "proportions")
  expect_equal(fit$balance$target, 2)
  expect_equal(fit$balance$achieved, 2, tolerance = 1e-4)
})

test_that("category labels can be the same as statistic labels", {
  data <- data.frame(g = rep(c("mean", "max"), 2))
  targets <- data.frame(variable = "g", level = c("mean", "max"), target = c(.5, .5))
  fit <- regrake(data, ~ rr_exact(g), targets, "proportions")
  expect_equal(sort(fit$balance$level), c("max", "mean"))
})

test_that("negative category targets and population weights are rejected", {
  data <- data.frame(g = rep(c("a", "b"), 2), x = 1:4)
  targets <- data.frame(variable = "g", level = c("a", "b"), target = c(-.2, 1.2))
  expect_error(regrake(data, ~ rr_l2(g), targets, "proportions"), "finite nonnegative")
  pop <- data.frame(x = 1:3, w = c(-1, 2, 1))
  expect_error(regrake(data, ~ rr_mean(x), pop, "weighted", pop_weights = "w"), "Population weights")
})

test_that("formula syntax rejects ignored left sides and extra arguments", {
  expect_error(parse_raking_formula(y ~ rr_exact(g)), "one-sided formula")
  expect_error(parse_raking_formula(~ rr_exact(g, .1)), "exactly one argument")
})
