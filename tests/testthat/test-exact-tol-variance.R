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
