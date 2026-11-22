test_that("converged Boolean weights come from the certified iterate", {
  d <- data.frame(x = c(0, 1), y = c(0, 10))
  pop <- data.frame(x = 1, y = 0)
  fit <- regrake(d, ~ rr_exact(x) + rr_l2(y), pop, regularizer = "boolean",
                 k = 1, normalize = FALSE)
  expect_true(fit$diagnostics$converged)
  expect_equal(fit$weights, c(0, 2))
})
