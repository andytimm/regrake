test_that("case keys require identical sparse coefficients and priors", {
  # Two structurally empty columns, an explicit zero, repeated columns,
  # and a column with one adjacent but distinct double.
  F <- Matrix::sparseMatrix(
    i = c(1, 1, 1, 2, 1, 1), j = c(2, 3, 4, 4, 5, 6),
    x = c(0, 1, 1, 0, 1 + .Machine$double.eps, 1), dims = c(2L, 7L)
  )
  expect_equal(find_case_groups(F), list(
    representatives = c(1L, 3L, 5L),
    group = c(1L, 1L, 2L, 2L, 3L, 2L, 1L),
    count = c(3L, 3L, 1L)
  ))
  grouped <- find_case_groups(F, c(.1, .2, .1, .1, .1, .2, .1))
  expect_equal(grouped$group, c(1L, 2L, 3L, 3L, 4L, 5L, 1L))
  expect_null(find_case_groups(F[, c(1, 3, 5)]))
  expect_null(find_case_groups(F[, integer()]))

  unique_F <- Matrix::sparseMatrix(i = rep(1, 2000), j = 1:2000, x = 1:2000)
  expect_null(find_case_groups(unique_F))
  ix <- rep(c(1, 6, 10), times = c(500, 1000, 500))
  repeated <- find_case_groups(unique_F[, ix, drop = FALSE])
  expect_equal(repeated$count, c(500L, 1000L, 500L))
})

test_that("weighted simplex updates match expanded projections with active caps", {
  count <- c(900L, 70L, 30L)
  group <- rep(seq_along(count), count)
  v <- c(-0.04, 0.006, 0.02)
  expect_equal(projection_grouped_simplex(v, count)[group], projection_simplex(v[group]))
  for (bounds in list(c(0.4, 2), c(0.1, 1), c(1, 5))) {
    lo <- bounds[1] / sum(count)
    hi <- bounds[2] / sum(count)
    reduced <- projection_grouped_simplex(v, count, lo, hi)
    expect_equal(reduced[group], projection_bounded_simplex(v[group], lo, hi))
    expect_equal(sum(count * reduced), 1)
    expect_true(all(reduced >= lo & reduced <= hi))
  }
})

test_that("grouped ADMM retains original-case residual tolerances and state", {
  set.seed(402)
  n <- 3000L
  level <- sample(rep(1:3, c(600, 1000, 1400)))
  F <- Matrix::sparseMatrix(i = level, j = seq_len(n), x = 1)
  groups <- find_case_groups(F)
  losses <- list(list(target = c(0.21, 0.35, 0.44), prox = prox_least_squares))
  ctrl <- list(rho = 300, eps_rel = 1e-7, eps_abs = 1e-8, maxiter = 10L)
  run <- function(groups = NULL) {
    admm(F, losses, create_regularizer("zero"), lam = 1, control = ctrl,
      bounds = c(.95, 1.1), bounds_method = "hard", case_groups = groups)
  }
  stock <- run()
  grouped <- run(groups)
  expect_lt(max(abs(unlist(grouped) - unlist(stock))), 1e-11)
  expect_gte(grouped$primal_tolerance, sqrt(3 + 2 * n) * ctrl$eps_abs)
  expect_gte(grouped$dual_tolerance, sqrt(3 + 2 * n) * ctrl$eps_abs)
})

test_that("automatic grouping preserves joint fits and original row order", {
  set.seed(774)
  data <- expand.grid(a = c("A", "B"), b = c("a", "b", "c"))
  data <- data[sample(rep(seq_len(nrow(data)), each = 64L)), ]
  n <- nrow(data)
  target <- data.frame(variable = "a:b", level = c("A:a", "B:a", "A:b", "B:b", "A:c", "B:c"),
                       target = c(.14, .16, .18, .19, .17, .16))
  prior <- rep(c(.8, 1.2), n / 2L) / n
  formula <- ~ rr_l2(a:b)
  spec <- parse_raking_formula(formula)
  targets <- compute_target_values(target, spec, pop_type = "proportions")
  inputs <- construct_admm_inputs(data, spec, targets, normalize = TRUE)
  bounds <- c(.75, 1.12)
  ctrl <- list(eps_abs = 1e-6, eps_rel = 1e-6)
  for (regularizer in c("zero", "entropy", "kl")) {
    p <- if (regularizer == "kl") prior
    for (method in c("hard", "soft")) {
      stock <- admm(inputs$design_matrix, inputs$losses,
        create_regularizer(regularizer, prior = p,
          limit = if (method == "soft") convert_bounds_to_limit(bounds)),
        lam = 1, control = ctrl, bounds = bounds, bounds_method = method)
      grouped <- regrake(data, formula, target, "proportions", regularizer = regularizer,
        prior = p, bounds = bounds, bounds_method = method, control = ctrl)
      expect_true(grouped$diagnostics$converged)
      expect_equal(grouped$solution, stock, tolerance = 1e-8)
      expect_lt(max(abs(grouped$weights - n * stock$w_best)), 1e-8)
      expect_length(grouped$weights, n)
      expect_equal(sum(grouped$weights), n, tolerance = 1e-8)
      if (method == "hard") expect_false(grouped$diagnostics$bounds_violated)
    }
  }
})
