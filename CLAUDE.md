# regrake - Regularized Survey Raking

An R package for regularized survey raking based on Barratt et al. (2021),
*Optimal Representative Sample Weighting*. Finds calibrated survey weights that
balance population targets against weight regularization via a sparse ADMM solver.

## Package Structure

```
R/
  regrake.R                # Main user-facing API, validation, balance/diagnostics, S3 methods
  parse_raking_formula.R   # One-sided formula parser (~ rr_exact(x) + rr_l2(y)) & constraint helpers
  compute_target_values.R  # Converts 6 population formats to internal variable/level/target table
  construct_admm_inputs.R  # Builds sparse design matrix F, loss list, and feasibility checks
  losses.R                 # Loss functions & prox ops (equality, least_squares, inequality, generalized kl)
  regularizers.R           # Regularizers & prox ops (entropy, zero, kl, boolean; sum_squares internal only)
  case_grouping.R          # Deduplicates identical calibration rows for faster convex fits (n >= 256)
  solver.R                 # ADMM solver, simplex & bounded-simplex projections, linear system factorization
  regrake-package.R        # Package-level docs and @importFrom declarations

tests/testthat/            # Unit, regression, and end-to-end tests (870+ passing)
vignettes/introduction.Rmd # User-facing getting-started vignette
benchmarks/                # Solver grids, public-data weighting scripts, Python comparison
ai_context/                # Reference implementations (rswjax) and design notes
```

## Pipeline

```
formula         -> parse_raking_formula()   -> formula_spec
population_data -> compute_target_values()  -> target_values
data + spec + targets -> construct_admm_inputs() -> F + losses
F + losses + reg -> admm() -> weights + balance + diagnostics
```

## Public API & Capabilities

- **Exported functions:** `regrake()`, `rr_exact()`, `rr_l2()`, `rr_kl()`,
  `rr_mean()`, `rr_var()`, `rr_quantile()`, `rr_range()`, `rr_between()`.
- **S3 methods for `"regrake"`:** `weights()`, `print()`, `summary()`.
- **Regularizers in `regrake()`:** `"entropy"` (default), `"zero"`, `"kl"` (requires positive `prior`),
  `"boolean"` (requires integer `k`). (`sum_squares_regularizer` / `prox_sum_squares_reg` are internal only.)
- **Weight bounds:** `bounds = c(lo, hi)` in ratio-to-mean units (weights sum to `nrow(data)`).
  `bounds_method = "soft"` (default) clips inside entropy/KL prox and may miss limits;
  `bounds_method = "hard"` uses bounded simplex projection (incompatible with `"boolean"`).
- **Population formats (`pop_type`):** `"proportions"`, `"raw"`, `"weighted"` (with `pop_weights`),
  `"anesrake"`, `"survey"`, `"survey_design"`.
- **Interactions:** Categorical `:` interactions only; continuous interactions error.

## Key Implementation Invariants

- **Strict validation:** Never silently drop `NA`s in raking variables; error on non-finite values,
  unknown `control` keys, negative/non-finite targets, empty cells under hard constraints,
  data/target level mismatches, or zero weights from non-boolean regularizers.
- **Target sum normalization:** Categorical targets within 5% of 1.0 are auto-normalized
  (warning if 0.1–5% off, error if >5% off).
- **Continuous scaling:** `normalize = TRUE` (default) scales continuous rows by target magnitude
  for numerical stability; `balance` always reports original units.
- **Variance centering:** `rr_var(x)` centers squared deviations at the `rr_mean(x)` target when
  present (even if relaxed via `exact_tol`), otherwise at the unweighted sample mean.
- **Generalized KL loss:** `prox_kl()` uses generalized KL ($u \log(u/t) - u + t$) so soft KL
  targets do not bias continuous means downward.
- **Convergence tolerance:** `control$margin_tol` (default `1e-4`) sets
  `eps = margin_tol / sqrt(m + 2 * n)`. Passing `eps_abs` or `eps_rel` without `margin_tol`
  opts into raw ADMM tolerances.
- **Case grouping:** For convex fits (`regularizer != "boolean"`) with `n >= 256` and finite
  hard bounds, identical calibration profiles are collapsed via `find_case_groups()` and scaled
  by `sqrt(count)` (an isometry in the ADMM solve), then expanded back to original row order.
- **Internal docs:** Unexported helpers and `prox_*` functions must carry `@keywords internal`
  so only user-facing functions appear in `help(package = "regrake")`.
- **CRAN BLAS note:** Vignette and CRAN checks cap BLAS threads via `RhpcBLASctl` to avoid
  CPU/elapsed time NOTEs on sparse Matrix ops.

## Development Commands

```r
devtools::load_all()          # Load package for interactive work
devtools::document()          # Regenerate man/*.Rd and NAMESPACE
devtools::test()              # Run test suite (CVXR tests skip if CVXR not installed)
devtools::test(filter = "solver")
devtools::check()             # Full R CMD check
```

When modifying solver math, losses, or regularizers, verify against the reference
implementations in `ai_context/rswjax/` or `benchmarks/` (including CVXR convex oracles
where applicable) and add focused unit/regression tests in `tests/testthat/`.
