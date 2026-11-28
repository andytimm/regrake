# regrake

`regrake` is an R package for **regularized survey raking**, following [Barratt et al. (2021)](https://web.stanford.edu/~boyd/papers/pdf/optimal_representative_sampling.pdf).

Traditional raking forces exact matches on categorical margins and stops there. Formulating weighting as a convex optimization problem opens up a much wider toolkit: you can match key margins exactly, keep joint cells or lower-priority targets close with soft penalties (`rr_l2()`, `rr_kl()`) or intervals (`rr_range()`), include continuous moments and quantiles (`rr_mean()`, `rr_var()`, `rr_quantile()`), and regularize or bound the weights so variance doesn't blow up.

## Installation

```r
# From r-universe (recommended — includes pre-built binaries)
install.packages("regrake", repos = "https://andytimm.r-universe.dev")

# Or from GitHub
remotes::install_github("andytimm/regrake")
```

## Quick start

```r
library(regrake)

set.seed(604)
n <- 500

sample_data <- data.frame(
  sex = sample(c("F", "M"), n, replace = TRUE, prob = c(0.55, 0.45)),
  age_group = sample(c("18-34", "35-54", "55+"), n, replace = TRUE,
                     prob = c(0.40, 0.35, 0.25)),
  income = rnorm(n, mean = 58000, sd = 14000)
)

# autumn-style target table: variable / level / target
pop_targets <- data.frame(
  variable = c("sex", "sex", "age_group", "age_group", "age_group", "income"),
  level = c("F", "M", "18-34", "35-54", "55+", "mean"),
  target = c(0.51, 0.49, 0.30, 0.40, 0.30, 62000)
)

fit <- regrake(
  data = sample_data,
  formula = ~ rr_exact(sex + age_group) + rr_mean(income),
  population_data = pop_targets,
  pop_type = "proportions",
  regularizer = "entropy",
  bounds = c(0.3, 3)
)

fit
head(weights(fit))
fit$balance
fit$diagnostics[c("converged", "bounds_violated", "weight_range", "kish_ess")]
```

## Constraints and population formats

Constraints compose with `+` in a one-sided formula:

- **Hard targets:** `rr_exact()` (categorical margins or interactions), `rr_mean()` (continuous means), `rr_var()`, `rr_quantile()`, and `rr_range()` / `rr_between()` (intervals). Group same-type variables with `+`, e.g. `rr_exact(sex + age_group)`.
- **Soft targets:** `rr_l2()` and `rr_kl()` pull weighted estimates toward targets without requiring an exact hit — useful for noisy joint cells or secondary variables.

Set `pop_type` to match how your targets are stored:

| `pop_type` | Expected input |
| --- | --- |
| `"proportions"` | `variable` / `level` / `target` table (margins, joint cells, and continuous statistics). |
| `"raw"` | Unweighted population microdata (computes categorical margins and numeric means). |
| `"weighted"` | Weighted population microdata with `pop_weights` naming the weight column. |
| `"survey_design"` | A `survey.design` object (computes weighted margins, categorical interactions, and numeric means). |
| `"survey"` / `"anesrake"` | A `margin` / `category` / `value` table or a named list of numeric vectors. |

A few input conventions to keep in mind:
- Categories should be factors or character vectors (even if they look like numeric codes); numeric columns are treated as continuous, and `:` interactions are categorical only.
- Variance (`level = "var"`) and quantile (`level = "q50"`, etc.) targets must be passed as explicit target rows rather than computed from microdata.
- `regrake()` errors on `NA`s in variables used by the formula rather than silently dropping rows.

## Checking a fit

`weights(fit)` returns calibrated weights summing to `nrow(data)`. After fitting, look at `fit$balance` and `fit$diagnostics`:

- **Convergence:** `fit$diagnostics$converged` tells you whether ADMM met its stopping rule.
- **Target balance:** In `fit$balance`, `achieved` vs. `target` shows what the weights hit. Hard targets also report `lower`, `upper`, and `violation` (distance outside the allowed interval); soft targets leave those `NA` and report `residual`.
- **Weight quality:** Check `weight_range`, `bounds_violated`, and `kish_ess` (Kish effective sample size). By default `bounds_method = "soft"` clips inside the regularizer and can drift past requested limits when targets pull hard; pass `bounds_method = "hard"` if weight caps are strict, then recheck target balance.

When hard constraints don't converge or miss their targets, the usual culprits are a label mismatch, an empty sample cell, or genuinely conflicting targets and bounds — widening intervals (`rr_range()`), softening secondary targets (`rr_l2()`), or relaxing bounds usually resolves it.

## Learn more

- `vignette("introduction", package = "regrake")` — fuller walkthrough with mixed constraints, diagnostics, and `survey` integration.
- [Barratt et al. (2021)](https://web.stanford.edu/~boyd/papers/pdf/optimal_representative_sampling.pdf) — the underlying ADMM formulation.
- [NYOSPM regrake materials](https://github.com/andytimm/nyospm_regrake_public) — talk slides and practical survey weighting context.

## Status

1.1.0 in development (1.0.0 released on [r-universe](https://andytimm.r-universe.dev/regrake)).

## License

Apache License 2.0.
