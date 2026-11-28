# regrake 1.1.0

* Fixed `rr_kl()` biasing continuous means downward, even when the sample
  already matched the target.
* Fixed ADMM updates that biased soft targets and could report convergence too
  early.
* Scaled the ADMM weight-block penalty to match entropy/KL curvature
  (`lam * n`), improving convergence speed and reliability at larger sample
  sizes and under hard bounds (`control$rho` now primarily tunes the constraint
  block once `lam * n > rho`).
* Fixed ranges around negative means and stabilized entropy/KL updates at small
  `lambda`.
* Speed up large fits with repeated calibration profiles by solving for
  identical cases together and returning weights in the original row order.
* Added `weights(fit)` to extract calibrated weights. `balance` now reports the
  allowed interval and violation for hard targets, and `summary()` distinguishes
  hard-target misses from solver convergence and weight-bound violations.
* Unknown fitting options and invalid inputs now error early instead of silently
  falling back to defaults.
* Cleaned up internal help pages so `help(package = "regrake")` lists only
  user-facing functions.

# regrake 1.0.0

* Initial release.
* Formula interface for specifying constraints: `rr_exact()`, `rr_l2()`,
  `rr_kl()`, `rr_mean()`, `rr_var()`, `rr_quantile()`, `rr_range()`,
  `rr_between()`.
* ADMM solver following Barratt et al. (2021).
* Six population data formats supported.
