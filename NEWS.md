# regrake (development)

* Fixed `rr_kl()` biasing continuous means downward, even when the sample
  already matched the target.
* Fixed ADMM updates that biased soft targets and could report convergence too
  early.
* Fixed ranges around negative means and stabilized entropy/KL updates at small
  `lambda`.
* Speed up large fits with repeated calibration profiles by solving for
  identical cases together and returning weights in the original row order.

# regrake 1.0.0

* Initial CRAN release hopefully.
* Formula interface for specifying constraints: `rr_exact()`, `rr_l2()`,
  `rr_kl()`, `rr_mean()`, `rr_var()`, `rr_quantile()`, `rr_range()`,
  `rr_between()`.
* ADMM solver following Barratt et al. (2021).
* Six population data formats supported.