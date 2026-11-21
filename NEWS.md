# regrake (development)

* Fixed ADMM updates that biased soft targets and could report convergence too
  early.
* Fixed ranges around negative means and stabilized entropy/KL updates at small
  `lambda`.

# regrake 1.0.0

* Initial CRAN release hopefully.
* Formula interface for specifying constraints: `rr_exact()`, `rr_l2()`,
  `rr_kl()`, `rr_mean()`, `rr_var()`, `rr_quantile()`, `rr_range()`,
  `rr_between()`.
* ADMM solver following Barratt et al. (2021).
* Six population data formats supported.