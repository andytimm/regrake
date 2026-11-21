# Keys encode the full nonzero column, not just the nonzero row pattern.
# Hexadecimal doubles distinguish adjacent floating-point values.
case_column_keys <- function(F, prior = NULL) {
  F <- Matrix::drop0(F)
  entries <- if (isTRUE(all(F@x == 1))) {
    F@i
  } else {
    paste(F@i, sprintf("%a", F@x), sep = "=")
  }
  starts <- F@p
  keys <- vapply(seq_len(ncol(F)), function(j) {
    first <- starts[j] + 1L
    last <- starts[j + 1L]
    if (first > last) "" else paste(entries[first:last], collapse = ";")
  }, character(1))
  if (is.null(prior)) keys else paste(keys, sprintf("%a", prior), sep = ":")
}

find_case_groups <- function(F, prior = NULL) {
  n <- ncol(F)
  if (!inherits(F, "dgCMatrix") || n < 2L) {
    return(NULL)
  }

  # On large designs, skip full key construction unless a small sample
  # suggests at least one eighth of the columns can be eliminated.
  if (n > 256L) {
    sample <- as.integer(seq(1, n, length.out = 256L))
    keys <- case_column_keys(F[, sample, drop = FALSE], prior[sample])
    if (length(unique(keys)) > 224L) {
      return(NULL)
    }
  }
  keys <- case_column_keys(F, prior)
  reps <- which(!duplicated(keys))
  if (length(reps) == n || (n > 256L && length(reps) > 7 * n / 8)) {
    return(NULL)
  }
  group <- match(keys, keys[reps])
  list(representatives = reps, group = group, count = tabulate(group, length(reps)))
}

# Project in per-case units: each group contributes count * clip(v - theta).
projection_grouped_simplex <- function(v, count, lower = 0, upper = Inf) {
  if (is.infinite(upper)) {
    o <- order(v, decreasing = TRUE)
    thresholds <- (cumsum(count[o] * v[o]) - 1) / cumsum(count[o])
    return(pmax(v - thresholds[max(which(v[o] > thresholds))], 0))
  }

  clip <- function(theta) pmin(pmax(v - theta, lower), upper)
  w <- clip(0)
  if (abs(sum(count * w) - 1) < 1e-10) {
    return(w)
  }
  breakpoints <- sort(c(v - upper, v - lower))
  left <- 1L
  right <- length(breakpoints)
  while (right - left > 1L) {
    mid <- (left + right) %/% 2L
    if (sum(count * clip(breakpoints[mid])) > 1) {
      left <- mid
    } else {
      right <- mid
    }
  }
  lo <- breakpoints[left]
  hi <- breakpoints[right]
  slo <- sum(count * clip(lo))
  shi <- sum(count * clip(hi))
  theta <- if (abs(slo - shi) < 1e-15) lo else lo + (slo - 1) / (slo - shi) * (hi - lo)
  clip(theta)
}
