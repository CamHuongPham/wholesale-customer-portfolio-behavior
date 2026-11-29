x <- customer_metrics$Frequency

x <- x[is.finite(x) & x >= 1]

if (length(x) == 0) {
  stop("No valid Frequency observations.")
}

if (any(x != floor(x))) {
  stop("Frequency must contain integer values.")
}

N <- length(x)

if (max(x) < 2) {
  stop("Frequency must contain values greater than 1.")
}

neg_loglik <- function(par, x) {
  size <- exp(par[1])
  mu <- exp(par[2])

  p_zero <- dnbinom(0, size = size, mu = mu)
  p_positive <- 1 - p_zero

  if (!is.finite(p_positive) || p_positive <= 0) {
    return(1e100)
  }

  log_prob <- dnbinom(x, size = size, mu = mu, log = TRUE) -
    log(p_positive)

  if (any(!is.finite(log_prob))) {
    return(1e100)
  }

  -sum(log_prob)
}

lower_bounds <- c(
  log_size = -8,
  log_mu = -8
)

upper_bounds <- c(
  log_size = 12,
  log_mu = log(max(x) * 100)
)

starting_sizes <- c(0.1, 1, 10, 100)

fits <- lapply(starting_sizes, function(s) {
  optim(
    par = log(c(s, mean(x))),
    fn = neg_loglik,
    x = x,
    method = "L-BFGS-B",
    lower = lower_bounds,
    upper = upper_bounds,
    hessian = TRUE
  )
})

valid_fits <- which(vapply(fits, function(z) {
  z$convergence == 0 && is.finite(z$value)
}, logical(1)))

if (length(valid_fits) == 0) {
  stop("NBD estimation failed. Inspect the data and parameter bounds.")
}

best_index <- valid_fits[
  which.min(vapply(
    fits[valid_fits],
    function(z) z$value,
    numeric(1)
  ))
]

fit <- fits[[best_index]]

size_hat <- exp(fit$par[1])
mu_hat <- exp(fit$par[2])

at_boundary <- any(
  abs(fit$par - lower_bounds) < 1e-4 |
    abs(fit$par - upper_bounds) < 1e-4
)

if (at_boundary) {
  warning(
    "An estimate is near a parameter boundary. ",
    "Inspect the estimation before interpreting the results."
  )
}

max_F <- max(x)
k <- seq_len(max_F)

p0 <- dnbinom(0, size = size_hat, mu = mu_hat)

prob_exact <- dnbinom(
  k,
  size = size_hat,
  mu = mu_hat
) / (1 - p0)

expected_exact <- N * prob_exact

tail_prob <- function(K) {
  pnbinom(
    K - 1,
    size = size_hat,
    mu = mu_hat,
    lower.tail = FALSE
  ) / (1 - p0)
}

candidates <- seq.int(2, max_F)

valid_K <- candidates[
  vapply(candidates, function(K) {
    lower_ok <- all(expected_exact[seq_len(K - 1)] >= 5)
    tail_ok <- N * tail_prob(K) >= 5

    lower_ok && tail_ok
  }, logical(1))
]

if (length(valid_K) == 0) {
  stop(
    paste(
      "Cannot form frequency groups with expected counts >= 5.",
      "Consider a different grouping strategy."
    )
  )
}

K <- max(valid_K)

observed <- c(
  vapply(
    seq_len(K - 1),
    function(j) sum(x == j),
    numeric(1)
  ),
  sum(x >= K)
)

expected <- c(
  expected_exact[seq_len(K - 1)],
  N * tail_prob(K)
)

chi_square <- sum((observed - expected)^2 / expected)

n_groups <- length(observed)

df <- n_groups - 1 - 2

if (df <= 0) {
  stop("Insufficient frequency groups for the chi-square test.")
}

p_value <- pchisq(
  chi_square,
  df = df,
  lower.tail = FALSE
)

goodness_of_fit_summary <- data.frame(
  Statistic = c(
    "Number of observations (N)",
    "Estimated size parameter (r)",
    "Estimated mean parameter (μ)",
    "Number of frequency groups",
    "Pearson's chi-square statistic (χ²)",
    "Degrees of freedom (df)",
    "p-value"
  ),
  Result = c(
    format(N, big.mark = ",", scientific = FALSE),
    sprintf("%.3f", size_hat),
    sprintf("%.3f", mu_hat),
    as.character(n_groups),
    sprintf("%.3f", chi_square),
    as.character(df),
    if (p_value < 0.001) "< 0.001" else sprintf("%.3f", p_value)
  ),
  stringsAsFactors = FALSE
)

cat("\nTable 6. Goodness-of-fit test results for the zero-truncated negative binomial distribution\n\n")

print(goodness_of_fit_summary, row.names = FALSE)

write.csv(
  goodness_of_fit_summary,
  "results/table_6_goodness_of_fit_summary.csv",
  row.names = FALSE
)
