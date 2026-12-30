# ===========================================================
# FACTORS OF EXPERIMENTAL DESIGN
# ============================================================
# Distributions
distributions <- c("cauchy", "exp", "pois", "discreteunif", "betabinomial")
# Sample sizes
sizes <- c(20, 50, 100, 250, 500, 1000)
# Quantile levels
quantiles <- c(0.05, 0.25, 0.50, 0.75, 0.95)
# Betabinomial distribution
library(extraDistr)
# Quantile function for the betabinomial distribution
qbbinom <- function(p, size, alpha, beta) {
  sapply(p, function(prob) {
    values <- 0:size
    F <- pbbinom(values, size = size,
                 alpha = alpha, beta = beta)
    values[which(F >= prob)[1]]
  })
}
# ============================================================
# TRUE POPULATION VALUE
# ============================================================
true_quantile <- function(dist, p){
  switch(dist,
    "cauchy" =
      qcauchy(p, location = 0, scale = 1),
    "exp" =
      qexp(p, rate = 1),
    "pois" =
      qpois(p, lambda = 5),
    "discreteunif" =
      round(qunif(p, min = 0.5, max = 6.5)),
    "betabinomial" =
      qbbinom(p, size = 10, alpha = 2, beta = 3)
  )
}
# ============================================================
# SAMPLE GENERATION
# ============================================================
generate_sample <- function(dist, n){
  switch(dist,
    "cauchy" = rcauchy(n),
    "exp" = rexp(n),
    "pois" = rpois(n, lambda = 5),
    "discreteunif" = sample(1:6, size = n, replace = TRUE),
    "betabinomial" = rbbinom(n, size = 10, alpha = 2, beta = 3)
  )
}
# ============================================================
# ASYMPTOTIC METHOD
# Equations 2, 3, and 6
# ============================================================ 
CI_asymptotic <- function(x, p, alpha = 0.05) {
  n <- length(x)
  # Sample quantile (Hyndman and Fan, type 8)
  q <- quantile(x, probs = p, type = 8,  names = FALSE)
  # Silverman bandwidth
  h <- bw.nrd0(x)
  # Epanechnikov parabolic kernel
  u <- (q - x)/h
  K <- (3/4)*(1 - u^2)*(abs(u) <= 1)
  #  Estimation of the probability density at the quantile
  fhat <- sum(K)/(n*h)
  # Standard normal critical value
  z <- qnorm(1 - alpha/2)
  # Asymptotic standard error
  SE <- sqrt(p*(1-p)/(n*fhat^2))
  # Confidence interval limits
  LL <- q - z*SE
  UL <- q + z*SE
  c(Estimate = q, LL = LL, UL = UL)
}
# ============================================================
# STANDARD BINOMIAL METHOD
# Exact binomial distribution (Equations 7, 8, and 9)
# ============================================================
CI_binomial <- function(x, p, alpha = 0.05){
  n <- length(x)
  xs <- sort(x)
  q <- quantile(x, probs = p, type = 8, names = FALSE)
  confidence_level <- 1 - alpha
  candidates <- expand.grid(
    r = 0:n,
    s = 1:(n + 1)
  )
  candidates <- candidates[candidates$s > candidates$r, ]
  candidates$coverage <-
  pbinom(candidates$s - 1, n, p) - pbinom(candidates$r - 1, n, p)
  candidates <- candidates[candidates$coverage >= confidence_level, ]
  candidates$excess <- candidates$coverage - confidence_level
  candidates$width <- candidates$s - candidates$r
  candidates <- candidates[order(candidates$excess, candidates$width), ]
  chosen <- candidates[1, ]
  LL <- if(chosen$r == 0)
    -Inf
  else
    xs[chosen$r]
  UL <- if(chosen$s == n + 1)
    Inf
  else
    xs[chosen$s]
  c(Estimate = q, LL = LL, UL = UL, Coverage = chosen$coverage)
}
# ============================================================
# BINOMIAL-WILSON METHOD (Equation 10)
# ============================================================
CI_Wilson <- function(x, p, alpha = 0.05){
  n <- length(x)
  # Sample quantile
  q <- quantile(x, probs = p, type = 8, names = FALSE)
  # Theoretical position of the type-8 quantile
  i <- 1/3 + p*(n + 1/3)
  phat <- i/n
  z <- qnorm(1 - alpha/2)
  denominator <- 2*(n + z^2)
  center <- 2*n*phat + z^2
  sq_root <- z*sqrt(4*n*phat*(1-phat) + z^2)
  LL_p <- (center - sq_root)/denominator
  UL_p <- (center + sq_root)/denominator
  # Numerical safeguards
  LL_p <- max(0, LL_p)
  UL_p <- min(1, UL_p)
  LL <- quantile(x, probs = LL_p, type = 8, names = FALSE)
  UL <- quantile(x, probs = UL_p, type = 8, names = FALSE)
  c( Estimate = q, LL = LL, UL = UL, LL_p = LL_p, UL_p = UL_p)
}
# ============================================================
# CLASSICAL PERCENTILE BOOTSTRAP (n-out-of-n)
# ============================================================
CI_boot_n <- function( x, p, alpha = 0.05, B = 1000){
  n <- length(x)
  # Sample quantile
  q <- quantile( x, probs = p,  type = 8, names = FALSE)
  # Bootstrap distribution
  boot_q <- replicate(B, {
    xb <- sample(x, size = n, replace = TRUE)
    quantile(xb, probs = p, type = 8, names = FALSE)
  })
  limits <- quantile(boot_q, probs = c(alpha/2, 1-alpha/2), type = 8, names = FALSE)
  c(Estimate = q, LL = limits[1], UL = limits[2])
}
# ============================================================
# BOOTSTRAP PERCENTILE m-out-of-n
# Jentsch and Leucht (2016)
# ============================================================
CI_boot_m <- function( x, p, alpha = 0.05, B = 1000){
 n <- length(x)
  # Subsample size
  m <- if(n <= 100){
    floor(n^0.75)
  } else {
    floor(n^0.70)
  }
  # Sample quantile
  q <- quantile(x, probs = p, type = 8, names = FALSE)
  # Bootstrap m-out-of-n
  boot_q <- replicate(B, {
    xb <- sample( x, size = m, replace = TRUE )
    quantile(xb, probs = p, type = 8, names = FALSE)
  })
  limits <- quantile(boot_q, probs = c(alpha/2, 1-alpha/2), type = 8, names = FALSE)
  # Scale correction
  factor <- sqrt(m/n)
  LL <- q - factor*(limits[2] - q)
  UL <- q - factor*(limits[1] - q)
  c(Estimate = q, LL = LL, UL = UL, m = m)
}
# ============================================================
# ONE REPLICATION: COMPARISON OF FIVE METHODS USING THE SAME SAMPLE
# ============================================================
single_replication <- function(dist, n, p,  alpha = 0.05, B = 1000){
  x <- generate_sample(dist, n)
  q.true <- true_quantile(dist, p)
  ICs <- list(
    Asymptotic = CI_asymptotic(x, p, alpha),
    Binomial = CI_binomial(x, p, alpha),
    Wilson = CI_Wilson(x, p, alpha),
    Boot_n = CI_boot_n(x, p, alpha, B),
    Boot_m = CI_boot_m(x, p, alpha, B)
  )
  do.call(
 rbind,
 lapply(names(ICs), function(m){
 LL <- as.numeric(ICs[[m]]["LL"])
 UL <- as.numeric(ICs[[m]]["UL"])
 data.frame(Method = m, Coverage = as.numeric(LL <= q.true & q.true <= UL),
 Width = UL - LL)
    })
  )
}
# ============================================================
# COMPLETE MONTE CARLO SIMULATION
# ============================================================
simulate_scenario <- function(dist, n, p, R = 5000, alpha = 0.05, B = 1000){
 results <-
 do.call(
 rbind,
 replicate(R, single_replication(dist, n, p, alpha, B),
 simplify = FALSE)
)
  results
}
# ============================================================
# FUNCTION TO EVALUATE EACH SCENARIO
# ============================================================
evaluate_scenario <- function(dist, n, p, R = 5000, alpha = 0.05, B = 1000){
  q.true <- true_quantile(dist, p)
  methods <- c("Asymptotic", "Binomial", "Wilson", "Boot_n", "Boot_m")
  coverage <- matrix(0, R, length(methods))
  width <- matrix(0, R, length(methods))
  LL_matrix <- matrix(0, R, length(methods))
  UL_matrix <- matrix(0, R, length(methods))
  colnames(coverage) <- methods
  colnames(width) <- methods
  colnames(LL_matrix) <- methods
  colnames(UL_matrix) <- methods
  for(r in 1:R){
    x <- generate_sample(dist, n)
    ICs <- list(
      Asymptotic = CI_asymptotic(x,p,alpha),
      Binomial = CI_binomial(x,p,alpha),
      Wilson = CI_Wilson(x,p,alpha),
      Boot_n = CI_boot_n(x,p,alpha,B),
      Boot_m = CI_boot_m(x,p,alpha,B)
    )
    for(m in methods){
      LL <- as.numeric(ICs[[m]]["LL"])
      UL <- as.numeric(ICs[[m]]["UL"])
      coverage[r,m] <- LL <= q.true & q.true <= UL
      width[r,m] <- UL - LL
      LL_matrix[r,m] <- LL
      UL_matrix[r,m] <- UL
    }
  }
  Mean_coverage <- colMeans(coverage)
  ACE <- abs(Mean_coverage - (1 - alpha))
# Mean Confidence Interval Width with replacement of infinite limits
MCIW <- sapply(methods, function(m) {
  LL <- LL_matrix[, m]
  UL <- UL_matrix[, m]
  # Minimum finite lower limit
  min_LL <- if (any(is.finite(LL))) {
    min(LL[is.finite(LL)])
  } else NA_real_
  # Maximum finite upper limit
  max_UL <- if (any(is.finite(UL))) {
    max(UL[is.finite(UL)])
  } else NA_real_
  # Replace infinite limits
  if (is.finite(min_LL)) {
    LL[is.infinite(LL)] <- min_LL
  }
  if (is.finite(max_UL)) {
    UL[is.infinite(UL)] <- max_UL
  }
  # Mean width after replacement
  if (all(is.finite(LL)) && all(is.finite(UL))) {
    mean(UL - LL)
  } else NA_real_
})
  Min_CIW <- apply(width, 2, function(x) {
    if (any(is.finite(x))) min(x[is.finite(x)]) else NA_real_})
  Max_CIW <- apply(width, 2, function(x) {
    if (any(is.finite(x))) max(x[is.finite(x)]) else NA_real_})
  N_Inf <- colSums(is.infinite(width))
  N_Inf_LL <- colSums(is.infinite(LL_matrix))
  N_Inf_UL <- colSums(is.infinite(UL_matrix))
  result <- rbind(
    Mean_coverage = Mean_coverage,
    ACE = ACE, # Absolute Coverage Error
    MCIW = MCIW, # Mean Confidence Interval Width
    Min_CIW = Min_CIW, # Minimum Confidence Interval Width
    Max_CIW = Max_CIW, # Maximum Confidence Interval Width
    N_Inf = N_Inf, # Number of infinite-width confidence intervals
    N_Inf_LL = N_Inf_LL, # Number of infinite lower limits
    N_Inf_UL = N_Inf_UL # Number of infinite upper limits
  )
  result
 # round(result, 4)
}
# ============================================================
# SEED FOR REPRODUCIBILITY
# ============================================================
set.seed(12345)
# ============================================================
# SIMULATION EXECUTION
# ============================================================
# Select the type of distribution, sample size, and quantile order, highlighted in yellow, for each simulation
# dist = "cauchy", "exp", "pois", "discreteunif", "betabinomial"
# n = 20, 50, 100, 250, 500, 1000
# p = 0.05, 0.25, 0.5, 0.75, 0.95
evaluate_scenario(dist = "betabinomial", n = 20, p = 0.95, R = 5000, B = 1000)
