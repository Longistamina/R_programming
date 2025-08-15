# mapply.R ------------------------------------------------------------
# Purpose : Multivariate version of sapply(); maps over multiple inputs
#           in parallel.
# --------------------------------------------------------------------

# ── Example: simulate normal samples with varying n, mean, sd ────────
set.seed(42)
ns   <- c(5, 10, 20)
mus  <- c(0,  1,  2)
sds  <- c(1,  1,  2)

samples <- mapply(
  FUN  = rnorm,
  n    = ns,
  mean = mus,
  sd   = sds,
  SIMPLIFY = FALSE
)
print(samples)

# ── Compute sample means in one shot ─────────────────────────────────
sample_means <- sapply(samples, mean)
print(sample_means)
# --------------------------------------------------------------------