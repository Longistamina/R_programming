# lapply.R ------------------------------------------------------------
# Purpose : Show lapply() on lists / atomic vectors,
#           always returning a list of equal length.
# --------------------------------------------------------------------

# ── Setup: a named list of numeric vectors ───────────────────────────
lst <- list(
  groupA = rpois(6, lambda = 5),
  groupB = rpois(6, lambda = 10),
  groupC = rpois(6, lambda = 20)
)
print(lst)

# ── 1. Element-wise mean ─────────────────────────────────────────────
means <- lapply(lst, mean)
print("Mean of each element:")
print(means)

# ── 2. Quantiles per element ─────────────────────────────────────────
quants <- lapply(lst, quantile, probs = c(.25, .5, .75))
print("25%, 50%, 75% quantiles per element:")
print(quants)
# --------------------------------------------------------------------