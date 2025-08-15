# sapply.R ------------------------------------------------------------
# Purpose : Like lapply() but attempts to simplify the result to
#           vector / matrix / array when possible.
# --------------------------------------------------------------------

# ── Re-use the list from lapply.R ────────────────────────────────────
lst <- list(
  groupA = rpois(6, 5),
  groupB = rpois(6, 10),
  groupC = rpois(6, 20)
)

# ── 1. Means (simplifies to numeric vector) ──────────────────────────
smeans <- sapply(lst, mean)
print(smeans)

# ── 2. Range (simplifies to 2 × n matrix) ────────────────────────────
srng <- sapply(lst, range)
print(srng)

# ── 3. Force non-simplification with simplify = FALSE ────────────────
nosimp <- sapply(lst, mean, simplify = FALSE)
print(nosimp)
# --------------------------------------------------------------------