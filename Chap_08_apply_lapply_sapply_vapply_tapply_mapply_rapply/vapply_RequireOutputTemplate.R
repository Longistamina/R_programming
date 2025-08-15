# vapply.R ------------------------------------------------------------
# Purpose : Safe version of sapply(); requires explicit output template.
# --------------------------------------------------------------------

lst <- list(
  sample1 = rnorm(8),
  sample2 = rnorm(8, 2),
  sample3 = rnorm(8, 5)
)

# ── 1. Mean (expects numeric(1) from each call) ──────────────────────
v_means <- vapply(lst, mean, numeric(1))
print(v_means)

# ── 2. SD rounded to 2 decimals (still numeric(1)) ───────────────────
v_sd <- vapply(lst, function(x) round(sd(x), 2), numeric(1))
print(v_sd)
# --------------------------------------------------------------------