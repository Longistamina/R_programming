# tapply.R ------------------------------------------------------------
# Purpose : Apply a function to subsets of a vector defined by factor(s).
# --------------------------------------------------------------------

data(mtcars)

# ── 1. Mean mpg by number of cylinders ───────────────────────────────
mpg_by_cyl <- tapply(mtcars$mpg, INDEX = mtcars$cyl, FUN = mean)
print(mpg_by_cyl)

# ── 2. Median hp by cylinder + transmission (two factors) ────────────
hp_by_cyl_am <- tapply(
  X      = mtcars$hp,
  INDEX  = list(cyl = mtcars$cyl, am = mtcars$am),
  FUN    = median
)
print(hp_by_cyl_am)
# --------------------------------------------------------------------