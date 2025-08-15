# rapply.R ------------------------------------------------------------
# Purpose : Recursively apply a function to each element of a (nested)
#           list, optionally simplifying the result.
# --------------------------------------------------------------------

# ── Nested list with numbers and characters ──────────────────────────
nested <- list(
  a = 1:3,
  b = list(
    b1 = 4:6,
    b2 = list(
      c1 = 7,
      c2 = "text"
    )
  )
)

# ── 1. Multiply every numeric element by 10, return list ─────────────
multiplied <- rapply(
  nested,
  how = "list",
  classes = "numeric",
  f = function(x) x * 10
)
print(multiplied)

# ── 2. Collect all numeric elements into a vector ────────────────────
all_nums <- rapply(
  nested,
  classes = "numeric",
  how = "unlist",
  f = identity
)
print(all_nums)
# --------------------------------------------------------------------