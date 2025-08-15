# apply.R -------------------------------------------------------------
# Purpose : Illustrate apply() for row- and column-wise operations on matrices/
#           data frames.
# --------------------------------------------------------------------

# ── Setup ────────────────────────────────────────────────────────────
set.seed(123)
mat <- matrix(rnorm(20), nrow = 5)   # 5 × 4 numeric matrix
colnames(mat) <- paste0("V", 1:4)
print(mat)

# ── 1. Column means (MARGIN = 2) ─────────────────────────────────────
col_means <- apply(mat, MARGIN = 2, FUN = mean)
print("Column means:")
print(col_means)

# ── 2. Row sums (MARGIN = 1) ─────────────────────────────────────────
row_sums <- apply(mat, 1, sum)
print("Row sums:")
print(row_sums)

# ── 3. Custom function: range per column ────────────────────────────
col_range <- apply(mat, 2, function(x) range(x))
print("Min / Max per column:")
print(col_range)
# --------------------------------------------------------------------