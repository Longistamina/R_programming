# ====================================================================
#               CHI-SQUARE TEST: CORE IDEAS AND FORMULA
# ====================================================================

# OVERVIEW:
#     The Chi-Square test compares OBSERVED frequencies with EXPECTED 
#     frequencies to determine if there's a significant difference 
#     between what we actually observe and what we would expect by chance.

# --------------------------------------------------------------------

# TWO MAIN TYPES:

#     1. GOODNESS OF FIT TEST:
#        - Tests if sample data fits a specific distribution
#        - Example: Do dice rolls follow uniform distribution?

#     2. TEST OF INDEPENDENCE:
#        - Tests if two categorical variables are related
#        - Example: Is gender related to product preference?

# --------------------------------------------------------------------

# CORE CONCEPT:
#     • Small Chi-Square value = observed matches expected well
#     • Large Chi-Square value = significant difference exists

# --------------------------------------------------------------------

# THE CHI-SQUARE FORMULA:

#     χ² = Σ [(O - E)² / E]

#     Where:
#         χ² = Chi-square test statistic
#         Σ  = Sum symbol (add up all calculations)
#         O  = Observed frequency (actual data count)
#         E  = Expected frequency (theoretical count under H₀)

# --------------------------------------------------------------------

# EXPECTED FREQUENCY FORMULA:

#     For Independence Test:
#         E = (Row Total × Column Total) / Grand Total

#     For Goodness of Fit:
#         E = n × p
#         Where: n = sample size, p = expected probability

# --------------------------------------------------------------------

# DEGREES OF FREEDOM:

#     Independence Test:
#         df = (number of rows - 1) × (number of columns - 1)

#     Goodness of Fit Test:
#         df = number of categories - 1

# --------------------------------------------------------------------

# STEP-BY-STEP PROCESS:

#     1. STATE HYPOTHESES:
#        H₀: No relationship exists (variables are independent)
#        H₁: Relationship exists (variables are dependent)

#     2. CALCULATE EXPECTED FREQUENCIES:
#        Use appropriate formula based on test type

#     3. COMPUTE CHI-SQUARE STATISTIC:
#        Apply χ² = Σ [(O - E)² / E] formula

#     4. DETERMINE DEGREES OF FREEDOM:
#        Use appropriate df formula

#     5. FIND CRITICAL VALUE:
#        Look up χ² critical value in table or use p-value

#     6. MAKE DECISION:
#        If χ² > critical value: Reject H₀
#        If χ² ≤ critical value: Fail to reject H₀

# --------------------------------------------------------------------

# IMPORTANT ASSUMPTIONS:

#     ✓ Data must be FREQUENCIES/COUNTS (not percentages)
#     ✓ Categories are MUTUALLY EXCLUSIVE
#     ✓ Observations are INDEPENDENT
#     ✓ Expected frequency ≥ 5 in at least 80% of cells
#     ✓ Sample size should be reasonably large

# --------------------------------------------------------------------

# TEST CHARACTERISTICS:

#     • Always a RIGHT-TAILED TEST
#     • Test statistic is always positive (due to squaring)
#     • Only reject H₀ when χ² is large
#     • Non-parametric test (no normality assumption)

# --------------------------------------------------------------------

# INTERPRETATION:

#     p-value < α (usually 0.05):
#         Reject H₀ → Significant relationship exists (dependent)

#     p-value ≥ α:
#         Fail to reject H₀ → No significant relationship (independent)

# --------------------------------------------------------------------

# EXAMPLE CALCULATION:

#     Observed vs Expected for 2×2 table:
    
#     |        | Category A | Category B | Total |
#     |--------|------------|------------|-------|
#     | Group 1|     20     |     30     |   50  |
#     | Group 2|     15     |     35     |   50  |
#     | Total  |     35     |     65     |  100  |

#     Expected frequencies:
#     E₁₁ = (50 × 35)/100 = 17.5
#     E₁₂ = (50 × 65)/100 = 32.5
#     E₂₁ = (50 × 35)/100 = 17.5
#     E₂₂ = (50 × 65)/100 = 32.5

#     χ² = (20-17.5)²/17.5 + (30-32.5)²/32.5 + 
#          (15-17.5)²/17.5 + (35-32.5)²/32.5
#        = 0.357 + 0.192 + 0.357 + 0.192 = 1.098

#     df = (2-1) × (2-1) = 1

# ====================================================================

# reference video: https://www.youtube.com/watch?v=rpKzq64GA9Y

library(tidyverse)
library(stats)

df_chol = read.csv("7.R_Rstudio/Chap_15_Descriptive_Statistics_Testings/data_chap_15/chol.txt", sep = " ")

head(df_chol)
#   AGE HEIGHT WEIGHT CHOL  SMOKE BLOOD  MORT
# 1  20    176     77  195 nonsmo     b alive
# 2  53    167     56  250 sigare     o  dead
# 3  44    170     80  304 sigare     a  dead
# 4  37    173     89  178 nonsmo     o alive
# 5  26    170     71  206 sigare     o alive
# 6  41    165     62  284 sigare     o alive


# Create contingency (frequency) table of categorical variables SMOKE and MORT
table_smoke_mort = table(
    df_chol %>% select(SMOKE, MORT)
)

head(table_smoke_mort)
#         MORT
# SMOKE    alive dead
#   nonsmo    45    4
#   pipe      38    4
#   sigare    93   16


##################
## chisq.test() ##
##################

# H₀: Smoking habit and mortality status are independent (no relationship)
# H₁: There is a relationship between smoking habit and mortality

chisq.test(table_smoke_mort)
# p-value = 0.4344 > 0.05
# => fail to reject H₀
# => Smoking habit and mortality status are independent (no relationship)

## ATTENTION: the input of chisq.test() must be a contingency table