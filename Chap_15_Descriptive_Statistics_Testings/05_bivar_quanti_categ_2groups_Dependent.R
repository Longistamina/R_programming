# Example of 2 dependent groups: compare the weight of the same obesity patient group before and after treatment

# 2 groups must have the same sample size

library(tidyverse)
library(stats)


# Mouse weight before and after treatment
before <- c(200.1, 190.9, 192.7, 213, 241.4, 196.9, 172.2, 185.5, 205.2, 193.7)
after <- c(392.9, 393.2, 345.1, 393, 434, 427.9, 422, 383.9, 392.3, 352.2)

before_tied <- c(200.1, 190.9, 200.1, 192.7, 190.9, 241.4, 196.9, 172.2, 185.5)
after_tied <- c(200.1, 190.9, 345.1, 393, 434, 392.9, 393.2, 422, 383.9)
# Both before_tied and after_tied has the same values 200.1 and 190.9 => tied-rank values


# p-value > 0.05: two groups have NO sigificant difference
# p-value < 0.05: two groups HAVE significant difference


#--------------------------------------------------------------------------------#
#------------ Parametric: T-Test Paired for 2 dependent groups ------------------#
#--------------------------------------------------------------------------------#

# # What is t-test: https://www.youtube.com/watch?v=VekJxtk4BYM

# To conduct t-test paired, the difference between two groups must be normally distributed

#######################################
## Check for normality of difference ##
#######################################

shapiro.test(after - before) # p-value = 0.6141 (respect normality)


##################################################
## t-test paired using t.test(x, y, paired = T) ##
##################################################

# Perform paired t-test
t.test(before, after, paired = TRUE, alternative = "two.sided") # p-value = 6.2e-09

# p-value < 0.05 means the difference in weight before and after the treatment is significant (the treatment is effective)


#------------------------------------------------------------------------------------------------#
#------------ Non-Parametric: Wilcoxon Signed Rank test for 2 dependent groups ------------------#
#------------------------------------------------------------------------------------------------#

# What is wilcoxon signed rank test: https://www.youtube.com/watch?v=NZsL2eDQiDQ

wilcox.test(before, after, paired = T, alternative = "two.sided") # p-value = 0.001953 < 0.05
                                                                  # No warning


## Test with tied-rank values ##
wilcox.test(before_tied, after_tied, paired = T, alternative = "two.sided", exact = T) # p-value = 0.02249
# Warning message:
# In wilcox.test.default(before_tied, after_tied, paired = T, alternative = "two.sided",  :
#   cannot compute exact p-value with zeroes


#-----------------------------------------------------------------------------------------------#
#------------ Non-Parametric: Sign Test for 2 dependent groups with many ties ------------------#
#-----------------------------------------------------------------------------------------------#

# what is sign test: https://www.youtube.com/watch?v=8tLSanSZoe4

##################################################
## Using library rstatix package (if available) ##
##################################################

# conda install -c conda-forge r-rstatix
# install.packages("rstatix")

library(rstatix)
df_before_after = data.frame(
    "before" = before,
    "after" = after
) %>% pivot_longer(
    cols = c("before", "after"),
    names_to = "time",
    values_to = "weight"
)

sign_test(
    formula = weight ~ time,
    data = df_before_after
)
#   .y.    group1 group2    n1    n2 statistic    df       p
# 1 weight after  before    10    10        10    10 0.00195

# p-value = 0.00195
# (NO WARNING)


######################################################################
## Perform sign test manually using binom.test() from stats package ##
######################################################################

diff_before_after <- after_tied - before_tied

diff_positive <- sum(diff_before_after > 0)  # Count the positive differences
diff_negative <- sum(diff_before_after < 0)  # Count the negative differences
diff_non_zero <- diff_positive + diff_negative # Count the non-zero differences

binom.test(
    x = min(diff_positive, diff_negative),
    n = diff_non_zero,
    p = 0.5
)

# p-value = 0.01563
# (NO WARNING)

# This means the probability of diff_positive or diff_negative count among diff_non_zero count is significantly different from 0.5
# => The treatment has significant impact


## Logic of this test ##
# When we apply any treatment, we always expect that the outcome should be significantly different from the previous status
# For example, for obesity drug, we expect that the weight after treatment will be decreased
# So, we also expect that the probabilty of patient with weight changes will differ from 0.5
# (because if 50% of the patient with treatment exposes no change in weight, the drug effectiveness is very doubtful)
# We also ignore the zero-change case (no change in weight) since they give no useful information
# So, count the diff_positive and diff_non_zero
#     then perform binom.test() to test if the probability diff_positive/diff_non_zero differs from 0.5