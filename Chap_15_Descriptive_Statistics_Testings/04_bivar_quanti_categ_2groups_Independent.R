library(tidyverse)
library(stats)

data(airquality)
head(airquality)
#   Ozone Solar.R Wind Temp Month Day
# 1    41     190  7.4   67     5   1
# 2    36     118  8.0   72     5   2
# 3    12     149 12.6   74     5   3
# 4    18     313 11.5   62     5   4
# 5    NA      NA 14.3   56     5   5
# 6    28      NA 14.9   66     5   6

## Let's compare the temperature of Month 5 and Month 9
temp_month_5 = airquality %>%
    filter(Month == 5) %>%
    select(Temp) %>%
    pull() # Use pull() to return the Temp column as a vector

temp_month_9 = airquality %>%
    filter(Month == 9) %>%
    select(Temp) %>%
    {. <- unlist(as.vector(.))} # If do this method, must have unlist() since as.vector() returns a list, not a vector


# p-value > 0.05: two groups have NO sigificant difference
# p-value < 0.05: two groups HAVE significant difference


#------------------------------------------------------------------------------------------#
#------------- Parametric: T-Test for Two Independent Groups comparasion ------------------#
#------------------------------------------------------------------------------------------#

# What is t-test: https://www.youtube.com/watch?v=VekJxtk4BYM

# To compare 2 quantitative groups, we can use t-test independent
# Condition: both groups must be normally distributed (use shapiro test)

########################
## Test for normality ##
########################

shapiro.test(temp_month_5) # p-value = 0.1349 (normality)
shapiro.test(temp_month_9) # p-value = 0.1831 (normality)


###########################################################
## use t.test(x, y, paired = F) for 2 independent groups ##
###########################################################

t.test(temp_month_5, temp_month_9, paired = F, alternative = "two.sided") # two-sided test

#         Welch Two Sample t-test

# data:  temp_month_5 and temp_month_9
# t = -5.7906, df = 56.081, p-value = 3.309e-07
# alternative hypothesis: true difference in means is not equal to 0
# 95 percent confidence interval:
#  -15.278567  -7.424659
# sample estimates:
# mean of x mean of y 
#  65.54839  76.90000 

# As we can see, p-value = 3.309e-07
# => temperature of month 5 and month 9 are significantly difference
#    (in other words, the variable "month" has significant impact on "temperature")


#--------------------------------------------------------------------------------------------------------------#
#------------- Non-Parametric: Wilcoxon rank-sum Test for Two Independent Groups comparasion ------------------#
#--------------------------------------------------------------------------------------------------------------#

# This test is also called Mann-Whitney U test: https://www.youtube.com/watch?v=LcxB56PzylA

# It is a rank-based test, so less dependent on normality

# If the two samples are symmetry (have the same shape of distribution)
# => the result of Wilcoxon rank-sum test will represent the location shift (different distribution)
# => otherwise, it will represent only the difference in median of two samples

################################################################################
## Draw overlapped geom_density() to check simmilarity of distribution shapes ##
################################################################################

df_temp_month_5_9 = airquality %>%
    select(Temp, Month) %>%
    filter(Month == 5 | Month == 9)

ggplot(data = df_temp_month_5_9) +
    geom_density(alpha = 0.1, lwd = 1.5, aes( x = Temp, fill = factor(Month), color = factor(Month))) + 
    scale_fill_brewer(palette = "Dark2", name = "Month") +
    scale_color_brewer(palette = "Dark2", name = "Month") +
    theme(
        legend.position = "right", # can set legend.postion = "none" to remove legend from the plot
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )

####################################
## Perform Wilcoxon rank sum test ##
####################################

wilcox.test(temp_month_5, temp_month_9, paired = F, alternative = "two.sided")

#         Wilcoxon rank sum test with continuity correction

# data:  temp_month_5 and temp_month_9
# W = 132.5, p-value = 1.641e-06
# alternative hypothesis: true location shift is not equal to 0

# Warning message:
# In wilcox.test.default(temp_month_5, temp_month_9, paired = F, alternative = "two.sided") :
#   cannot compute exact p-value with ties


# NOTE: There are tied-rank values in the data (has the same rank) => cannot compute exact p-value
# => use Kolmogorov–Smirnov Test


#---------------------------------------------------------------------------------------------------------------#
#------------- Non-Parametric: Kolmogorov–Smirnov Test for Two Independent Groups comparasion ------------------#
#---------------------------------------------------------------------------------------------------------------#

ks.test(temp_month_5, temp_month_9, alternative = "two.sided", exact = TRUE)

#         Exact two-sample Kolmogorov-Smirnov test

# data:  temp_month_5 and temp_month_9
# D = 0.57419, p-value = 2.425e-05
# alternative hypothesis: two-sided

# No more Warning
