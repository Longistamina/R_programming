# In t-test paired, we compare the values in 2 different time points only: before ~ after
# But what if we have more than that? For example: time1, time2, time3, time4, ...

# => parametric:     ANOVA REPEATED MEASURES
# => non-parametric: Friedman test

library(tidyverse)
library(stats)

############################
## Create demo data frame ##
############################

# set seed for reproducibility
set.seed(42)

# Simulate data for 10 subjects measured at 4 time points
demo_data <- data.frame(
    "subject" = factor(1:20),
    "T1" = rnorm(20, mean = 52, sd = 3),  # T1
    "T2" = rnorm(20, mean = 60, sd = 3),  # T2
    "T3" = rnorm(20, mean = 68, sd = 3),  # T3
    "T4" = rnorm(20, mean = 75, sd = 3)   # T4
) %>% pivot_longer(
    cols = T1:T4,            # columns to pivot
    names_to = "time",       # new column with original column names
    values_to = "response"   # new column with values
) %>% arrange(time)

head(demo_data, 8)
#   subject time  response
# 1 1       T1        56.1
# 2 1       T2        59.1
# 3 1       T3        68.6
# 4 1       T4        73.9
# 5 2       T1        50.3
# 6 2       T2        54.7
# 7 2       T3        66.9
# 8 2       T4        75.6


#------------------------------------------------------------------------------------------------------------------#
#------------------------------------ Parametric: ANOVA Repeated Measures -----------------------------------------#
#------------------------------------------------------------------------------------------------------------------#

# What is ANOVA Repeated Measures: https://www.youtube.com/watch?v=SqWeHRvWQZ0&t=700s

# ANOVA Repeated Measures requires 2 key assumptions:
## 1) Normality: the data in each group (time point) must be normally distributed (shapiro.test())
## 2) Sphericity: the variances of the differences between all combinations of related groups (levels) should be equal (mauchly.test())


###############################################################
## Step 0: Create a repeated measure anova model using aov() ##
###############################################################

aov_repeated <- aov(
    formula = response ~ time + Error(subject/time),
    data = demo_data
)
# response ~ time: The dependent variable response is modeled as a function of the within-subject factor time.
# Error(subject/time): Specifies that subject is a random effect and time is nested within subject.


# View the summary of the ANOVA
summary(aov_repeated)
# Error: subject:time
#           Df Sum Sq Mean Sq F value Pr(>F)    
# time       3   6027  2009.0   220.3 <2e-16 ***
# Residuals 57    520     9.1   

## A small p-value (e.g., < 0.05) for the time factor suggests significant differences in the response across different time points.

## Here, p-value < 2e-16 < 0.05 => significant difference
## => Can do post-hoc analysis

####################################################################################################
## Step 1: check for normality "the data in each group (time point) must be normally distributed" ##
####################################################################################################

for (time_point in unique(demo_data$time)) {
    test_vector = filter(demo_data, time == time_point)$response
    p_value = paste("p-value:", shapiro.test(test_vector)$p.value)
    cat("Shapiro test for normality", "__", time_point, "__", p_value, "\n")
}

# Shapiro test for normality __ T1 __ p-value: 0.285383709665619 
# Shapiro test for normality __ T2 __ p-value: 0.929701915396277 
# Shapiro test for normality __ T3 __ p-value: 0.064746219067075 
# Shapiro test for normality __ T4 __ p-value: 0.13233019061313 

## All groups (time points) respect normal distribution (p-value > 0.05)
## => Passed

## If not pass, switch to non-parametric test


##################################
## Step 2: Check for Sphericity ##
##################################

# demo_data must be arranged by time_point like this for matrix conversion
#   subject time  response
# 1 1       T1        56.1
# 2 2       T1        50.3
# 3 3       T1        53.1
# 4 4       T1        53.9
# 5 5       T1        53.2
# 6 6       T1        51.7
#          ....
#           T2
#           T2
#          ....
#           T4
#           T4

data_matrix = matrix(
    data = demo_data$response,
    nrow = length(unique(demo_data$subject)),
    ncol = length(unique(demo_data$time))
)

# Perform mauchly test
mauchly.test(lm(data_matrix ~ 1), X = ~1) # p-value = 0.373

# p > 0.05: Accept H₀ - sphericity assumption is satisfied; use uncorrected ANOVA results
# p ≤ 0.05: Reject H₀ - sphericity assumption is violated; apply corrections

## So here p-value > 0.05
## => Passed


###############################
## Step 3: post-hoc analysis ##
###############################

# use pair-wise t-test with bonferroni adjust method

# conda install -c conda-forge r-rstatix
# install.packages("rstatix")

library(rstatix)

# use pairwise_t_test from rstatix to perform pair-wise comparison
posthoc_result = pairwise_t_test(
    formula = response ~ time,
    data = demo_data,
    paired = TRUE,
    p.adjust.method = "bonferroni",
    pool.sd = FALSE,
    detailed = TRUE # display detailed information
)
posthoc_result
#   estimate .y.      group1 group2    n1    n2 statistic        p    df conf.low
# *    <dbl> <chr>    <chr>  <chr>  <int> <int>     <dbl>    <dbl> <dbl>    <dbl>
# 1    -8.22 response T1     T2        20    20     -7.93 1.91e- 7    19   -10.4 
# 2   -15.5  response T1     T3        20    20    -16.9  6.62e-13    19   -17.4 
# 3   -23.4  response T1     T4        20    20    -25.4  3.88e-16    19   -25.3 
# 4    -7.30 response T2     T3        20    20     -7.22 7.44e- 7    19    -9.41
# 5   -15.2  response T2     T4        20    20    -16.9  6.57e-13    19   -17.0 
# 6    -7.86 response T3     T4        20    20     -7.18 8.04e- 7    19   -10.1


#### Plot the post-hoc result using ggplot ####
df_posthoc = data.frame(
    "Pairs" = paste(posthoc_result$group1, posthoc_result$group2, sep = "-"),
    "lower" = posthoc_result$conf.low,
    "upper" = posthoc_result$conf.high
)

df_posthoc
#  Pairs      lower      upper
# 1 T1-T2 -10.392435  -6.052191
# 2 T1-T3 -17.440832 -13.597291
# 3 T1-T4 -25.300873 -21.453369
# 4 T2-T3  -9.412285  -5.181212
# 5 T2-T4 -17.030661 -13.278955
# 6 T3-T4 -10.148813  -5.567306

ggplot(data = df_posthoc, aes(x = Pairs)) +
geom_errorbar(aes(ymin = lower, ymax = upper), lwd = 1, color = "#31a354") +
geom_hline(yintercept = 0, color = "red", lwd = 2, linetype = "dashed") +
labs(y = "Differences in mean level within each group",
    x = "Pairs",
    title = "Pairwise t-test paired post-hoc analysis with bonferroni correction",
    subtitle = "95% family-wise confidence level") +
coord_flip() +
theme(plot.title = element_text(color = "#a65628", size = 30, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 20, face = "bold", hjust = 0.5),
        axis.text = element_text(color="black",size=20),
        axis.title = element_text(color = "#2c7fb8", size = 20, face = "bold", margin = margin(t = 15, r = 15)),
        axis.line=element_blank(),
        legend.key= element_rect(color="white",fill="white")
)


#-------------------------------------------------------------------------------------------------------------------------#
#--------------------------------- Non-parametric: Friedman test Repeated Measures ---------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#

# When the assumptions for ANOVA repeated measures are not satisfied => Use Friedman test as a non-parametric counterpart
# Friedman test requires no parametric assumptions

# What is Friedman test: https://www.youtube.com/watch?v=2moNzzkkZwU

#########################
## Run friedman.test() ##
#########################

## Using parameters y, groups and blocks
friedman.test(
    y = demo_data$response,
    groups = demo_data$time, # the variable representing the different treatments/conditions (here, time)
    blocks = demo_data$subject # the variable representing the blocks (here, subject)
)

## Using formula
friedman.test(
    formula = response ~ time | subject, # y ~ groups | blocks
    data = demo_data
)
#         Friedman rank sum test
# data:  response and time and subject
# Friedman chi-squared = 56.46, df = 3, p-value = 3.351e-12

## p-value = 3.351e-12 < 0.05
## => There is significance difference between groups
## => Run post-hoc analysis with pair-wise wilcoxon signed rank test

## Otherwise, if p-value > 0.05, then no significant difference, and no need for posthoc analysis


#######################
## Post-hoc analysis ##
#######################

# conda install -c conda-forge r-rstatix
# install.packages("rstatix")
library(rstatix)

## use pairwise_wilcox_test with paired = TRUE, and adjust method = "bonferroni"
posthoc_result = pairwise_wilcox_test(
    formula = response ~ time, 
    data = demo_data,
    paired = TRUE, 
    p.adjust.method = "bonferroni",
    detailed = TRUE
)
posthoc_result
#   estimate .y.    group1 group2    n1    n2 statistic       p conf.low conf.high
# 1    -5.95 respo… T1     T2        20    20         1 3.81e-6    -7.75     -4.37
# 2   -14.8  respo… T1     T3        20    20         0 1.91e-6   -16.5     -13.3 
# 3   -21.7  respo… T1     T4        20    20         0 1.91e-6   -23.3     -20.0 
# 4    -8.66 respo… T2     T3        20    20         1 3.81e-6   -11.4      -6.02
# 5   -15.8  respo… T2     T4        20    20         0 1.91e-6   -17.3     -14.3 
# 6    -7.02 respo… T3     T4        20    20         5 1.91e-5    -9.03     -4.72


## plot the post-hoc analysis result using ggplot ##
df_posthoc = data.frame(
    "Pairs" = paste(posthoc_result$group1, posthoc_result$group2, sep = "-"),
    "lower" = posthoc_result$conf.low,
    "upper" = posthoc_result$conf.high
)

df_posthoc
#   Pairs      lower      upper
# 1 T1-T2  -7.747849  -4.366879
# 2 T1-T3 -16.526376 -13.276344
# 3 T1-T4 -23.255002 -20.001711
# 4 T2-T3 -11.421704  -6.021854
# 5 T2-T4 -17.254706 -14.267470
# 6 T3-T4  -9.034708  -4.719431

ggplot(data = df_posthoc, aes(x = Pairs)) +
geom_errorbar(aes(ymin = lower, ymax = upper), lwd = 1, color = "#31a354") +
geom_hline(yintercept = 0, color = "red", lwd = 2, linetype = "dashed") +
labs(y = "Differences in mean level within each group",
    x = "Pairs",
    title = "Pairwise wilcoxon signed rank test post-hoc analysis with bonferroni correction",
    subtitle = "95% family-wise confidence level") +
coord_flip() +
theme(plot.title = element_text(color = "#a65628", size = 30, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 20, face = "bold", hjust = 0.5),
        axis.text = element_text(color="black",size=20),
        axis.title = element_text(color = "#2c7fb8", size = 20, face = "bold", margin = margin(t = 15, r = 15)),
        axis.line=element_blank(),
        legend.key= element_rect(color="white",fill="white")
)
