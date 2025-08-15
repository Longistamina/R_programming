# conda install -c r-moments r-pastecs

# Descriptive statistics is very useful for univariate analysis

weight <- c(30, 34, 35, 36.5, 37.2, 80, 45, 85, 86.5, 42, 43, 55, 56.2, 57.8, 48.1, 65, 66, 67.9)

# what is descriptive statistics: https://www.youtube.com/watch?v=FzujIYo9GYo

#-------------------------------------------------------#
#--------------- Centrality Measures -------------------#
#-------------------------------------------------------#

# Centrality Measures give us a sensation about a value we are expected to observe of a data sample

mean(weight)    # 53.9
median(weight)  # 51.55

# When data contains no outliers => should use mean, otherwise use median

########################################################################
## R does not have built-in function to find mode, so let's build one ##
########################################################################
find_mode <- function(x) {
  u <- unique(x)
  tab <- tabulate(match(x, u))
  u[tab == max(tab)]
}

find_mode(weight)[1] # 30
                     # The value having the highest frequency

find_mode(weight)[2] # 34
                     # The value having second highest frequency

print(find_mode(weight)) # Print out all values in the frequency-descending order

## Should use mode when the data/variable is categorical
## ATTENTION: mode will be useless if the categorical variables have the nearly the same frequency across all its unique values



#-------------------------------------------------#
#--------- Measures of dispersion ----------------#
#-------------------------------------------------#

max(weight)   # 86.5

min(weight)   # 30

range(weight) # 30.0 - 86.5 (from min to max)
print(range(weight)[2] - range(weight)[1]) # 56.5 (range)
## Range is useful when the data is uniformly distributed (ex: 1 - 1 - 3 - 4 - 4.5 - 5 - 7 - 9)
## otherwise, should not use range (ex: 1 - 1.5 - 15 - 16 - 15 - 16 - 200 - 210 - 250)
## range is also very sensitive to outliers


#--------------------------------------------#
#----------- Percentile - IQR ---------------#
#--------------------------------------------#

####### Percentile ########
quantile(
  x = weight,
  probs = c(0.25, 0.5, 0.75)
  # names = FALSE # can set names = FALSE to turn off the names 25%   50%   75%
)
#   25%   50%   75% 
# 38.40 51.55 65.75

# 25% observations <= 38.40
# 50% observations <= 51.55
# 75% observations <- 65.75


###### Quartile - IQR #######

# IQR = Inter-Quartile Range

# IQR = Q3 - Q1
# Q3 = percentile 0.75
# Q1 = percentile 0.25

IQR(weight) # 27.35

quantile(weight, c(0.75)) - quantile(weight, c(0.25)) # 27.35

# IQR is less sensitive to outliers than range => Should prefer this


#------------------------------------------#
#--------------- var - std ----------------#
#------------------------------------------#

# variance
var(weight) # 322.2271
            # variance can also be considered as mean-square-error


# standard deviation (square root of variance)
sd(weight) # 17.95068
sqrt(var(weight)) # 17.95068


#------------------------------------------------------------#
#----------- skewness - kurtosis - shapiro test -------------#
#------------------------------------------------------------#

# Normality test: https://www.youtube.com/watch?v=AVketBmpUTE

# install.packages("moments")
# conda install -c conda-forge r-moments

library(moments)

##############
## skewness ##
##############
#                      3[mean(x) - median(x)]
# Formula: skewness =  -----------------------
#                             std(x)

# Skewness measures the tailedness of a data distribution

# If mean > median, the skewness > 0 and the tail (mean) of the density line will be to the right of median
# If mean < median, the skewness < 0 and the tail (mean) of the density line will be to the left of median
# (the tail and the mean always go along)
# If mean = median, the skewness = 0 and the density line is symmetrical (no tail)

skewness(x = weight) # 0.485264
                     # weight is right-skewed


##############
## kurtosis ##
##############

# Kurtosis measures the peakedness of a data distribution

# The kurtosis of normal distribution is always = 3
# => so, to calculate the excess kurtosis, use kurtosis - 3

# If kurtosis > 3 (or excess kurt > 0): the peak of this data is higher than normal distribution
# If kurtosis < 3 (or excess kurt < 0): the peak of this data is lower than normal distribution

kurtosis(weight) # 2.055134

kurtosis(weight) - 3 # -0.9448662 (Excess kurtosis)


##################
## shapiro test ##
##################

# Shapiro test helps check the normality of a distribution (check if it is a normal distribution or not)

# p-value >= 0.05: this data is normally distributed
# p-value < 0.05:  this data is NOT normally distributed

library(stats) # this package is always available after installing r-base

shapiro.test(x = weight)
#         Shapiro-Wilk normality test

# data:  weight
# W = 0.92739, p-value = 0.1747



#-----------------------------------------------------------------------------------------------------#
#------------------ stat.desc() from pastecs for ALL-IN-ONE descriptive statistics -------------------#
#-----------------------------------------------------------------------------------------------------#

# install.packages(pastecs)
# conda install -c conda-forge r-pastecs

library(pastecs)

# stats.desc(x, basic, desc, norm, p)

## x: a vector, a data frame or a time series

## basic: (by default, it is TRUE), if TRUE, returns the number of values (nbr.val), 
##                                                   the number of null values (nbr.null), 
##                                                   the number of missing values (nbr.na), 
##                                                   the minimal value (min), the maximal value (max), 
##                                                   the range (range, that is, max-min) 
##                                                   and the sum of all non-missing values (sum)

## norm: (by default, it is FALSE), if TRUE, returns the skewness coefficient g1 (skewness), 
##                                                   its significant criterium skew.2SE (if skew.2SE > 1, then skewness is significantly different than zero)
##                                                   kurtosis coefficient g2 (kurtosis), 
##                                                   its significant criterium (kurt.2SE, works like skew.2SE)
##                                                   the statistic of a Shapiro-Wilk test of normality (normtest.W) 
##                                                   and its associated probability (normtest.p)

## p: the probability level to use to calculate the confidence interval on the mean (CI.mean). By default, p=0.95

stat.desc(x = weight, basic = T, norm = T, p = 0.95)

#      nbr.val     nbr.null       nbr.na          min          max        range 
#   18.0000000    0.0000000    0.0000000   30.0000000   86.5000000   56.5000000 
#          sum       median         mean      SE.mean CI.mean.0.95          var 
#  970.2000000   51.5500000   53.9000000    4.2310168    8.9266652  322.2270588 
#      std.dev     coef.var     skewness     skew.2SE     kurtosis     kurt.2SE 
#   17.9506841    0.3330368    0.4453923    0.4152626   -1.1668714   -0.5621878 
#   normtest.W   normtest.p 
#    0.9273907    0.1746844


######################################
## use stat.desc() with a dataframe ##
######################################

data(iris)

stat.desc(x = iris, basic = T, norm = T, p = 0.95)

#              Sepal.Length  Sepal.Width  Petal.Length   Petal.Width Species
# nbr.val      150.00000000 150.00000000  1.500000e+02  1.500000e+02      NA
# nbr.null       0.00000000   0.00000000  0.000000e+00  0.000000e+00      NA
# nbr.na         0.00000000   0.00000000  0.000000e+00  0.000000e+00      NA
# min            4.30000000   2.00000000  1.000000e+00  1.000000e-01      NA
# max            7.90000000   4.40000000  6.900000e+00  2.500000e+00      NA
# range          3.60000000   2.40000000  5.900000e+00  2.400000e+00      NA
# sum          876.50000000 458.60000000  5.637000e+02  1.799000e+02      NA
# median         5.80000000   3.00000000  4.350000e+00  1.300000e+00      NA
# mean           5.84333333   3.05733333  3.758000e+00  1.199333e+00      NA
# SE.mean        0.06761132   0.03558833  1.441360e-01  6.223645e-02      NA
# CI.mean.0.95   0.13360085   0.07032302  2.848146e-01  1.229800e-01      NA
# var            0.68569351   0.18997942  3.116278e+00  5.810063e-01      NA
# std.dev        0.82806613   0.43586628  1.765298e+00  7.622377e-01      NA
# coef.var       0.14171126   0.14256420  4.697441e-01  6.355511e-01      NA
# skewness       0.30864073   0.31261470 -2.694109e-01 -1.009166e-01      NA
# skew.2SE       0.77924478   0.78927812 -6.801988e-01 -2.547904e-01      NA
# kurtosis      -0.60581253   0.13870468 -1.416857e+00 -1.358179e+00      NA
# kurt.2SE      -0.76961200   0.17620762 -1.799947e+00 -1.725403e+00      NA
# normtest.W     0.97609027   0.98491787  8.762681e-01  9.018349e-01      NA
# normtest.p     0.01018116   0.10115427  7.412263e-10  1.680465e-08      NA


## NOTE: stat.desc() cannot work with categorical or qualicative data (like iris$Species)
## => use table() instead

table(iris$Species)
# setosa versicolor  virginica 
#     50         50         50 