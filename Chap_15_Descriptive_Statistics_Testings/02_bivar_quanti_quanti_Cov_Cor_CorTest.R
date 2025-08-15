# Correlation and Covariance are to measure the joint variability between variables 
# (often between 2 variables)

# Higher positive Cov or Cor => the 2 variables change in the same direction
# Higher negative Cov or Cor => the 2 variables change in the reverse direction

# Covariance is dependent to the unit of the variables, therefore not used much

# However, the Correlation is independent from the unit, range from -1 to 1, 
# therefore more significant in comparison of the joint variability

# There are many types of covariance and correlation: Pearson, Spearsman and Tau

# The Pearson method uses directly the original data to calculate the correlation coefficient, 
# therefore always prioritize to use this method first1

# Conditions/assumptions of Pearson correlation: normality, two variables are independent from each other, no outliers,...

# In case the Pearson conditions are violated => Use Spearsman, which converts the data into ranks then use them to calculate correlation coefficient

# In case there are many tie-rank values (many values have the same rank), use Kendal's Tau correlation"

#------------------------------------------------------------------#
#-------------------------- Covariance ----------------------------#
#------------------------------------------------------------------#

# Formula of sample covariance:
    #             1
    # s_xy =  --------- × Σ(Xi - X̄)(Yi - Ȳ)
    #           n - 1
# Covariance is dependent to the unit of the variables, therefore not used much

years <- c(7, 8, 25, 30)
salary_USD <- c(7000, 8000, 5000, 3000)
salary_kUSD <- c(7, 8, 5, 3)

cov(x = years, y = salary_USD, method = "pearson")   # -24833.33
cov(x = years, y = salary_kUSD, method = "pearson")  # -24.83333

## As we can see here, when we change the unit of salary from USD to kUSD (7000 -> 7), the covariance changes too



#-------------------------------------------------------------------#
#-------------------------- Correlation ----------------------------#
#-------------------------------------------------------------------#

# What is correlation: https://www.youtube.com/watch?v=G5FkaxWBtkM&t=877s

#########################
## Pearson Correlation ##
#########################

    #                   Cov(X,Y)
    # corr(X,Y) = ---------------------
    #                std(X) × std(Y)


# Since the formula divides std(X) x std(Y) => eliminate the unit dependency
# Here, for all type of data regardless of its unit, the result of corr(X,Y) always between -1 and 1

# cor < 0: negative correlation
# cor > 0: positive correlation
# The more |cor| near 1, the stronger the correlation

## NOTE: this is Pearson Correlation, and to use this, the variables must be NORMALLY DISTRIBUTED
## => use shapiro to check for normality

library(stats)

shapiro.test(years)       # p-value = 0.1978 (normally distributed)
shapiro.test(salary_USD)  # p-value = 0.7982 (normally distributed)
shapiro.test(salary_kUSD) # p-value = 0.7982 (normally distributed)


cor(x = years, y = salary_USD, method = "pearson")  # -0.9545204
cor(x = years, y = salary_kUSD, method = "pearson") # -0.9545204

## NOTE: despite difference in unit, both return the same correlation values

# cor.test() to compute the significance of the correlation metric (using p-value)


##########################
## Spearman Correlation ##
##########################

    #               Σ(Rx - R̄x)(Ry - R̄y)
    # rs = ----------------------------------------
    #                std(Rx) x std(Ry)

# Rx: rank of xi
# Ry: rank of yi

# Since Spearman Correlation uses rank instead of real data, it is less sensitive to normality and outliers
# However, if the data contains many tied-rank values (have the same rank), then the accuracy of this metric will be affected

cor(x = years, y = salary_USD, method = "spearman")  # -0.8
cor(x = years, y = salary_kUSD, method = "spearman") # -0.8

# See the cor.test() section for tied-value data


#########################
## Kendall Correlation ##
#########################

#                     2
#     τ = ----------------------- × Σ sgn(xi - xj) × sgn(yi - yj)
#          n(n-1)              i<j

# Where:
#     sgn() = Sign function (+1 for positive, -1 for negative, 0 for zero)
#     xi, xj = Values from variable X
#     yi, yj = Values from variable Y
#     Σ i<j = Sum over all pairs where i < j


# CONCORDANT PAIR:
#     When (xi > xj and yi > yj) OR (xi < xj and yi < yj)
#     Both variables change in the same direction

# DISCORDANT PAIR:
#     When (xi > xj and yi < yj) OR (xi < xj and yi > yj)
#     Variables change in opposite directions

# TIED PAIR:
#     When xi = xj OR yi = yj
#     One or both variables have the same value

# Kendall Correlation is the solution when data has tied-rank values

cor(x = years, y = salary_USD, method = "kendall")   # -0.6666667
cor(x = years, y = salary_kUSD, method = "kendall")  # -0.6666667



#--------------------------------------------#
#-------------- cor.test() ------------------#
#--------------------------------------------#

# cor.test() function helps test the significance of a correlation metric
# If p-value < 0.05: The correlation is statistically significant
# => meaning that there is sufficient evidence that a linear relationship exists between the two variables

# Like cov() and cor(), cor.test() also has 3 types: Pearson, Spearman and Kendall

########################
## Pearson cor.test() ##
########################

cor.test(x = years, y = salary_USD, method = "pearson")


#########################
## Spearman cor.test() ##
#########################

cor.test(x = years, y = salary_USD, method = "spearman")


#### use tied-rank data ##

tied_years <- c(7, 8, 25, 30, 35, 35) # 35 and 35 are tied values
tied_salary_kUSD <- c(7, 8, 5, 3, 6, 5)

cor.test(x = tied_years, y = tied_salary_kUSD, method = "spearman")

# Warning message:
# In cor.test.default(x = tied_years, y = tied_salary_kUSD, method = "spearman") :
#   Cannot compute exact p-value with ties


#######################
## Kendal cor.test() ##
#######################

tied_years <- c(7, 8, 25, 30, 35, 35) # 35 and 35 are tied values
tied_salary_kUSD <- c(7, 8, 5, 3, 6, 5)

cor.test(x = tied_years, y = tied_salary_kUSD, method = "kendall")

# Warning message:
# In cor.test.default(x = tied_years, y = tied_salary_kUSD, method = "kendall") :
#   Cannot compute exact p-value with ties

# It still shows warning, but though still better than Spearman at this point