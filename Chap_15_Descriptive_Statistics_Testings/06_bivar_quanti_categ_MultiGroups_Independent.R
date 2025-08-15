# To compare a quantitative variable between many groups (> 2), should use ANOVA 1-way, not t-test
# Example: compare the petal length between 3 species setosa, versicolor and virginica

# Why not t-test ?
# Take the iris data as example, to compare 3 groups using t-test, must conduct 3C2 = 3 tests
# Each test has the accuracy rate = 0.95
# So, the accuracy rate for the whole comparison = 0.95 * 0.95 * 0.95 = 0.857375
# => As we can see, the accuracy of the whole comparison reduces to 0.85 now, not 0.95 anymore
# => The more groups we have, the more the accuracy reduces
# => AVOID T-TEST FOR COMPARISON BETWEEN MORE THAN 2 GROUPS


# For parametric comparison:     ANOVA 1-Way
# For non-parametric comparsion: Kruskal-Wallis test

library(stats)
library(tidyverse)

data(chickwts)
str(chickwts)
# 'data.frame':   71 obs. of  2 variables:
#  $ weight: num  179 160 136 227 217 168 108 124 143 140 ...
#  $ feed  : Factor w/ 6 levels "casein","horsebean",..: 2 2 2 2 2 2 2 2 2 2 ...

unique(chickwts[, "feed"]) # horsebean linseed   soybean   sunflower meatmeal  casein 


#--------------------------------------------------------------------------------#
#-------------- Parametric: ANOVA 1-way for multi-group comparison --------------#
#--------------------------------------------------------------------------------#

# What is ANOVA 1-way: https://www.youtube.com/watch?v=mOdYddj5IG8

# To perform ANOVA, the data must satisfy these assumptions:
## 1) The residuals of the model are independent                   (durbin-watson test, p-value > 0.05)
## 2) The residuals of the model are normally distributed          (shapiro test, p-value > 0.05)
## 3) The mean of residuals equals 0                               (t-test with mu = 0, p-value > 0.05)
## 4) The variances in each of the groups (samples) are the same   (fligner-killeen test, p-value > 0.05)

# If all the assumptions are passed => TukeyHSD for post-hoc analysis (pair-wise comparison)


#####################################################
## Step 0: Create an anova 1-way model using aov() ##
#####################################################

aov_weight_feed = aov(
    formula = weight ~ as.factor(feed), # Quantitative ~ Category
    data = chickwts
)

# Display the summary information of the aov model:
summary(aov_weight_feed)

#                 Df Sum Sq Mean Sq F value   Pr(>F)    
# as.factor(feed)  5 231129   46226   15.37 5.94e-10 ***
# Residuals       65 195556    3009                     
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

## As we can see, the p-value = 5.94e-10 < 0.05
## => meaning that there is significant difference between "feed" groups (type of foods)
## => Can do post-hoc analysis (must check the 4 assumptions first)

## In case p-value > 0.05
## => meaning that there is NO significant difference between groups
## => No need for post-hoc analysis


###################################################################################
## Step 1: check the 1st assumption "The residuals of the model are independent" ##
###################################################################################

# conda install -c conda-forge r-lmtest
# install.packages("lmtest")

library(lmtest)

# Use dwtest() from package lmtest to perform durbin-watson test for this assumption
dwtest(
    formula = aov_weight_feed,
    alternative = "two.sided"
)
#         Durbin-Watson test
# data:  aov_weight_feed
# DW = 1.7136, p-value = 0.06668
# alternative hypothesis: true autocorrelation is not 0

## As we can see, p-value = 0.06668 > 0.05
## => meaning that the residuals of the model are independent (not dependent)
## => PASSED

## If p-value < 0.05, then must stop the model and switch to non-parametric counterpart (kurskal-wallis)


############################################################################################
## Step 2: check the 2nd assumption "The residuals of the model are normally distributed" ##
############################################################################################

# use shapiro.test(residuals(aov_model), alternative = "two.sided")
shapiro.test(x = residuals(aov_weight_feed))
             # residuals() extracts the residuals of the aov_model

## p-value = 0.6272 > 0.05
## => the residuals are normally distributed
## => PASSED

## If p-value < 0.05, then must stop the model and switch to non-parametric counterpart (kurskal-wallis)


#######################################################################
## Step 3: check the 3rd assumption "The mean of residuals equals 0" ##
#######################################################################

# use t.test(x, mu = 0)
t.test(
    x = residuals(aov_weight_feed),
    mu = 0,
    alternative = "two.sided"
)

## p-value = 1 > 0.05
## => the mean of residuals equals 0
## => PASSED

## If p-value < 0.05, then must stop the model and switch to non-parametric counterpart (kurskal-wallis)


#########################################################################################
## Step 4: check the 4th assumption "The variances in each of the groups are the same" ##
#########################################################################################

# use fligner.test()
fligner.test(
    formula = weight ~ as.factor(feed),
    data = chickwts
)
#         Fligner-Killeen test of homogeneity of variances
# data:  weight by as.factor(feed)
# Fligner-Killeen:med chi-squared = 3.8109, df = 5, p-value = 0.577

## p-value = 0.577
## => the variances in each of the groups are the same
## => PASSED

## If p-value < 0.05, then must stop the model and switch to non-parametric counterpart (kurskal-wallis)


####################################################
## Step 5: perform TukeyHSD for post-hoc analysis ##
####################################################

# If all the assumptions are met => can perform TukeyHSD for post-hoc analysis now
TukeyHSD(
    x = aov_weight_feed,
    conf.level = 0.95
)
#                            diff         lwr       upr     p adj
# horsebean-casein    -163.383333 -232.346876 -94.41979 0.0000000
# linseed-casein      -104.833333 -170.587491 -39.07918 0.0002100
# meatmeal-casein      -46.674242 -113.906207  20.55772 0.3324584
# soybean-casein       -77.154762 -140.517054 -13.79247 0.0083653
# sunflower-casein       5.333333  -60.420825  71.08749 0.9998902
# linseed-horsebean     58.550000  -10.413543 127.51354 0.1413329
# meatmeal-horsebean   116.709091   46.335105 187.08308 0.0001062
# soybean-horsebean     86.228571   19.541684 152.91546 0.0042167
# sunflower-horsebean  168.716667   99.753124 237.68021 0.0000000
# meatmeal-linseed      58.159091   -9.072873 125.39106 0.1276965
# soybean-linseed       27.678571  -35.683721  91.04086 0.7932853
# sunflower-linseed    110.166667   44.412509 175.92082 0.0000884
# soybean-meatmeal     -30.480519  -95.375109  34.41407 0.7391356
# sunflower-meatmeal    52.007576  -15.224388 119.23954 0.2206962
# sunflower-soybean     82.488095   19.125803 145.85039 0.0038845


## We have 6 groups => 6C2 = 15 pairs
## The pair that have p-value (p adj) < 0.05 are the ones showing significant difference
## For example: the pair horsebean-casein has p-value ~ 0
##              => the chickens fed by horsebean have different weights from the ones fed by casein


#### Plot the TukeyHSD result using plot() ###
tukey_result = TukeyHSD(aov_weight_feed, conf.level = 0.95) # store the result in a variable
plot(tukey_result)


### Plot the TukeyHSD result using ggplot ##
GGTukey<-function(Tukey){
  library(tidyverse)
  B <- as.data.frame(Tukey[1])
  colnames(B)[2:3] <- c("min","max")
  C <- data.frame(id = row.names(B), min = B$min, max = B$max)
  D <- C %>%
    ggplot(aes(id)) +
    geom_errorbar(aes(ymin = min, ymax = max), lwd = 1, color = "#31a354") +
    geom_hline(yintercept = 0, color = "red", lwd = 2, linetype = "dashed") +
    labs(y = "Differences in mean level within each group",
        x = "Pairs",
        title = "TukeyHSD post-hoc analysis pair-wise comparisons",
        subtitle = "95% family-wise confidence level") +
    coord_flip() +
    theme(plot.title = element_text(color = "#a65628", size = 30, face = "bold", hjust = 0.5),
          plot.subtitle = element_text(size = 20, face = "bold", hjust = 0.5),
          axis.text = element_text(color="black",size=20),
          axis.title = element_text(color = "#2c7fb8", size = 20, face = "bold", margin = margin(t = 15, r = 15)),
          axis.line=element_blank(),
          legend.key= element_rect(color="white",fill="white")
          )
  return(D)
}

tukey_result = TukeyHSD(aov_weight_feed, conf.level = 0.95)
GGTukey(tukey_result)

## Interpret the TukeyHSD plot ##
# The pairs that have the difference line CROSSED the x = 0 line show NO difference within them
# The reverse case is showing significant difference
# The further the difference line from the x = 0 line, the more significant the difference



#--------------------------------------------------------------------------------------------#
#-------------- Non-parametric: Kruskal-Wallis test for multi-group comparison --------------#
#--------------------------------------------------------------------------------------------#

# What is Kruskal-Wallis test: https://www.youtube.com/watch?v=l86wEhUzkY4

# Kruskal-Wallis test has one key assumption: the groups have simmilar distribution shapes
# => use overlapped density plot to check

#####################################################################################
## Use overlapped density plot to check for the simmilarity of distribution shapes ##
#####################################################################################

ggplot(data = chickwts) +
    geom_density(alpha = 0.1, lwd = 1.5, aes( x = weight, fill = factor(feed), color = factor(feed))) + 
    scale_fill_brewer(palette = "Dark2", name = "Type of food") +
    scale_color_brewer(palette = "Dark2", name = "Type of food") +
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


#################################
## Perform Kruskal-Wallis test ##
#################################
kruskal.test(
    formula = weight ~ as.factor(feed),
    data = chickwts
)

#         Kruskal-Wallis rank sum test
# data:  weight by as.factor(feed)
# Kruskal-Wallis chi-squared = 37.343, df = 5, p-value = 5.113e-07

## p-value = 5.113e-07 < 0.05
## => meaning that there is significant difference between "feed" groups (type of foods)
## => Can do post-hoc analysis with dunn.test()

## Otherwise, if p-value < 0.05, no need for post-hoc analysis


###############################################
## perform dunn.test() for post-hoc analysis ##
###############################################

# conda install -c conda-forge r-dunn.test
# install.packages("dunn.test")

library(dunn.test)

dunn.test(
    x = chickwts$weight, # dependent variable
    g = as.factor(chickwts$feed), # groupping variable (independent variable)
    alpha = 0.1,
    method = "bonferroni", # method for multiple comparison correction
    label = TRUE # if ‘TRUE’ then the factor labels are used in the output table.
)

# Col Mean-|
# Row Mean |     casein   horsebea    linseed   meatmeal    soybean
# ---------+-------------------------------------------------------
# horsebea |   4.813069
#          |    0.0000*
#          |
#  linseed |   3.308292  -1.658736
#          |    0.0070*     0.7288
#          |
# meatmeal |   1.415755  -3.364059  -1.819817
#          |     1.0000    0.0058*     0.5159
#          |
#  soybean |   2.499922  -2.602093  -0.933255   0.974144
#          |     0.0932     0.0695     1.0000     1.0000
#          |
# sunflowe |  -0.182969  -4.987524  -3.491262  -1.594703  -2.689798
#          |     1.0000    0.0000*    0.0036*     0.8308     0.0536


## As we can see, the pair linseed-casein has p-value = 0.007 < 0.05
## => the chickens fed by linseed have different weights from the ones fed by casein


## Plot dunn.test result using ggplot ##
dunn_result = dunn.test(
    x = chickwts$weight, # dependent variable
    g = as.factor(chickwts$feed), # groupping variable (independent variable)
    alpha = 0.1,
    method = "bonferroni", # method for multiple comparison correction
    label = TRUE # if ‘TRUE’ then the factor labels are used in the output table.
)

df_dunn_result <- data.frame(difference = dunn_result$Z, pairs = dunn_result$comparisons)

ggplot(data = df_dunn_result, aes(x = difference, y = pairs)) + 
    geom_point(size = 8, color = "#31a354") +
    geom_vline(xintercept = 0, color = "red", lwd = 2, linetype = "dashed") +
    labs(x = "Differences in mean level within each group",
        y = "Pairs",
        title = "Dunn test post-hoc analysis pair-wise comparisons") +
    theme(plot.title = element_text(color = "#a65628", size = 30, face = "bold", hjust = 0.5),
          axis.text = element_text(color="black",size=20),
          axis.title = element_text(color = "#2c7fb8", size = 20, face = "bold", margin = margin(t = 15, r = 15)),
          axis.line=element_blank(),
          legend.key= element_rect(color="white",fill="white")
          )

## Here, dunn.test() uses ranked data for comparison => does not result in confidence intervals (no lwr or upr)