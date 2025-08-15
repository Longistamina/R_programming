# `reframe()` allows you to apply functions that return an arbitrary number of rows
# reframe() is a more general workhorse than summarise() and mutate(),
# with no requirements on the number of rows returned per group.

# conda install -c conda-forge r-tidyverse
# install.packages("tidyverse")
library(tidyverse)

data("mtcars")
head(mtcars)
#                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
# Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
# Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
# Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
# Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
# Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
# Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1


#----------------------------------------------------------#
#------------------------ Example -------------------------#
#----------------------------------------------------------#

df_percentile <- mtcars %>%
  reframe(
    mpg = quantile(mpg, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE), # calculate "Min", "Q1", "Q2", "Q3", "Max"
    disp = quantile(disp, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE),
    hp = quantile(hp, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE),
    drat = quantile(drat, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE),
    wt = quantile(wt, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE),
    qsec = quantile(qsec, probs = seq(0, 1, 0.25), na.rm = T, names = FALSE)
  ) %>%
  {
    rownames(.) <- c("Min", "Q1", "Q2", "Q3", "Max") # Change the row names of the modified dataframe
    . # return the modified dataframe
  }

print(df_percentile)
#        mpg    disp    hp  drat      wt    qsec
# Min 10.400  71.100  52.0 2.760 1.51300 14.5000
# Q1  15.425 120.825  96.5 3.080 2.58125 16.8925
# Q2  19.200 196.300 123.0 3.695 3.32500 17.7100
# Q3  22.800 326.000 180.0 3.920 3.61000 18.9000
# Max 33.900 472.000 335.0 4.930 5.42400 22.9000

#--------------------------------------------------------------------------->>
# Let's proceed to across() to apply the same function for multiple columns >>
#--------------------------------------------------------------------------->>