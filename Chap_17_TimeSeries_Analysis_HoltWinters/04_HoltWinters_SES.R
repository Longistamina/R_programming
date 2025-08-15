# SES = Simple Exponential Smoothing (one of Holt-Winters time-series analysis algorithm)

# Use SES when the time-series data show neither seasonal nor trend pattern (none of them)
# (use decompose() to explore the data pattern)


#############################
## read demo rainfall data ##
#############################

rainfall = scan("Chap_17_TimeSeries_Analysis/data_chap_17/rain_fall.txt")

ts_rainfall = ts(
    data = rainfall,
    start = c(2014,1), # means January 2014
    frequency = 12 # each observation stands for a month
)


#--------------------------------------------------------------------------------------------------------------#
#--------------------------------- Run SES model within observed period ---------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

#############################################
## Using HoltWinters() to create SES model ##
#############################################

# create SES model
ses_rainfall <- HoltWinters(
    x = ts_rainfall, # the time-series object created by ts()
    beta = FALSE, # (or beta = F): to ignore the trend analysis
    gamma = FALSE # (or gamma = F): to ignore the seasonal analysis
)


print(ses_rainfall)
# Smoothing parameters:
#  alpha: 0.8286106
#  beta : FALSE
#  gamma: FALSE

# Coefficients:
#       [,1]
# a 77.31102


## Explain Smoothing parameters ##
# They will range from 0 to 1
# The closer the parameter to 0, the lower significance it has in forecasting the future values
# The closer the parameter to 1, the higher significance it has in forecasting the future values
# (HIGHER IS BETTER)


###########################################################
## Display forecasting output WITHIN the observed period ##
###########################################################

print(ses_rainfall$fitted)

#  xhat     level
# Feb 2014   0.70000   0.70000
# Mar 2014  13.46060  13.46060
# Apr 2014  59.14969  59.14969
# May 2014 151.33288 151.33288
# Jun 2014 113.85244 113.85244
# Jul 2014 203.21607 203.21607
# Aug 2014 330.89165 330.89165
# Sep 2014 317.47508 317.47508
# Oct 2014 251.04116 251.04116
# Nov 2014 141.96190 141.96190
# Dec 2014  54.57505  54.57505
# Jan 2015  19.13119  19.13119
# Feb 2015  24.49131  24.49131


####################################
## Display SSE (sum-square error) ##
####################################

sum_square_error = ses_rainfall$SSE
print(sum_square_error)
# [1] 881132.7

mean_squared_error = sqrt(ses_rainfall$SSE / length(ts_rainfall))
print(mean_squared_error)
# [1] 121.1839


##########################################################
## Plot the output forecast along side the ground-truth ##
##########################################################

plot(ses_rainfall)
# The red plot is the forecasting values
# The black plot is the ground-truth values


#---------------------------------------------------------------------------------------------------------------#
#---------------------------------------- Predict future values ------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-forecast
# install.packages("forecast")

library(forecast)

forecast_rainfall = forecast:::forecast.HoltWinters( # Means run forecast.HoltWintes() function from forecast library
    object = ses_rainfall, # The HoltWinters model object
    h = 5 # Number of periods for forecasting
)         # Above we create ts_rainfal with frequency = 12, therefore h = 5 here means "forecast for the 5 following months"

print(forecast_rainfall)
# Point Forecast     Lo 80    Hi 80     Lo 95    Hi 95
# Jan 2019       77.31102  -80.6344 235.2564 -164.2457 318.8677
# Feb 2019       77.31102 -127.8111 282.4331 -236.3962 391.0182
# Mar 2019       77.31102 -166.0065 320.6285 -294.8110 449.4331
# Apr 2019       77.31102 -198.9710 353.5930 -345.2259 499.8479
# May 2019       77.31102 -228.4014 383.0234 -390.2358 544.8578

## Since we include neither trend nor seasonal component, the forecast values remain unchanged

## Lo 95: means Lower Intercept of 95% confidence interval of this forecast
## Hi 95: means Higer Intercept of 95% confidence interval of this forecast

## As we can see, the further the forecast period from the last observation, the wider the confidence interval (LESS RELIABLE)
## Moreover, at the first forecas (Jan 2019), we also see that the Lo-Hi 95 ranges from (-164.24) to 318.87 
##           => Too wide, not reliable
##           => This is like a birth prediction stating that "your next child will be a boy or a girl"


##############################
## plot the forecast result ##
##############################

plot(forecast_rainfall)
# The dark grey area inside is the Lo-Hi 80%
# The light grey area outside is the Lo-Hi 95%