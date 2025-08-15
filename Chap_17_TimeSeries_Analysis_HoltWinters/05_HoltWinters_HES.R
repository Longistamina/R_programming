# HES = Holt Exponential Smoothing (one of Holt-Winters time-series analysis algorithm)

# Use HES when the time-series data shows TREND but not seasonal pattern
# (use decompose() to explore the data pattern)

rainfall = scan("Chap_17_TimeSeries_Analysis/data_chap_17/rain_fall.txt")

ts_rainfall = ts(
    data = rainfall,
    start = c(2014,1), # means January 2014
    frequency = 12 # each observation stands for a month
)


#--------------------------------------------------------------------------------------------------------------#
#--------------------------------- Run HES model within observed period ---------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

################################################################
## Using HoltWinters() to create HES model with "beta = NULL" ##
################################################################

# create HES model
hes_rainfall <- HoltWinters(
    x = log(ts_rainfall), # the time-series object created by ts() (here put in log() for optimization and boosting computation time)
    beta = NULL, # to include the TREND analysis and allow R to estimate beta and might display it numerically
    gamma = FALSE # (or gamma = F): to ignore the seasonal analysis
)


print(hes_rainfall)
# Smoothing parameters:
#  alpha: 0.6848052
#  beta : 0.6830466
#  gamma: FALSE

# Coefficients:
#         [,1]
# a  3.8463113
# b -0.1694587


## Explain Smoothing parameters ##
# They will range from 0 to 1
# The closer the parameter to 0, the lower significance it has in forecasting the future values
# The closer the parameter to 1, the higher significance it has in forecasting the future values
# (HIGHER IS BETTER)


###########################################################
## Display forecasting output WITHIN the observed period ##
###########################################################

print(hes_rainfall$fitted) # in log scale
#               xhat    level        trend
# Mar 2014 5.9143135 2.778819  3.135494216
# Apr 2014 7.1065691 4.759718  2.346851498
# May 2014 7.1846999 5.758585  1.426115303
# Jun 2014 5.7060003 5.458773  0.247227026
# Jul 2014 5.6020712 5.497357  0.104714064
# Aug 2014 6.0254731 5.791423  0.234050119
# Sep 2014 5.9438912 5.837937  0.105954208
# Oct 2014 5.5028801 5.618906 -0.116025839
# Nov 2014 4.5565498 5.009546 -0.452996091
# Dec 2014 2.9979759 3.899659 -0.901683078
# Jan 2015 1.4855791 2.635114 -1.149534763
# Feb 2015 2.3611057 2.688791 -0.327685111
# Mar 2015 2.2231582 2.473840 -0.250682108


####################################
## Display SSE (sum-square error) ##
####################################

sum_square_error = hes_rainfall$SSE # in log scale
print(sum_square_error)
# [1] 108.5843

mean_squared_error = sqrt(hes_rainfall$SSE / length(ts_rainfall)) # in log scale
print(mean_squared_error)
# [1] 1.345265


##########################################################
## Plot the output forecast along side the ground-truth ##
##########################################################

plot(hes_rainfall) # In log scale
# The red plot is the forecasting values
# The black plot is the ground-truth values


#---------------------------------------------------------------------------------------------------------------#
#---------------------------------------- Predict future values ------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-forecast
# install.packages("forecast")

library(forecast)

forecast_rainfall = forecast:::forecast.HoltWinters( # Means run forecast.HoltWintes() function from forecast library
    object = hes_rainfall, # The HoltWinters model object
    h = 5 # Number of periods for forecasting
)         # Above we create ts_rainfal with frequency = 12, therefore h = 5 here means "forecast for the 5 following months"

print(forecast_rainfall)
#          Point Forecast      Lo 80     Hi 80      Lo 95     Hi 95
# Jan 2019       3.676853  1.9150629  5.438642  0.9824277  6.371277
# Feb 2019       3.507394  0.8190666  6.195721 -0.6040479  7.618836
# Mar 2019       3.337935 -0.5833061  7.259176 -2.6590857  9.334956
# Apr 2019       3.168476 -2.2082529  8.545206 -5.0545215 11.391474
# May 2019       2.999018 -4.0141548 10.012190 -7.7267041 13.724739


## Since we include the trend component, the forecast will equal "a + h*b"
## For example, with a = 3.8463113, we have:
##         h = 1, Jan_2019_forecast = a + b = 3.8463113 + (-0.1694587) = 3.676853
##         h = 2, Feb_2019_forecast = a + 2*b = 3.8463113 + 2*(-0.1694587) = 3.507394   [also = Jan_2019_forecast + b]

## => The forecast keep going down since we only include the Trend

## Lo 95: means Lower Intercept of 95% confidence interval of this forecast
## Hi 95: means Higer Intercept of 95% confidence interval of this forecast

## As we can see, the further the forecast period from the last observation, the wider the confidence interval (LESS RELIABLE)
## Moreover, at the first forecas (Jan 2019), we also see that the Lo-Hi 95 ranges from 0.9824277 to  6.371277
##           => Too wide (even for log scale), not reliable
##           => This is like a birth prediction stating that "your next child will be a boy or a girl"


##############################
## plot the forecast result ##
##############################

plot(forecast_rainfall)
# The dark grey area inside is the Lo-Hi 80%
# The light grey area outside is the Lo-Hi 95%


####################################################
## Convert forecast values back to original scale ##
####################################################

forecast_original_scale = exp(data.frame(forecast_rainfall)$Point.Forecast)
print(forecast_original_scale)
# [1] 39.52181 33.36121 28.16092 23.77124 20.06582