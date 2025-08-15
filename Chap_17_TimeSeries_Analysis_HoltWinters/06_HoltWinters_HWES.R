# HWES = Holt-Winters Exponential Smoothing (one of Holt-Winters time-series analysis algorithm)

# Use HWES when the time-series data shows both TREND and SEASONAL pattern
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

####################################################################################
## Using HoltWinters() to create HWES model with "beta = NULL" and "gamma = NULL" ##
####################################################################################

# create HES model
hwes_rainfall <- HoltWinters(
    x = log(ts_rainfall), # the time-series object created by ts() (here put in log() for optimization and boosting computation time)
    beta = NULL, # to include the TREND analysis and allow R to estimate beta and might display it numerically
    gamma = NULL # to include the SEASONAL analysis and allow R to estimate beta and might display it numerically
)


print(hwes_rainfall)
# Smoothing parameters:
#  alpha: 0.008543883
#  beta : 1
#  gamma: 0.09435026

# Coefficients:
#            [,1]
# a    4.47766468
# b    0.02414736
# s1  -0.77223112
# s2  -1.71165645
# s3  -0.12523136
# s4  -0.87068073
# s5   0.34080168
# s6   1.12211650
# s7   1.54813501
# s8   1.43928012
# s9   1.13742642
# s10  0.45545767
# s11 -0.70032052
# s12 -1.39168999

## We set frequency = 12 => results in 12 seasonal coefficients (s1 ~ s12)

## Explain Smoothing parameters ##
# They will range from 0 to 1
# The closer the parameter to 0, the lower significance it has in forecasting the future values
# The closer the parameter to 1, the higher significance it has in forecasting the future values
# (HIGHER IS BETTER)


###########################################################
## Display forecasting output WITHIN the observed period ##
###########################################################

print(hwes_rainfall$fitted) # in in log scale
#              xhat    level         trend      season
# Jan 2015 3.459593 4.374259 -0.0189087604 -0.89575764
# Feb 2015 2.769599 4.353496 -0.0207627876 -1.56313439
# Mar 2015 4.282667 4.330650 -0.0228463900 -0.02513631
# Apr 2015 3.236703 4.306109 -0.0245412673 -1.04486491
# May 2015 4.389889 4.280166 -0.0259425440  0.13566554
# Jun 2015 5.439009 4.253514 -0.0266527555  1.21214773
# Jul 2015 5.808756 4.227256 -0.0262580002  1.60775859
# Aug 2015 5.494996 4.190436 -0.0368191719  1.34137860
# Sep 2015 5.198833 4.156820 -0.0336163613  1.07562933
# Oct 2015 4.581468 4.128722 -0.0280981222  0.48084394
# Nov 2015 3.469518 4.100801 -0.0279212811 -0.60336162
# Dec 2015 2.351011 4.086490 -0.0143102151 -1.72116888
# Jan 2016 3.160592 4.081570 -0.0049206908 -0.91605677


####################################
## Display SSE (sum-square error) ##
####################################

sum_square_error = hwes_rainfall$SSE # in log scale
print(sum_square_error)
# [1] 28.13103

mean_squared_error = sqrt(hwes_rainfall$SSE / length(ts_rainfall)) # in log scale
print(mean_squared_error)
# [1] 0.6847266


##########################################################
## Plot the output forecast along side the ground-truth ##
##########################################################

plot(hwes_rainfall) # In log scale
# The red plot is the forecasting values
# The black plot is the ground-truth values


#---------------------------------------------------------------------------------------------------------------#
#---------------------------------------- Predict future values ------------------------------------------------#
#---------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-forecast
# install.packages("forecast")

library(forecast)

forecast_rainfall = forecast:::forecast.HoltWinters( # Means run forecast.HoltWintes() function from forecast library
    object = hwes_rainfall, # The HoltWinters model object
    h = 5 # Number of periods for forecasting
)         # Above we create ts_rainfal with frequency = 12, therefore h = 5 here means "forecast for the 5 following months"

print(forecast_rainfall)
#          Point Forecast    Lo 80    Hi 80    Lo 95    Hi 95
# Jan 2019       3.729581 2.747478 4.711684 2.227584 5.231578
# Feb 2019       2.814303 1.832057 3.796549 1.312087 4.316519
# Mar 2019       4.424875 3.442306 5.407444 2.922166 5.927585
# Apr 2019       3.703573 2.720431 4.686715 2.199987 5.207159
# May 2019       4.939203 3.955166 5.923240 3.434249 6.444158


## Since we include both the trend and seasonal components, the forecast will equal "a + h*b + s_n"
## For example, with a = 4.47766468, we have:
##    h = 1, Jan_2019_forecast = a + b + s1 = 4.47766468 + 0.02414736 + (-0.77223112) = 3.729581
##    h = 2, Feb_2019_forecast = a + 2*b + s2 = 4.47766468 + 2*0.02414736 - 1.71165645 = 2.814303  [also = Jan_2019_forecast + b + s2]

## => The forecast keep going down since we only include the Trend

## Lo 95: means Lower Intercept of 95% confidence interval of this forecast
## Hi 95: means Higer Intercept of 95% confidence interval of this forecast

## As we can see, the further the forecast period from the last observation, the wider the confidence interval (LESS RELIABLE)
## Moreover, at the first forecas (Jan 2019), we also see that the Lo-Hi 95 ranges from 2.227584 to 5.231578
##           => Quite narrow, MORE RELIABLE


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
# [1]  41.66164  16.68154  83.50240  40.59210 139.65892