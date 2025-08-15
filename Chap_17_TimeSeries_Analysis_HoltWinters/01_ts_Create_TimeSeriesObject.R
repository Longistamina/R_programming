# R has function ts() to genereate a time-series object from a given data

# timeseries_object_name <- ts(data, start, end, frequency)
## data = vector or matrix
## start = the start time of the first observation
## end = the end time of the last observation
## frequency = 12 ~ each observation is a month of the year (12 observations ~ 12 months)
##           = 4 ~ each observation is a quater of the year (4 observations ~ 4 quarters)
##           = 6 ~ each observation is a 10-minute point (10 minute * 6 = 1 hour)
##           = 24*6 ~ each observation is a day (10*6*24)


rainfall = scan("Chap_17_TimeSeries_Analysis/data_chap_17/rain_fall.txt")
print(rainfall)
#  [1]   0.7  16.1  68.6 170.4 106.1 221.7 357.3 314.7 237.3 119.4  36.5  11.8
# [13]  25.6  12.5  59.4  21.6  74.2 241.1  96.8 354.2 345.4  99.7 158.0  31.5
# [25]  96.9   4.2  24.7 104.5 249.0  95.1 280.4 534.5 178.5  45.0   9.3   9.0
# [37]  70.9  12.3 112.4  19.1 105.4 212.9 449.1 283.2 266.9 259.7  19.4  47.5
# [49]  16.6  10.0  34.0  58.8 209.0 188.5 428.1 313.4 229.7  94.4  28.2  84.2


# This rainfall vector has 60 observations, each one is the rainfall recorded of a month between 01/2014 and 12/2018 in Hanoi


################################################################
## use ts() to create time-series object from rainfall vector ##
################################################################

ts_rainfall = ts(
    data = rainfall,
    start = c(2014,1), # means January 2014
    frequency = 12 # each observation stands for a month
)

print(ts_rainfall)
#        Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep   Oct   Nov   Dec
# 2014   0.7  16.1  68.6 170.4 106.1 221.7 357.3 314.7 237.3 119.4  36.5  11.8
# 2015  25.6  12.5  59.4  21.6  74.2 241.1  96.8 354.2 345.4  99.7 158.0  31.5
# 2016  96.9   4.2  24.7 104.5 249.0  95.1 280.4 534.5 178.5  45.0   9.3   9.0
# 2017  70.9  12.3 112.4  19.1 105.4 212.9 449.1 283.2 266.9 259.7  19.4  47.5
# 2018  16.6  10.0  34.0  58.8 209.0 188.5 428.1 313.4 229.7  94.4  28.2  84.2


print(class(ts_rainfall)) # "ts"