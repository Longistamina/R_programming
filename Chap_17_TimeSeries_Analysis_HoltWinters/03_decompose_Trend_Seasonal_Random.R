rainfall = scan("Chap_17_TimeSeries_Analysis/data_chap_17/rain_fall.txt")

ts_rainfall = ts(
    data = rainfall,
    start = c(2014,1), # means January 2014
    frequency = 12 # each observation stands for a month
)


#-----------------------------------------------------------------------------------------------------#
#----------- use decompose() to analyze Trend, Seasonal and Random of a Time-Series Object -----------#
#-----------------------------------------------------------------------------------------------------#

rainfall_component <- decompose( #Decompose a time series into seasonal, trend and irregular components
    x = ts_rainfall,
    type = "additive"
)

# type = "additive":         Y[t] = T[t] + S[t] + e[t]
# type = "multiplicative"    Y[t] = T[t] * S[t] * e[t]

#########
## .$x ##
#########

print(rainfall_component$x) # Access the input Time-Series Object
#        Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep   Oct   Nov   Dec
# 2014   0.7  16.1  68.6 170.4 106.1 221.7 357.3 314.7 237.3 119.4  36.5  11.8
# 2015  25.6  12.5  59.4  21.6  74.2 241.1  96.8 354.2 345.4  99.7 158.0  31.5
# 2016  96.9   4.2  24.7 104.5 249.0  95.1 280.4 534.5 178.5  45.0   9.3   9.0
# 2017  70.9  12.3 112.4  19.1 105.4 212.9 449.1 283.2 266.9 259.7  19.4  47.5
# 2018  16.6  10.0  34.0  58.8 209.0 188.5 428.1 313.4 229.7  94.4  28.2  84.2


#############
## .$trend ##
#############

print(rainfall_component$trend) # Access the Trend analysis
#           Jan      Feb      Mar      Apr      May      Jun      Jul      Aug
# 2014       NA       NA       NA       NA       NA       NA 139.4208 140.3083
# 2015 115.0958 105.8875 112.0375 115.7208 119.9625 125.8458 129.6375 132.2625
# 2016 145.9833 161.1458 161.7042 152.4708 143.9958 136.8625 134.8417 134.0958
# 2017 139.5042 136.0625 129.2750 141.9042 151.2708 153.2958 152.6375 150.2792
# 2018 152.6833 153.0667 152.7750 144.3375 137.8167 139.7125       NA       NA
#           Sep      Oct      Nov      Dec
# 2014 139.7750 133.1917 125.6625 125.1417
# 2015 130.4708 132.4792 143.2167 144.4167
# 2016 138.0875 138.1833 128.6417 127.5667
# 2017 146.9167 145.3042 151.2750 154.5750
# 2018       NA       NA       NA       NA


plot(rainfall_component$trend)
# If we see the Trend plot tends to go UP   => Increasing trend
# If we see the Trend plot tends to go DOWN => Decreasing trend


################
## .$seasonal ##
################

print(rainfall_component$seasonal) # Access the Seasonal analysis
#              Jan         Feb         Mar         Apr         May         Jun
# 2014  -84.920747 -128.394705  -80.426997  -86.712413   22.034462   46.366753
# 2015  -84.920747 -128.394705  -80.426997  -86.712413   22.034462   46.366753
# 2016  -84.920747 -128.394705  -80.426997  -86.712413   22.034462   46.366753
# 2017  -84.920747 -128.394705  -80.426997  -86.712413   22.034462   46.366753
# 2018  -84.920747 -128.394705  -80.426997  -86.712413   22.034462   46.366753
#              Jul         Aug         Sep         Oct         Nov         Dec
# 2014  157.661545  233.309462  119.108420   -5.443663  -80.503038 -112.079080
# 2015  157.661545  233.309462  119.108420   -5.443663  -80.503038 -112.079080
# 2016  157.661545  233.309462  119.108420   -5.443663  -80.503038 -112.079080
# 2017  157.661545  233.309462  119.108420   -5.443663  -80.503038 -112.079080
# 2018  157.661545  233.309462  119.108420   -5.443663  -80.503038 -112.079080

## As we can see here, the July has the highest rainfall


plot(rainfall_component$seasonal)
# If we see the Seasonal plot has a discernable seasonal pattern             => the data is Seasonal (weakly, monthly, quarter, semester, annually, ....)
# If we see the Seasonal plot does not have any discernable seasonal pattern => the data is not Seasonal


##############
## .$random ##
##############

print(rainfall_component$random) # Access the Random analysis (or Residual analysis)
#               Jan          Feb          Mar          Apr          May
# 2014           NA           NA           NA           NA           NA
# 2015   -4.5750868   35.0072049   27.7894965   -7.4084201  -67.7969618
# 2016   35.8374132  -28.5511285  -56.5771701   38.7415799   82.9697049
# 2017   16.3165799    4.6322049   63.5519965  -36.0917535  -67.9052951
# 2018  -51.1625868  -14.6719618  -38.3480035    1.1749132   49.1488715
#               Jun          Jul          Aug          Sep          Oct
# 2014           NA   60.2176215  -58.9177951  -21.5834201   -8.3480035
# 2015   68.8874132 -190.4990451  -11.3719618   95.8207465  -27.3355035
# 2016  -88.1292535  -12.1032118  167.0947049  -78.6959201  -87.7396701
# 2017   13.2374132  138.8009549 -100.3886285    0.8749132  119.8394965
# 2018    2.4207465           NA           NA           NA           NA
#               Nov          Dec
# 2014   -8.6594618   -1.2625868
# 2015   95.2863715   -0.8375868
# 2016  -38.8386285   -6.4875868
# 2017  -51.3719618    5.0040799
# 2018           NA           NA


plot(rainfall_component$random)
abline(h = 0, col = "blue", lwd = 2, lty = 2) # Add a y = 0 reference dashed line (lty = 2 to draw a dashed line)

## If we see the Random plot fluctuates near y = 0 ==> the residuals are STABLE
## If we see the Random plot fluctuates violently ===> the residuals are UNSTABLE


################################
## plot(decompose(TS-object)) ##
################################

rainfall_component <- decompose( #Decompose a time series into seasonal, trend and irregular components
    x = ts_rainfall,
    type = "additive"
)

plot(rainfall_component) # Plot all the X, Trend, Seasonal and Random on the same plot


#--------------------------------------------------#
#------------ Seasonal and Cyclic -----------------#
#--------------------------------------------------#

# Seasonal: weekly, monthly, quarter, semester, anually

# Cyclic: every 2 years, every 3 years, every 4 years, ....