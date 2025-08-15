rainfall = scan("Chap_17_TimeSeries_Analysis/data_chap_17/rain_fall.txt")

ts_rainfall = ts(
    data = rainfall,
    start = c(2014,1), # means January 2014
    frequency = 12 # each observation stands for a month
)


#----------------------------------------------------------------------------#
#-------------- use plot.ts() to plot Time-Series Object --------------------#
#----------------------------------------------------------------------------#
plot.ts(
    x = ts_rainfall,
    plot.type = "single", # use one time axis only (set "multiple" to split into different time axes)
    main = "Ha Noi rainfall from 01/2024 to 12/2018",
    xlab = "Month",
    ylab = "Milimeter",
    col = "#00478F"
)