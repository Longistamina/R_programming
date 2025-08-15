library(tidyverse)

df_marketing = read_csv(
    file = "Chap_18_SupLearn_LinearRegression_Rsquared/data_chap_18/marketing.csv",
    id = NULL
)

head(df_marketing)
#   youtube facebook newspaper sales
# 1   276.      45.4      83.0 26.5 
# 2    53.4     47.2      54.1 12.5 
# 3    20.6     55.1      83.2 11.2 
# 4   182.      49.6      70.2 22.2 
# 5   217.      13.0      70.1 15.5 
# 6    10.4     58.7      90    8.64


str(df_marketing)
# spc_tbl_ [200 × 4] (S3: spec_tbl_df/tbl_df/tbl/data.frame)
#  $ youtube  : num [1:200] 276.1 53.4 20.6 181.8 217 ...
#  $ facebook : num [1:200] 45.4 47.2 55.1 49.6 13 ...
#  $ newspaper: num [1:200] 83 54.1 83.2 70.2 70.1 ...
#  $ sales    : num [1:200] 26.5 12.5 11.2 22.2 15.5 ...


## Build a MULTIPLE linear regression to predict Sales ##


#----------------------------------------------------------------------------------------------------#
#------------------------------- Correlation inspection and testing ---------------------------------#
#----------------------------------------------------------------------------------------------------#


library(rstatix)

#################################################
## Shapiro test for normality of each variable ##
#################################################

shapiro_test(
    data = df_marketing,
    vars = colnames(df_marketing)
)
#   variable  statistic           p
# 1 facebook      0.944 0.000000520
# 2 newspaper     0.936 0.000000113
# 3 sales         0.976 0.00168    
# 4 youtube       0.950 0.00000169 

## => All variables are not normally distributed => NOT use "pearson"


###################################################################
## Compute correlation matrix to choose the best input variables ##
###################################################################

cor_mat(
    data = df_marketing,
    vars = colnames(df_marketing),
    method = "spearman",
    alternative = "two.sided",
    conf.level = 0.95
)
#   rowname   youtube facebook newspaper sales
# 1 youtube     1        0.056     0.051  0.8 
# 2 facebook    0.056    1         0.32   0.55
# 3 newspaper   0.051    0.32      1      0.19
# 4 sales       0.8      0.55      0.19   1   


cor_pmat( # p-values matrix
    data = df_marketing,
    vars = colnames(df_marketing),
    method = "spearman",
    alternative = "two.sided",
    conf.level = 0.95
)
#   rowname    youtube facebook newspaper    sales
# 1 youtube   0        4.3 e- 1 0.475     6.38e-46
# 2 facebook  4.3 e- 1 0        0.0000048 1.67e-17
# 3 newspaper 4.75e- 1 4.80e- 6 0         5.68e- 3
# 4 sales     6.38e-46 1.67e-17 0.00568   0      


## Youtube (0.8) and Facebook (0.55) have the highest correlation value and most significant p-value with Sales
## => Choose YOUTUBE and FACEBOOK as the input variable (X)


#------------------------------------------------------------------------------------------------------#
#------------------------------- build Simple Linear Regression model ---------------------------------#
#------------------------------------------------------------------------------------------------------#

############################
## Train - Test splitting ##
############################

set.seed(42) # Set seed for reproducible random sampling

train_row_index = sample(1:nrow(df_marketing), 0.8*nrow(df_marketing)) # 80% goes to train set

train_data = df_marketing[train_row_index, ]
test_data = df_marketing[-train_row_index, ] # Rows whose index is not in train_row_index will go to test set


################################
## Build model with train set ##
################################

lm_yt_fb_sales <- lm( # Create model
    formula = sales ~ youtube + facebook, # Y ~ X
    data = train_data
)

summary(lm_yt_fb_sales) # display summary information of the model
# Residuals:
#      Min       1Q   Median       3Q      Max 
# -10.2773  -1.0691   0.4333   1.4923   3.2689 

# Coefficients:
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 3.630556   0.418848   8.668 5.13e-15 ***
# youtube     0.045902   0.001609  28.520  < 2e-16 ***
# facebook    0.179465   0.009213  19.479  < 2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 2.082 on 157 degrees of freedom
# Multiple R-squared:  0.8848,    Adjusted R-squared:  0.8834 
# F-statistic:   603 on 2 and 157 DF,  p-value: < 2.2e-16


#####################
## Summary explain ##
#####################

# youtube     0.045902 => SLOPE (p-value < 2e-16 means it is significant)
# facebook    0.179465 => SLOPE (p-value < 2e-16 means it is significant)
# (Intercept) 3.630556 => INTERCEPT (p-value = 5.13e-15 means it is significant)

#     sales_predict = 8.552763 + 0.045902*youtube + 0.179465*facebook


# Multiple R-squared:  0.8848,    Adjusted R-squared:  0.8834 
# => This means variables "youtube" and "facebook" can explain about 88.34% variable "sales" (high)
#    (can somehow consider 0.8834  is the accuracy of the model)


#################################
## Extract Intercept and Slope ##
#################################

print(lm_yt_fb_sales$coefficients)
# (Intercept)     youtube 
#  8.55276319  0.04627054 

intercept <- lm_yt_fb_sales$coefficients[1]
        # Or: lm_youtube_sales$coefficients['(Intercept)']

slope_1 <- lm_yt_fb_sales$coefficients[2]
        # Or: lm_youtube_sales$coefficients['youtube']

slope_2 <- lm_yt_fb_sales$coefficients[3]
        # Or: lm_youtube_sales$coefficients['facebook']


############################
## Calculate MSE of TRAIN ##
############################

mse_train <- mean(lm_yt_fb_sales$residuals ^ 2)
print(mse_train)
# [1] 4.254625


############################
## Calculate MSE of TRAIN ##
############################

sales_test_predict = predict( # Create sales predict values
    object = lm_yt_fb_sales,
    newdata = test_data # Must be a dataframe have the same-name input variables ("youtube" and "facebook")
)

mse_test <- mean((test_data$sales - sales_test_predict) ^ 2)
print(mse_test)
# [1] 3.182916


################################
## Training Set Visualization ##
################################

## This model has 2 inputs and 1 output => can use 3D visualization ##

# Create sequences for the grid
youtube_seq <- seq(from = min(train_data$youtube), to = max(train_data$youtube), length.out = 50)
facebook_seq <- seq(from = min(train_data$facebook), to = max(train_data$facebook), length.out = 50)

# Create a grid of all combinations
grid_data <- expand.grid(
  youtube = youtube_seq,
  facebook = facebook_seq
)

# Generate predictions for the entire grid
grid_predictions <- predict(lm_yt_fb_sales, newdata = grid_data)

# Convert predictions to a matrix for surface plotting
sales_predict_surface <- matrix(grid_predictions, nrow = length(youtube_seq), ncol = length(facebook_seq))


## visualize
library(plotly)

options(browser = "xdg-open") # For Linux
plot_ly() %>%
  add_trace( # Visualize TRUE values with 3D scatter
    type = "scatter3d",
    data = train_data,
    x = ~youtube,
    y = ~facebook,
    z = ~sales,
    mode = "markers",
    colors = "darkblue",
    marker = list(size = 4),
    name = "True sales"
) %>%
  add_trace( # Visualize PREDICT values with 3D surface
    type = "surface",
    x = youtube_seq,
    y = facebook_seq,
    z = sales_predict_surface,
    opacity = 0.5,
    colorscale = list(c(0, "green"), c(1, "green")),
    name = "Predicted sales",
    showscale = F
) %>% 
  layout(
    paper_bgcolor = '#C5C6D0',           
    title = list(
        text = "(TRAIN) Sales ~ Youtube + Facebook", 
        font = list(color = "black", size = 30), 
        x = 0.5, 
        y = 0.9
    ),
    scene = list( # Customize the axes
        xaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "X = Youtube", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        yaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Y = Facebook", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        ),
        zaxis = list(
            gridcolor = '#111111',      
            tickfont = list(color = 'rgb(46, 3, 89)'), 
            title = list( text = "Z = Sales", font = list (color = "#081d58", size = 20), tickfont = list(size = 15))
        )
    )
)



#--------------------------------------------------------------------------------------------------------------#
#------------------------------------------ Making Predictions ------------------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

#################
## Classic way ##
#################

ytb_fb_new = data.frame(
    youtube = c(2.5, 103, 267, 342.9),
    facebook = c(3.2, 15.8, 23.4, 43.2)
)
# Must be a dataframe
# The input variables of this df must have the same name of the model input variables (youtube, facebook)

sales_new_predict = predict(object = lm_yt_fb_sales, newdata = ytb_fb_new)

print(sales_new_predict)
#         1         2         3         4 
#  4.221288 11.188375 20.120920 27.315997 


#############################
## Dataframe-as-Output way ##
#############################

ytb_fb_new = data.frame(
    youtube = c(2.5, 103, 267, 342.9),
    facebook = c(3.2, 15.8, 23.4, 43.2)
)
# Must be a dataframe
# The input variables of this df must have the same name of the model input variables (youtube, facebook)

df_predict <- ytb_fb_new %>%
    mutate(sales_predict = predict(object = lm_yt_fb_sales, newdata = .)) %>% # the . represents the input dataframe of the previous step (yt_fb_new)
    rename(youtube_new = youtube, facebook_new = facebook) # Apply new name "youtube_new" for old name "youtube" (OPTINAL)

print(df_predict)
#   youtube_new facebook_new sales_predict
# 1         2.5          3.2      4.221288
# 2       103.0         15.8     11.188375
# 3       267.0         23.4     20.120920
# 4       342.9         43.2     27.315997