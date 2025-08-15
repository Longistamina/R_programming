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


## Build a SIMPLE linear regression to predict Sales ##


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


##################################################################
## Compute correlation matrix to choose the best input variable ##
##################################################################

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


## Youtube (0.8) has the highest correlation value and most significant p-value with Sales
## => Choose YOUTUBE as the input variable (X)


#------------------------------------------------------------------------------------------------------#
#------------------------------- build Simple Linear Regression model ---------------------------------#
#------------------------------------------------------------------------------------------------------#

df_youtube_sales <- select(df_marketing, youtube, sales)

head(df_youtube_sales)
#   youtube sales
# 1   276.  26.5 
# 2    53.4 12.5 
# 3    20.6 11.2 
# 4   182.  22.2 
# 5   217.  15.5 
# 6    10.4  8.64


############################
## Train - Test splitting ##
############################

set.seed(42) # Set seed for reproducible random sampling

train_row_index = sample(1:nrow(df_youtube_sales), 0.8*nrow(df_youtube_sales)) # 80% goes to train set

train_data = df_youtube_sales[train_row_index, ]
test_data = df_youtube_sales[-train_row_index, ] # Rows whose index is not in train_row_index will go to test set


################################
## Build model with train set ##
################################

lm_youtube_sales <- lm( # Create model
    formula = sales ~ youtube, # Y ~ X
    data = train_data
)

summary(lm_youtube_sales) # display summary information of the model
# Residuals:
#     Min      1Q  Median      3Q     Max 
# -9.3338 -2.4283 -0.2168  2.4492  8.8434 

# Coefficients:
#             Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 8.552763   0.615487    13.9   <2e-16 ***
# youtube     0.046271   0.002965    15.6   <2e-16 ***
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Residual standard error: 3.837 on 158 degrees of freedom
# F-statistic: 243.5 on 1 and 158 DF,  p-value: < 2.2e-16


#####################
## Summary explain ##
#####################

# youtube     0.046271 => SLOPE (p-value < 2e-16 means it is significant)
# (Intercept) 8.552763 => INTERCEPT (p-value < 2e-16 means it is significant)

#     sales_predict = 8.552763 + 0.046271*youtube


# Multiple R-squared:  0.6065,    Adjusted R-squared:  0.604 
# => This means variable "youtube" can explain about 60.65% variable "sales" (average)
#    (can somehow consider 0.6065 is the accuracy of the model)


#################################
## Extract Intercept and Slope ##
#################################

print(lm_youtube_sales$coefficients)
# (Intercept)     youtube 
#  8.55276319  0.04627054 

intercept <- lm_youtube_sales$coefficients[1]
        # Or: lm_youtube_sales$coefficients['(Intercept)']

slope <- lm_youtube_sales$coefficients[2]
        # Or: lm_youtube_sales$coefficients['youtube']


############################
## Calculate MSE of TRAIN ##
############################

mse_train <- mean(lm_youtube_sales$residuals ^ 2)
print(mse_train)
# [1] 14.53697


############################
## Calculate MSE of TRAIN ##
############################

sales_test_predict = predict( # Create sales predict values
    object = lm_youtube_sales,
    newdata = test_data # Must be a dataframe have the same-name input variable ("youtube")
)

mse_test <- mean((test_data$sales - sales_test_predict) ^ 2)
print(mse_test)
# [1] 17.68811


################################
## Training Set Visualization ##
################################

sales_train_predict = predict( # Create sales predict values
    object = lm_youtube_sales,
    newdata = train_data
)

ggplot() +
    theme_gray(base_size = 16) +
    geom_point( # Draw true data with scatter plot
        aes(
            x = train_data$youtube,
            y = train_data$sales,
        ),       
        color = "blue",
        size = 2) +
    geom_line( # Draw predict data using line plot
        aes(
            x = train_data$youtube,
            y = sales_train_predict
        ),
        color = "brown",
        lwd = 2
    ) +
    ggtitle("(TRAIN) Sales ~ Youtube + 0") +
    annotate( # Add smooth line formula annotation
        geom = "text", # Type of annotation
        x = 250, y = 5.5, # Position coordinates
        label = "sales_predict = 8.552763 + 0.046271*youtube", # Text content
        size = 15,
        fontface = "bold",
        color = "brown"
    ) +
    theme(
        legend.position = 'none',
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )


############################
## Test Set Visualization ##
############################

sales_test_predict = predict( # Create sales predict values
    object = lm_youtube_sales,
    newdata = test_data # Must be a dataframe have the same-name input variable ("youtube")
)

ggplot() +
    theme_gray(base_size = 16) +
    geom_point( # Draw true data with scatter plot
        aes(
            x = test_data$youtube,
            y = test_data$sales,
        ),       
        color = "blue",
        size = 2) +
    geom_line( # Draw predict data using line plot
        aes(
            x = test_data$youtube,
            y = sales_test_predict
        ),
        color = "brown",
        lwd = 2
    ) +
    ggtitle("(TEST) Sales ~ Youtube + 0") +
    annotate( # Add smooth line formula annotation
        geom = "text", # Type of annotation
        x = 250, y = 5.5, # Position coordinates
        label = "sales_predict = 8.552763 + 0.046271*youtube", # Text content
        size = 15,
        fontface = "bold",
        color = "brown"
    ) +
    theme(
        legend.position = 'none',
        plot.title = element_text(color = "#268026", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#8a4412", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
    )


#--------------------------------------------------------------------------------------------------------------#
#------------------------------------------ Making Predictions ------------------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

#################
## Classic way ##
#################

youtube_new = data.frame(youtube = c(2.5, 103, 267, 342.9))
# Must be a dataframe
# The input variable of this df must have the same name of the model input variable (youtube)

sales_new_predict = predict(object = lm_youtube_sales, newdata = youtube_new)

print(sales_new_predict)
#        1        2        3        4 
#  8.66844 13.31863 20.90700 24.41893 


#############################
## Dataframe-as-Output way ##
#############################

youtube_new = data.frame(youtube = c(2.5, 103, 267, 342.9)) 
# Must be a dataframe
# The input variable of this df must have the same name of the model input variable (youtube)

df_predict <- youtube_new %>%
    mutate(sales_predict = predict(lm_youtube_sales, newdata = .)) %>% # the . represents the input dataframe of the previous step (youtube_new)
    rename(youtube_new = youtube) # Apply new name "youtube_new" for old name "youtube" (OPTINAL)

print(df_predict)
#   youtube_new sales_predict
# 1         2.5       8.66844
# 2       103.0      13.31863
# 3       267.0      20.90700
# 4       342.9      24.41893