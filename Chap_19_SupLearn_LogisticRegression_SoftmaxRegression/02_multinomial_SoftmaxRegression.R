
library(tidyverse)

#--------------------------------------------------------------------------------------------------------------#
#------------------------------------ Data reading and preprocessing ------------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

##################
## Data reading ##
##################

df_phone_price <- read_csv("Chap_19_SupLearn_LogisticRegression_SoftmaxRegression/data_chap_19/MobilePhone_Pricing.csv")

str(df_phone_price)
# spc_tbl_ [2,000 × 21] (S3: spec_tbl_df/tbl_df/tbl/data.frame)
#  $ battery_power: num [1:2000] 842 1021 563 615 1821 ...
#  $ blue         : num [1:2000] 0 1 1 1 1 0 0 0 1 1 ...
#  $ clock_speed  : num [1:2000] 2.2 0.5 0.5 2.5 1.2 0.5 1.7 0.5 0.5 0.6 ...
#  $ dual_sim     : num [1:2000] 0 1 1 0 0 1 0 1 0 1 ...
#  $ fc           : num [1:2000] 1 0 2 0 13 3 4 0 0 2 ...
#  $ four_g       : num [1:2000] 0 1 1 0 1 0 1 0 0 1 ...
#  $ int_memory   : num [1:2000] 7 53 41 10 44 22 10 24 53 9 ...
#  $ m_dep        : num [1:2000] 0.6 0.7 0.9 0.8 0.6 0.7 0.8 0.8 0.7 0.1 ...
#  $ mobile_wt    : num [1:2000] 188 136 145 131 141 164 139 187 174 93 ...
#  $ n_cores      : num [1:2000] 2 3 5 6 2 1 8 4 7 5 ...
#  $ pc           : num [1:2000] 2 6 6 9 14 7 10 0 14 15 ...
#  $ px_height    : num [1:2000] 20 905 1263 1216 1208 ...
#  $ px_width     : num [1:2000] 756 1988 1716 1786 1212 ...
#  $ ram          : num [1:2000] 2549 2631 2603 2769 1411 ...
#  $ sc_h         : num [1:2000] 9 17 11 16 8 17 13 16 17 19 ...
#  $ sc_w         : num [1:2000] 7 3 2 8 2 1 8 3 1 10 ...
#  $ talk_time    : num [1:2000] 19 7 9 11 15 10 18 5 20 12 ...
#  $ three_g      : num [1:2000] 0 1 1 1 1 1 1 1 1 1 ...
#  $ touch_screen : num [1:2000] 0 1 1 0 1 0 0 1 0 0 ...
#  $ wifi         : num [1:2000] 1 0 0 0 0 0 1 1 0 0 ...
#  $ price_range  : num [1:2000] 1 2 2 2 1 1 3 0 0 0 ...


##############
## NA check ##
##############

str(
    df_phone_price %>%
    summarise(
        across(
            everything(),
            ~sum(is.na(.))
        )
    )
)

#  $ battery_power: int 0
#  $ blue         : int 0
#  $ clock_speed  : int 0
#  $ dual_sim     : int 0
#  $ fc           : int 0
#  $ four_g       : int 0
#  $ int_memory   : int 0
#  $ m_dep        : int 0
#  $ mobile_wt    : int 0
#  $ n_cores      : int 0
#  $ pc           : int 0
#  $ px_height    : int 0
#  $ px_width     : int 0
#  $ ram          : int 0
#  $ sc_h         : int 0
#  $ sc_w         : int 0
#  $ talk_time    : int 0
#  $ three_g      : int 0
#  $ touch_screen : int 0
#  $ wifi         : int 0
#  $ price_range  : int 0


#################################################
## Change categorical variables to factor-type ##
#################################################

df_phone_price <- df_phone_price %>%
    mutate(
        across(
            `three_g` | `four_g` | `dual_sim` | `touch_screen` | `wifi` | `blue` | `price_range`,
            ~as.factor(.)
        )
    )

str(df_phone_price)
#  $ battery_power: num [1:2000] 842 1021 563 615 1821 ...
#  $ blue         : Factor w/ 2 levels "0","1": 1 2 2 2 2 1 1 1 2 2 ...
#  $ clock_speed  : num [1:2000] 2.2 0.5 0.5 2.5 1.2 0.5 1.7 0.5 0.5 0.6 ...
#  $ dual_sim     : Factor w/ 2 levels "0","1": 1 2 2 1 1 2 1 2 1 2 ...
#  $ fc           : num [1:2000] 1 0 2 0 13 3 4 0 0 2 ...
#  $ four_g       : Factor w/ 2 levels "0","1": 1 2 2 1 2 1 2 1 1 2 ...
#  $ int_memory   : num [1:2000] 7 53 41 10 44 22 10 24 53 9 ...
#  $ m_dep        : num [1:2000] 0.6 0.7 0.9 0.8 0.6 0.7 0.8 0.8 0.7 0.1 ...
#  $ mobile_wt    : num [1:2000] 188 136 145 131 141 164 139 187 174 93 ...
#  $ n_cores      : num [1:2000] 2 3 5 6 2 1 8 4 7 5 ...
#  $ pc           : num [1:2000] 2 6 6 9 14 7 10 0 14 15 ...
#  $ px_height    : num [1:2000] 20 905 1263 1216 1208 ...
#  $ px_width     : num [1:2000] 756 1988 1716 1786 1212 ...
#  $ ram          : num [1:2000] 2549 2631 2603 2769 1411 ...
#  $ sc_h         : num [1:2000] 9 17 11 16 8 17 13 16 17 19 ...
#  $ sc_w         : num [1:2000] 7 3 2 8 2 1 8 3 1 10 ...
#  $ talk_time    : num [1:2000] 19 7 9 11 15 10 18 5 20 12 ...
#  $ three_g      : Factor w/ 2 levels "0","1": 1 2 2 2 2 2 2 2 2 2 ...
#  $ touch_screen : Factor w/ 2 levels "0","1": 1 2 2 1 2 1 1 2 1 1 ...
#  $ wifi         : Factor w/ 2 levels "0","1": 2 1 1 1 1 1 2 2 1 1 ...
#  $ price_range  : Factor w/ 4 levels "0","1","2","3": 2 3 3 3 2 2 4 1 1 1 ...


###############################
## Count ouput class `admit` ##
###############################

print(table(df_phone_price$price_range))
#   0   1   2   3 
# 500 500 500 500 

# Very balance


#################################
## Outliers check with boxplot ##
#################################

library(gridExtra)
library(grid) # <- ADD THIS LINE to fix textGrob error
library(RColorBrewer)

num_vars_count <- ncol(select_if(df_phone_price, is.numeric))
num_vars_name <- colnames(select_if(df_phone_price, is.numeric))

color_palette <- brewer.pal(8, "Dark2")

multi_box <- list()

for (var_index in 1:num_vars_count){
    color_index <- ((var_index - 1) %% length(color_palette)) + 1 # This will prevent the color_index from exceeding the number of colors in the palette
    var_name <- num_vars_name[var_index]

    single_box <- ggplot(data = df_phone_price) +
    geom_boxplot(
        aes(y = .data[[var_name]]),
        fill = color_palette[color_index]
    ) +
    ylab("") + 
    scale_x_discrete(name = var_name, limits = NULL) +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
    )

    multi_box[[var_name]] <- single_box
}

grid.arrange(
    grobs = multi_box,
    ncol = 3, nrow = if_else(num_vars_count%%3 == 0, num_vars_count%/%3, num_vars_count%/%3 + 1),
    top = textGrob("Multiple Plot Dashboard", 
    gp = gpar(fontsize = 20, font = 2, col = "#123e96", face = "bold"))
)

## Outliers are not too extreme => keep


#######################
## Feature Selection ##
#######################

library(FSelector)

rf_weights <- random.forest.importance(
    formula = `price_range` ~ .,
    data = df_phone_price,
    importance.type = 2 # mean decrease in node impurity
) %>% arrange(desc(.))

print(rf_weights) 
#               attr_importance
# ram                731.781474
# battery_power      112.065760
# px_width            86.698221
# px_height           84.829537
# mobile_wt           59.321288
# int_memory          54.382506
# talk_time           45.060188
# pc                  43.835713
# sc_w                42.295096
# clock_speed         41.504808
# sc_h                41.493367
# fc                  37.611994
# m_dep               36.883099
# n_cores             34.222932
# touch_screen         8.394690
# dual_sim             8.110587
# four_g               8.037758
# blue                 7.949465
# wifi                 7.811649
# three_g              6.855508

best_formula <- as.simple.formula(
    cutoff.k(rf_weights, 5),
    "price_range"
)

print(best_formula)
# price_range ~ ram + battery_power + px_width + px_height + mobile_wt
# <environment: 0x557cfb5f95d0>


########################
## Train - Test split ##
########################

set.seed(42)
train_index = sample(1:nrow(df_phone_price), 0.8*nrow(df_phone_price))

train_data = df_phone_price[train_index, ]
test_data = df_phone_price[-train_index, ]


#------------------------------------------------------------------------------------------------------------------#
#---------------- create Softmax Regression model for multinomial classification and evaluate it ------------------#
#------------------------------------------------------------------------------------------------------------------#

##################
## Create model ##
##################

# conda install -c conda-forge r-nnet
# install.packages("nnet")
library(nnet)

softmax_price <- multinom(
    formula = best_formula,
    data = train_data
)

summary(softmax_price)
# Coefficients:
#   (Intercept)        ram battery_power   px_width  px_height  mobile_wt
# 1   -194.6546 0.07997084    0.04832782 0.02888647 0.02945608 -0.1024481
# 2   -382.6288 0.13495987    0.08243497 0.04942620 0.04912726 -0.1639517
# 3   -588.7816 0.18358342    0.11272406 0.06687152 0.06737437 -0.2558533

# Std. Errors:
#    (Intercept)         ram battery_power    px_width   px_height  mobile_wt
# 1 1.620029e-05 0.001150830  0.0009717068 0.001081583 0.001141088 0.01410221
# 2 4.771963e-06 0.001285927  0.0011701146 0.001385235 0.001478338 0.01690003
# 3 9.325326e-06 0.001368364  0.0013231652 0.001619811 0.001754495 0.01983912

# Residual Deviance: 151.9299 
# AIC: 187.9299 


####################################
## Predict new value on test_data ##
####################################

pred_class <- predict(
    object = softmax_price,
    newdata = test_data,
    type = "class" # Get the predicted class
)

pred_prob <- predict(
    object = softmax_price,
    newdata = test_data,
    type = "probs" # Get the predicted probability
)

result_compare <- data.frame(
    test_class = test_data$price_range,
    predict_class = pred_class,
    predict_probabilty = pred_prob
)

options(width = 200) # Expand the display area
print(result_compare[1:10, ])
#    test_class predict_class predict_probabilty.0 predict_probabilty.1 predict_probabilty.2 predict_probabilty.3
# 1           3             3        3.636793e-116         3.446643e-39         2.489267e-08         1.000000e+00
# 2           1             1         3.517168e-31         9.828431e-01         1.715688e-02         2.540523e-23
# 3           3             2         3.288252e-85         6.775968e-22         9.229644e-01         7.703556e-02
# 4           3             3        1.533589e-165         3.851569e-67         1.398460e-21         1.000000e+00
# 5           3             3        2.042870e-145         9.181638e-56         2.823648e-16         1.000000e+00
# 6           1             1         1.156261e-29         9.926726e-01         7.327408e-03         7.880780e-25
# 7           1             1         2.180493e-19         1.000000e+00         5.101525e-10         6.042221e-39
# 8           3             3        9.084519e-100         1.072269e-29         4.835635e-04         9.995164e-01
# 9           2             2         4.560270e-65         1.263306e-13         1.000000e+00         5.805536e-09
# 10          2             2         3.548387e-55         7.023802e-10         1.000000e+00         9.259140e-13


################################################
## Evaluate the model using confusionMatrix() ##
################################################

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

confusionMatrix(
    data = as.factor(pred_class),  # Predicted values
    reference = as.factor(test_data$price_range), # Ground-truth values
    positive = NULL # No apply positive class
)
#           Reference
# Prediction   0   1   2   3
#          0  96   1   0   0
#          1   0  98   1   0
#          2   0   3  96   1
#          3   0   0   3 101

# Overall Statistics
                                          
#                Accuracy : 0.9775          
#                  95% CI : (0.9577, 0.9897)
#     No Information Rate : 0.255           
#     P-Value [Acc > NIR] : < 2.2e-16       
                                          
#                   Kappa : 0.97            
                                          
#  Mcnemar's Test P-Value : NA              

# Statistics by Class:

#                      Class: 0 Class: 1 Class: 2 Class: 3
# Sensitivity            1.0000   0.9608   0.9600   0.9902
# Specificity            0.9967   0.9966   0.9867   0.9899
# Pos Pred Value         0.9897   0.9899   0.9600   0.9712
# Neg Pred Value         1.0000   0.9867   0.9867   0.9966
# Prevalence             0.2400   0.2550   0.2500   0.2550
# Detection Rate         0.2400   0.2450   0.2400   0.2525
# Detection Prevalence   0.2425   0.2475   0.2500   0.2600
# Balanced Accuracy      0.9984   0.9787   0.9733   0.9901