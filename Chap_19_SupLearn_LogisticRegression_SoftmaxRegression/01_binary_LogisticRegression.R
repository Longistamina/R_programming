library(tidyverse)


#--------------------------------------------------------------------------------------------------------------#
#------------------------------------ Data reading and preprocessing ------------------------------------------#
#--------------------------------------------------------------------------------------------------------------#

##################
## Data reading ##
##################

df_admit <- read_csv("Chap_19_SupLearn_LogisticRegression/data_chap_19/binary.csv")

head(df_admit)
#   admit   gre   gpa  rank
# 1     0   380  3.61     3
# 2     1   660  3.67     3
# 3     1   800  4        1
# 4     1   640  3.19     4
# 5     0   520  2.93     4
# 6     1   760  3        2

str(df_admit)
#  $ admit: num [1:400] 0 1 1 1 0 1 1 0 1 0 ...
#  $ gre  : num [1:400] 380 660 800 640 520 760 560 400 540 700 ...
#  $ gpa  : num [1:400] 3.61 3.67 4 3.19 2.93 3 2.98 3.08 3.39 3.92 ...
#  $ rank : num [1:400] 3 3 1 4 4 2 1 2 3 2 ...


##############
## NA check ##
##############

df_admit %>%
    summarise(
        across(
            everything(),
            ~sum(is.na(.))
        )
    )

#   admit   gre   gpa  rank
# 1     0     0     0     0


#################################################
## Change categorical variables to factor-type ##
#################################################

df_admit <- df_admit %>%
    mutate(
        across(
            `admit` | `rank`,
            ~as.factor(.)
        )
    )

str(df_admit)
# tibble [400 × 4] (S3: tbl_df/tbl/data.frame)
#  $ admit: Factor w/ 2 levels "0","1": 1 2 2 2 1 2 2 1 2 1 ...
#  $ gre  : num [1:400] 380 660 800 640 520 760 560 400 540 700 ...
#  $ gpa  : num [1:400] 3.61 3.67 4 3.19 2.93 3 2.98 3.08 3.39 3.92 ...
#  $ rank : Factor w/ 4 levels "1","2","3","4": 3 3 1 4 4 2 1 2 3 2 ...


###############################
## Count ouput class `admit` ##
###############################

print(table(df_admit$admit))
#   0   1 
# 273 127 


#################################
## Outliers check with boxplot ##
#################################

library(gridExtra)
library(grid) # <- ADD THIS LINE to fix textGrob error

box_gre <- ggplot(data = df_admit) +
    geom_boxplot(
        aes(y = gre),
        fill = "#d8b365"
    ) +
    ylab("") + 
    scale_x_discrete(name = "GRE", limits = NULL) +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
    )

box_gpa <- ggplot(data = df_admit) +
    geom_boxplot(
        aes(y = gpa),
        fill = "#5ab4ac"
    ) +
    ylab("") + 
    scale_x_discrete(name = "GPA", limits = NULL) +
    theme(
        plot.title = element_text(color = "#123e96", size = 30, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "black", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "black", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
    )

grid.arrange(
    box_gre, box_gpa,
    ncol = 2, nrow = 1,
    top = textGrob("Multiple Plot Dashboard", 
            gp = gpar(fontsize = 20, font = 2, col = "#123e96", face = "bold"))
)

## Outliers are not too extreme => keep


#######################
## Feature Selection ##
#######################

library(FSelector)

rl_weights <- relief(
    formula = `admit` ~ .,
    data = df_admit,
    neighbours.count = 5,
    sample.size = min(50, nrow(df_admit)/2)
) %>% arrange(desc(.))

print(rl_weights)
#      attr_importance
# gre      0.008137931
# gpa      0.007816092
# rank     0.000000000

best_formula <- as.simple.formula(
    cutoff.k(rl_weights, 2),
    "admit"
)

print(best_formula)
# admit ~ gre + gpa
# <environment: 0x55cbd051c4c8>


########################
## Train - Test split ##
########################

set.seed(42)
train_index = sample(1:nrow(df_admit), 0.8*nrow(df_admit))

train_data = df_admit[train_index, ]
test_data = df_admit[-train_index, ]


#------------------------------------------------------------------------------------------------------------------#
#---------------------------- create Binary Logistic Regression model and evaluate it -----------------------------#
#------------------------------------------------------------------------------------------------------------------#

##################
## Create model ##
##################

logreg_admit <- glm(
    formula = best_formula,
    data = train_data,
    family = "binomial"
)

print(summary(logreg_admit))
# Coefficients:
#              Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -4.284859   1.176999  -3.640 0.000272 ***
# gre          0.002182   0.001161   1.880 0.060142 .  
# gpa          0.674267   0.352605   1.912 0.055845 .  
# ---
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# (Dispersion parameter for binomial family taken to be 1)

#     Null deviance: 409.19  on 319  degrees of freedom
# Residual deviance: 397.46  on 317  degrees of freedom
# AIC: 403.46

# Number of Fisher Scoring iterations: 4


####################################
## Predict new value on test_data ##
####################################

pred_prob <- predict(
    object = logreg_admit,
    newdata = test_data,
    type = "response"
) # Return a vector ranging from 0 - 1 (the probability)

pred_class <- if_else(pred_prob > 0.5, 1, 0) # Convert to binary classes 0/1
                                             # 0.5 here is the decision boundary (can be modified)

result_compare <- data.frame(
    test_class = test_data$admit,
    predict_class = pred_binary
)

print(result_compare[1:10, ])
#    test_admit predict_admit
# 1           0             0
# 2           1             0
# 3           0             1
# 4           0             0
# 5           0             0
# 6           1             0
# 7           1             0
# 8           0             0
# 9           0             0
# 10          0             0


################################################
## Evaluate the model using confusionMatrix() ##
################################################

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

confusionMatrix(
    data = as.factor(pred_class), # Predicted values
    reference = as.factor(test_data$admit), # Ground-truth values
    positive = "1" # Must be a character-type value
)

# Confusion Matrix and Statistics

#           Reference
# Prediction  0  1
#          0 60 19
#          1  1  0
                                          
#                Accuracy : 0.75            
#                  95% CI : (0.6406, 0.8401)
#     No Information Rate : 0.7625          
#     P-Value [Acc > NIR] : 0.6602706       
                                          
#                   Kappa : -0.0243         
                                          
#  Mcnemar's Test P-Value : 0.0001439       
                                          
#             Sensitivity : 0.0000          
#             Specificity : 0.9836          
#          Pos Pred Value : 0.0000          
#          Neg Pred Value : 0.7595          
#              Prevalence : 0.2375          
#          Detection Rate : 0.0000          
#    Detection Prevalence : 0.0125          
#       Balanced Accuracy : 0.4918          
                                          
#        'Positive' Class : 1         