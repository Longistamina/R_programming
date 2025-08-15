library(tidyverse)

df_mushroom <- read_csv("Chap_20_SupLearn_DecisionTree_RandomForest/data_chap_20/mushroom.csv") %>%
    select(-X) %>% # exclude the id column
    mutate(
        across(
            everything(),
            ~as.factor(.) # conver all to factor-type
        )
    )

str(df_mushroom)
#  $ Class                   : Factor w/ 2 levels "Edible","Poisonous": 2 1 1 2 1 1 1 1 2 1 ...
#  $ cap.shape               : Factor w/ 6 levels "b","c","f","k",..: 6 6 1 6 6 6 1 1 6 1 ...
#  $ cap.surface             : Factor w/ 4 levels "f","g","s","y": 3 3 3 4 3 4 3 4 4 3 ...
#  $ cap.color               : Factor w/ 10 levels "b","c","e","g",..: 5 10 9 9 4 10 9 9 9 10 ...
#  $ bruises                 : Factor w/ 2 levels "FALSE","TRUE": 2 2 2 2 1 2 2 2 2 2 ...
#  $ odor                    : Factor w/ 9 levels "Almonds","Anise",..: 7 1 4 7 6 1 1 4 7 1 ...
#  $ gill.attachment         : Factor w/ 2 levels "a","f": 2 2 2 2 2 2 2 2 2 2 ...
#  $ gill.spacing            : Factor w/ 2 levels "c","w": 1 1 1 1 2 1 1 1 1 1 ...
#  $ gill.size               : Factor w/ 2 levels "b","n": 2 1 1 2 1 1 1 1 2 1 ...
#  $ gill.color              : Factor w/ 12 levels "b","e","g","h",..: 5 5 6 6 5 6 3 6 8 3 ...
#  $ stalk.shape             : Factor w/ 2 levels "e","t": 1 1 1 1 2 1 1 1 1 1 ...
#  $ stalk.root              : Factor w/ 5 levels "?","b","c","e",..: 4 3 3 4 4 3 3 3 4 3 ...
#  $ stalk.surface.above.ring: Factor w/ 4 levels "f","k","s","y": 3 3 3 3 3 3 3 3 3 3 ...
#  $ stalk.surface.below.ring: Factor w/ 4 levels "f","k","s","y": 3 3 3 3 3 3 3 3 3 3 ...
#  $ stalk.color.above.ring  : Factor w/ 9 levels "b","c","e","g",..: 8 8 8 8 8 8 8 8 8 8 ...
#  $ stalk.color.below.ring  : Factor w/ 9 levels "b","c","e","g",..: 8 8 8 8 8 8 8 8 8 8 ...
#  $ veil.type               : Factor w/ 1 level "p": 1 1 1 1 1 1 1 1 1 1 ...
#  $ veil.color              : Factor w/ 4 levels "n","o","w","y": 3 3 3 3 3 3 3 3 3 3 ...
#  $ ring.number             : Factor w/ 3 levels "n","o","t": 2 2 2 2 2 2 2 2 2 2 ...
#  $ ring.type               : Factor w/ 5 levels "e","f","l","n",..: 5 5 5 5 1 5 5 5 5 5 ...
#  $ print                   : Factor w/ 9 levels "Black","Brown",..: 3 4 4 3 4 3 3 4 3 3 ...
#  $ population              : Factor w/ 6 levels "a","c","n","s",..: 4 3 3 4 1 3 3 4 5 4 ...
#  $ habitat                 : Factor w/ 7 levels "d","g","l","m",..: 6 2 4 6 2 2 4 4 2 4 ...

## DISCOVERY: the NA values are marked as "?"


#-------------------------------------------------------------------------------------------------------------#
#---------------------------------------------- Preprocessing ------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

##############################
## check for TRUE NA values ##
##############################

df_mushroom %>%
    summarise(
        across(
            everything(),
            ~sum(is.na(.))
        )
    ) %>%
    {t(.)}

## no TRUE NA values


#############################
## check for "?" NA values ##
#############################

df_mushroom %>%
    summarise(
        across(
            everything(),
            ~sum(. == "?")
        )
    ) %>%
    {t(.)}

# stalk.root               2480


#############################################
## Remove the feature that has too much NA ##
#############################################

df_clean <- select(df_mushroom, -`stalk.root`)


#########################
## Check for imbalance ##
#########################

table(df_clean$Class)
#    Edible Poisonous 
#      4208      3916 

## Balance


########################
## Train - Test split ##
########################

set.seed(42)
train_index <- sample(1:nrow(df_clean), size = 0.7*nrow(df_clean))

train_data <- df_clean[train_index, ]
test_data <- df_clean[-train_index, ]


#----------------------------------------------------------------------------------------------------------------------#
#-------------------------------------- Build and Evaluate a Forest Classifier ----------------------------------------#
#----------------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-randomforest
# install.packages("randomForest")

library(randomForest)

###########
## Build ##
###########

forest_classifier <- randomForest(
    formula = `Class` ~ ., # "." means use all other features to predict
    data = train_data,
    ntree = 200, # number of trees grown
    type = "classification", # Build a classification forest
    nodesize = nrow(train_data)/20 # Minimum size of terminal nodes
)


####################################
## Display the forest information ##
####################################

print(forest_classifier)
#                Type of random forest: classification
#                      Number of trees: 200
# No. of variables tried at each split: 4

#         OOB estimate of  error rate: 0.42%
# Confusion matrix:
#           Edible Poisonous class.error
# Edible      2944         0 0.000000000
# Poisonous     24      2718 0.008752735


####################################
## Predict new value on test_data ##
####################################

pred_class <- predict(
    object = forest_classifier,
    newdata = test_data,
    type = "class" # Get the predicted class
)

result_compare <- data.frame(
    test_class = test_data$Class,
    predict_class = pred_class
)

options(width = 200) # Expand the display area
print(result_compare[1:10, ])
#    test_class predict_class
# 1      Edible        Edible
# 2      Edible        Edible
# 3      Edible        Edible
# 4      Edible        Edible
# 5      Edible        Edible
# 6   Poisonous     Poisonous
# 7      Edible        Edible
# 8      Edible        Edible
# 9      Edible        Edible
# 10     Edible        Edible


################################################
## Evaluate the model using confusionMatrix() ##
################################################

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

confusionMatrix(
    data = as.factor(pred_class),  # Predicted values
    reference = as.factor(test_data$`Class`), # Ground-truth values
    positive = 'Edible' # No apply positive class
)

# Confusion Matrix and Statistics

#            Reference
# Prediction  Edible Poisonous
#   Edible      1264         4
#   Poisonous      0      1170
                                          
#                Accuracy : 0.9984          
#                  95% CI : (0.9958, 0.9996)
#     No Information Rate : 0.5185          
#     P-Value [Acc > NIR] : <2e-16          
                                          
#                   Kappa : 0.9967          
                                          
#  Mcnemar's Test P-Value : 0.1336  

#             Sensitivity : 1.0000          
#             Specificity : 0.9966          
#          Pos Pred Value : 0.9968          
#          Neg Pred Value : 1.0000          
#              Prevalence : 0.5185          
#          Detection Rate : 0.5185          
#    Detection Prevalence : 0.5201          
#       Balanced Accuracy : 0.9983          
                                          
#        'Positive' Class : Edible   