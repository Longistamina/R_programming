library(tidyverse)
options(width = 200)


#-------------------------------------------------------------------------------------------------------------#
#---------------------------------------------- Preprocessing ------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------#

data(iris)

iris <- iris %>%
    rename( # rename the columns
        sepal_length = `Sepal.Length`,
        sepal_width = `Sepal.Width`,
        petal_length = `Petal.Length`,
        petal_width = `Petal.Width`,
        species = `Species`
    ) %>%
    mutate(species = as.factor(species)) # change ouput variable to factor-type


################################
## Check for NA and imbalance ##
################################

summary(iris)
#   sepal_length    sepal_width     petal_length    petal_width          species  
#  Min.   :4.300   Min.   :2.000   Min.   :1.000   Min.   :0.100   setosa    :50  
#  1st Qu.:5.100   1st Qu.:2.800   1st Qu.:1.600   1st Qu.:0.300   versicolor:50  
#  Median :5.800   Median :3.000   Median :4.350   Median :1.300   virginica :50  
#  Mean   :5.843   Mean   :3.057   Mean   :3.758   Mean   :1.199                  
#  3rd Qu.:6.400   3rd Qu.:3.300   3rd Qu.:5.100   3rd Qu.:1.800                  
#  Max.   :7.900   Max.   :4.400   Max.   :6.900   Max.   :2.500       

# No class imbalance


########################
## Train - Test split ##
########################

set.seed(42)
train_index <- sample(1:nrow(iris), size = 0.7*nrow(iris))

train_data <- iris[train_index, ]
test_data <- iris[-train_index, ]


#------------------------------------------------------------------------------------------------------------#
#-------------------------- Build, Visualize and Evaluate a Tree Classifier ---------------------------------#
#------------------------------------------------------------------------------------------------------------#

# conda install -c conda-forge r-rpart
# install.packages("rpart")
library(rpart)

###########
## Build ##
###########

tree_classifier <- rpart(
    formula = species ~ ., # "." means use all other variables to predict species
    data = train_data,
    method = "class", # To select and build tree classifier
    control = rpart.control(
        minsplit = 10, # the minimum number of observations that must exist in a node in order for a split to be attempted
        minbucket = 4, # the minimum number of observations in any terminal <leaf> node
        maxdepth = 5 # the maximum depth of any node of the final tree, with the root node counted as depth 0
    )
)


################################################
## Display the tree information and structure ##
################################################

print(tree_classifier)
# n= 105 

# node), split, n, loss, yval, (yprob)
#       * denotes terminal node

#  1) root 105 67 setosa (0.36190476 0.33333333 0.30476190)  
#    2) petal_length< 2.35 38  0 setosa (1.00000000 0.00000000 0.00000000) *
#    3) petal_length>=2.35 67 32 versicolor (0.00000000 0.52238806 0.47761194)  
#      6) petal_width< 1.65 37  3 versicolor (0.00000000 0.91891892 0.08108108)  
#       12) petal_length< 4.95 33  0 versicolor (0.00000000 1.00000000 0.00000000) *
#       13) petal_length>=4.95 4  1 virginica (0.00000000 0.25000000 0.75000000) *
#      7) petal_width>=1.65 30  1 virginica (0.00000000 0.03333333 0.96666667) *



# 3) petal_length>=2.35 67 32 versicolor (0.00000000 0.52238806 0.47761194)  
# MEANING:
    # the internal node's name is "petal_length>=2.35"
    # it has 67 observations
    # it has 32 incorrect-classified result (loss)
    # and the remaining 67 - 32 = 35 is the correct-classified result, belongs to "versicolor" class


# The nodes 2), 12), 13) and 7) have the * at the end => they are the leaf-node (end-node)


###########################################
##          Visualize the tree           ##
###########################################

# conda install -c conda-forge r-rpart.plot
# install.packages("rpart.plot")

library(rpart.plot)

prp(
    tree_classifier,
    type = 2, # Label all nodes, not just leaves, and draw the split labels below the node labels
    extra = "auto", # Automatically select a value based on the model type
    nn = TRUE, # Display the node numbers
    branch = 1, # squared shoulder branch (set 0 for V-shape branch)
    yesno = 2, # write "yes" or "no" at all splits (0: don't write; 1: write at the top)
    varlen = 0 # use fullname
)


# Refer to the pdf file "Ploting_a_Tree_with_prp.234140400.pdf" for more customization


####################################
## Predict new value on test_data ##
####################################

pred_class <- predict(
    object = tree_classifier,
    newdata = test_data,
    type = "class" # Get the predicted class
)

result_compare <- data.frame(
    test_class = test_data$species,
    predict_class = pred_class
)

options(width = 200) # Expand the display area
print(result_compare[1:10, ])
#    test_class predict_class
# 7      setosa        setosa
# 11     setosa        setosa
# 12     setosa        setosa
# 19     setosa        setosa
# 23     setosa        setosa
# 25     setosa        setosa
# 28     setosa        setosa
# 31     setosa        setosa
# 37     setosa        setosa
# 39     setosa        setosa


################################################
## Evaluate the model using confusionMatrix() ##
################################################

# conda install -c conda-forge r-caret
# install.packages("caret")
library(caret)

confusionMatrix(
    data = as.factor(pred_class),  # Predicted values
    reference = as.factor(test_data$species), # Ground-truth values
    positive = NULL # No apply positive class
)

# Confusion Matrix and Statistics

#             Reference
# Prediction   setosa versicolor virginica
#   setosa         12          0         0
#   versicolor      0         14         0
#   virginica       0          1        18

# Overall Statistics
                                          
#                Accuracy : 0.9778          
#                  95% CI : (0.8823, 0.9994)
#     No Information Rate : 0.4             
#     P-Value [Acc > NIR] : < 2.2e-16       
                                          
#                   Kappa : 0.9661          
                                          
#  Mcnemar's Test P-Value : NA              

# Statistics by Class:

#                      Class: setosa Class: versicolor Class: virginica
# Sensitivity                 1.0000            0.9333           1.0000
# Specificity                 1.0000            1.0000           0.9630
# Pos Pred Value              1.0000            1.0000           0.9474
# Neg Pred Value              1.0000            0.9677           1.0000
# Prevalence                  0.2667            0.3333           0.4000
# Detection Rate              0.2667            0.3111           0.4000
# Detection Prevalence        0.2667            0.3111           0.4222
# Balanced Accuracy           1.0000            0.9667           0.9815